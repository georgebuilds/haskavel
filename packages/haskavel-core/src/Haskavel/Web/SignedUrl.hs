{- |
Module      : Haskavel.Web.SignedUrl
Description : HKDF-style HMAC-SHA256 temporary URLs with method, path, query, and expiry binding.
License     : MIT

Issues and verifies tamper-proof capability URLs for local storage downloads,
email verification links, and other short-lived resources. The signature covers
the HTTP method, encoded path, every non-reserved query parameter, and the Unix
expiry second, using a dedicated HMAC-SHA256 subkey derived from the application
secret. Query ordering and equivalent percent encodings do not affect
verification, and signature comparison is constant time.

@expires@ and @signature@ are reserved query names. A URL is valid strictly
while @now < expires@; verification reports tampering before expiry.
-}
module Haskavel.Web.SignedUrl (
  SignedUrlError (..),
  renderSignedUrlError,
  SignedUrlSpec (..),
  signSignedUrl,
  temporarySignedUrl,
  verifySignedUrl,
  verifySignedUrlRequest,
) where

import Crypto.Hash (SHA256 (..))
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.ByteArray (constEq, convert)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (traverse_)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Config.Secret (Secret, exposeSecret)
import Network.HTTP.Types (Method)
import Network.Wai qualified as Wai
import Text.Read (readMaybe)

-- | Verification and input failures.
data SignedUrlError
  = SignedUrlMalformed
  | SignedUrlInvalidSignature
  | SignedUrlExpired
  | SignedUrlInvalidInput !Text
  deriving stock (Eq, Show)

-- | Human-readable failure text that never echoes signature bytes.
renderSignedUrlError :: SignedUrlError -> Text
renderSignedUrlError err =
  case err of
    SignedUrlMalformed -> "Signed URL is malformed."
    SignedUrlInvalidSignature -> "Signed URL signature is invalid."
    SignedUrlExpired -> "Signed URL has expired."
    SignedUrlInvalidInput reason -> "Signed URL input is invalid: " <> reason

-- | A fully specified URL to sign.
data SignedUrlSpec = SignedUrlSpec
  { signedUrlMethod :: !Method
  , signedUrlPath :: !Text
  , signedUrlQuery :: ![(Text, Text)]
  , signedUrlExpiresAt :: !Int64
  }
  deriving stock (Eq, Show)

expiresParam, signatureParam :: Text
expiresParam = "expires"
signatureParam = "signature"

signatureKeyContextBytes :: ByteString
signatureKeyContextBytes = "haskavel.signed_url.v1"

{- | Signs a method, path, query list, and expiry. A base URL, when supplied,
must be an HTTP(S) origin without userinfo, path, query, or fragment. The
returned URL is origin-relative when no base URL is supplied.
-}
signSignedUrl ::
  Secret ByteString ->
  Maybe Text ->
  SignedUrlSpec ->
  Either SignedUrlError Text
signSignedUrl secret mBase spec = do
  if BS.null (exposeSecret secret)
    then Left (SignedUrlInvalidInput "signing secret must not be empty")
    else Right ()
  base <- validateBaseUrl mBase
  path <- validatePath spec.signedUrlPath
  methodText <- validateMethod spec.signedUrlMethod
  validateQuery spec.signedUrlQuery
  if spec.signedUrlExpiresAt < 0
    then Left (SignedUrlInvalidInput "expires must be non-negative")
    else Right ()
  let encodedQuery = canonicalQuery spec.signedUrlQuery
      canonical =
        canonicalRepresentation
          methodText
          path
          spec.signedUrlExpiresAt
          encodedQuery
      signature = encodeSignature (signatureFor secret canonical)
      encodedUserQuery = renderQuery spec.signedUrlQuery
      outputQuery =
        (if T.null encodedUserQuery then "" else encodedUserQuery <> "&")
          <> expiresParam
          <> "="
          <> T.pack (show spec.signedUrlExpiresAt)
          <> "&"
          <> signatureParam
          <> "="
          <> signature
  pure (base <> path <> "?" <> outputQuery)

-- | Builds a temporary signed URL from @now@ and a positive TTL in seconds.
temporarySignedUrl ::
  Secret ByteString ->
  Maybe Text ->
  Method ->
  Text ->
  [(Text, Text)] ->
  Int64 ->
  Int ->
  Either SignedUrlError Text
temporarySignedUrl secret mBase method path query now ttlSeconds
  | now < 0 = Left (SignedUrlInvalidInput "now must be non-negative")
  | ttlSeconds <= 0 = Left (SignedUrlInvalidInput "ttlSeconds must be positive")
  | toInteger now + toInteger ttlSeconds > toInteger (maxBound :: Int64) =
      Left (SignedUrlInvalidInput "expiry overflows Int64")
  | otherwise =
      signSignedUrl
        secret
        mBase
        SignedUrlSpec
          { signedUrlMethod = method
          , signedUrlPath = path
          , signedUrlQuery = query
          , signedUrlExpiresAt = now + fromIntegral ttlSeconds
          }

{- | Verifies an absolute or origin-relative signed URL. Fragments, duplicate
reserved parameters, non-canonical expiry values, and malformed signatures
return 'SignedUrlMalformed'.
-}
verifySignedUrl ::
  Secret ByteString ->
  Method ->
  Int64 ->
  Text ->
  Either SignedUrlError ()
verifySignedUrl secret method now target = do
  parsed <- parseTarget target
  methodText <- validateMethod method
  let expiresValues = [value | (key, value) <- parsed.targetQuery, key == expiresParam]
      signatureValues = [value | (key, value) <- parsed.targetQuery, key == signatureParam]
  (rawExpires, rawSignature) <-
    case (expiresValues, signatureValues) of
      ([expiresValue], [signatureValue]) -> Right (expiresValue, signatureValue)
      _ -> Left SignedUrlMalformed
  expires <-
    case readMaybe (T.unpack rawExpires) of
      Just value
        | value >= 0
        , T.pack (show (value :: Int64)) == rawExpires ->
            Right value
      _ -> Left SignedUrlMalformed
  providedSignature <-
    maybe (Left SignedUrlMalformed) Right (decodeSignature rawSignature)
  let originalQuery =
        [ pair
        | pair@(key, _) <- parsed.targetQuery
        , key /= expiresParam
        , key /= signatureParam
        ]
      canonical =
        canonicalRepresentation
          methodText
          parsed.targetPath
          expires
          (canonicalQuery originalQuery)
      expected = signatureFor secret canonical
  if not (constEq expected providedSignature)
    then Left SignedUrlInvalidSignature
    else
      if now >= expires
        then Left SignedUrlExpired
        else Right ()

-- | Verifies the current request method and raw target (path plus query string).
verifySignedUrlRequest ::
  Secret ByteString ->
  Int64 ->
  Wai.Request ->
  Either SignedUrlError ()
verifySignedUrlRequest secret now req =
  case TE.decodeUtf8' (Wai.rawPathInfo req <> Wai.rawQueryString req) of
    Left _ -> Left SignedUrlMalformed
    Right target -> verifySignedUrl secret (Wai.requestMethod req) now target

canonicalRepresentation :: Text -> Text -> Int64 -> Text -> ByteString
canonicalRepresentation method path expires encodedQuery =
  TE.encodeUtf8
    ( T.intercalate
        "\n"
        [method, path, T.pack (show expires), encodedQuery]
    )

signatureFor :: Secret ByteString -> ByteString -> ByteString
signatureFor secret canonical =
  let key = deriveSignatureKey secret
      mac = hmac key canonical :: HMAC SHA256
   in convert (hmacGetDigest mac)

deriveSignatureKey :: Secret ByteString -> ByteString
deriveSignatureKey secret =
  let mac = hmac (exposeSecret secret) signatureKeyContextBytes :: HMAC SHA256
   in convert (hmacGetDigest mac)

encodeSignature :: ByteString -> Text
encodeSignature = TE.decodeUtf8Lenient . convertToBase Base64URLUnpadded

decodeSignature :: Text -> Maybe ByteString
decodeSignature raw
  | T.length raw /= 43 = Nothing
  | not (T.all isBase64UrlChar raw) = Nothing
  | otherwise =
      case convertFromBase Base64URLUnpadded (TE.encodeUtf8 raw) of
        Right bytes
          | BS.length bytes == 32
          , encodeSignature bytes == raw ->
              Just bytes
        _ -> Nothing
  where
    isBase64UrlChar c =
      isAsciiLower c
        || isAsciiUpper c
        || isDigit c
        || c == '-'
        || c == '_'

validateMethod :: Method -> Either SignedUrlError Text
validateMethod raw =
  case TE.decodeUtf8' raw of
    Left _ -> Left (SignedUrlInvalidInput "method must be valid ASCII")
    Right method
      | T.null method -> Left (SignedUrlInvalidInput "method must not be empty")
      | T.any (\c -> c <= ' ' || c == '\DEL' || c == '\\') method ->
          Left (SignedUrlInvalidInput "method contains invalid characters")
      | otherwise -> Right method

validatePath :: Text -> Either SignedUrlError Text
validatePath path
  | T.null path = Left (SignedUrlInvalidInput "path must not be empty")
  | not ("/" `T.isPrefixOf` path) =
      Left (SignedUrlInvalidInput "path must be an absolute URL path")
  | "//" `T.isPrefixOf` path =
      Left (SignedUrlInvalidInput "path must not be network-relative")
  | T.any (== '?') path || T.any (== '#') path =
      Left (SignedUrlInvalidInput "pass query parameters separately from path")
  | T.any invalidPathChar path =
      Left (SignedUrlInvalidInput "path contains control, space, backslash, or non-ASCII characters")
  | otherwise = Right path
  where
    invalidPathChar c =
      let code = fromEnum c
       in code <= 0x20 || code >= 0x7F || c == '\\'

validateQuery :: [(Text, Text)] -> Either SignedUrlError ()
validateQuery = traverse_ validatePair
  where
    validatePair (key, value)
      | T.null key = Left (SignedUrlInvalidInput "query keys must not be empty")
      | key == expiresParam || key == signatureParam =
          Left (SignedUrlInvalidInput "expires and signature are reserved query keys")
      | T.any unsafeQueryChar key || T.any unsafeQueryChar value =
          Left (SignedUrlInvalidInput "query keys and values must not contain control characters")
      | otherwise = Right ()

unsafeQueryChar :: Char -> Bool
unsafeQueryChar c =
  let code = fromEnum c
   in code < 0x20 || code == 0x7F

validateBaseUrl :: Maybe Text -> Either SignedUrlError Text
validateBaseUrl Nothing = Right ""
validateBaseUrl (Just raw)
  | T.null trimmed = Right ""
  | not (T.null (T.filter (\c -> c <= ' ' || c == '\DEL') trimmed)) =
      Left (SignedUrlInvalidInput "base URL contains whitespace or control characters")
  | otherwise =
      case stripScheme trimmed of
        Nothing ->
          Left (SignedUrlInvalidInput "base URL must use http or https")
        Just afterScheme ->
          let (authority, rest) = T.break (\c -> c == '/' || c == '?' || c == '#') afterScheme
              badAuthority =
                T.null authority
                  || T.any (== '@') authority
                  || T.any (`elem` ['?', '#']) rest
              normalizedRest = if rest == "/" then "" else rest
           in if badAuthority || not (T.null normalizedRest)
                then
                  Left
                    ( SignedUrlInvalidInput
                        "base URL must be an HTTP(S) origin without userinfo, path, query, or fragment"
                    )
                else Right (schemePrefix trimmed <> authority)
  where
    trimmed = T.strip raw

stripScheme :: Text -> Maybe Text
stripScheme raw
  | "https://" `T.isPrefixOf` T.toLower raw = Just (T.drop 8 raw)
  | "http://" `T.isPrefixOf` T.toLower raw = Just (T.drop 7 raw)
  | otherwise = Nothing

schemePrefix :: Text -> Text
schemePrefix raw =
  if "https://" `T.isPrefixOf` T.toLower raw then "https://" else "http://"

renderQuery :: [(Text, Text)] -> Text
renderQuery = canonicalQuery

-- | Sorts pairs, percent-encodes each component, and joins with @&@.
canonicalQuery :: [(Text, Text)] -> Text
canonicalQuery query =
  T.intercalate
    "&"
    [ percentEncode key <> "=" <> percentEncode value
    | (key, value) <- sortOn id query
    ]

percentEncode :: Text -> Text
percentEncode =
  TE.decodeUtf8
    . BS.concatMap encodeByte
    . TE.encodeUtf8
  where
    encodeByte byte
      | isUnreserved byte = BS.singleton byte
      | otherwise = BS8.pack ('%' : hexPair byte)

    isUnreserved byte =
      (byte >= 0x41 && byte <= 0x5A)
        || (byte >= 0x61 && byte <= 0x7A)
        || (byte >= 0x30 && byte <= 0x39)
        || byte `elem` [0x2D, 0x2E, 0x5F, 0x7E]

    hexPair byte =
      let hi = fromIntegral (byte `div` 16) :: Int
          lo = fromIntegral (byte `mod` 16) :: Int
       in [hexDigit hi, hexDigit lo]

    hexDigit n
      | n < 10 = toEnum (fromEnum '0' + n)
      | otherwise = toEnum (fromEnum 'A' + n - 10)

data ParsedTarget = ParsedTarget
  { targetPath :: !Text
  , targetQuery :: ![(Text, Text)]
  }

parseTarget :: Text -> Either SignedUrlError ParsedTarget
parseTarget raw
  | T.any (\c -> c <= ' ' || c == '\DEL') raw = Left SignedUrlMalformed
  | T.any (== '#') raw = Left SignedUrlMalformed
  | otherwise = do
      (path, rawQuery) <- splitTarget raw
      path' <- validatePath path
      query <- parseQuery rawQuery
      Right ParsedTarget {targetPath = path', targetQuery = query}

splitTarget :: Text -> Either SignedUrlError (Text, Text)
splitTarget raw
  | "/" `T.isPrefixOf` raw = Right (splitQuery raw)
  | otherwise =
      case stripScheme raw of
        Nothing -> Left SignedUrlMalformed
        Just afterScheme ->
          let (authority, rest) = T.break (\c -> c == '/' || c == '?') afterScheme
           in if T.null authority || T.any (== '@') authority
                then Left SignedUrlMalformed
                else
                  if T.null rest
                    then Right ("/", "")
                    else
                      if "?" `T.isPrefixOf` rest
                        then Right ("/", T.drop 1 rest)
                        else Right (splitQuery rest)
  where
    splitQuery txt =
      case T.breakOn "?" txt of
        (path, rest) -> (path, if T.null rest then "" else T.drop 1 rest)

parseQuery :: Text -> Either SignedUrlError [(Text, Text)]
parseQuery raw
  | T.null raw = Right []
  | otherwise = traverse parsePair (T.splitOn "&" raw)
  where
    parsePair part
      | T.null part = Left SignedUrlMalformed
      | otherwise =
          let (rawKey, afterEq) = T.breakOn "=" part
              rawValue = if T.null afterEq then "" else T.drop 1 afterEq
           in case (percentDecodeText rawKey, percentDecodeText rawValue) of
                (Just key, Just value)
                  | T.null key -> Left SignedUrlMalformed
                  | otherwise -> Right (key, value)
                _ -> Left SignedUrlMalformed

percentDecodeText :: Text -> Maybe Text
percentDecodeText raw =
  case percentDecode (TE.encodeUtf8 raw) of
    Nothing -> Nothing
    Just bytes ->
      case TE.decodeUtf8' bytes of
        Left _ -> Nothing
        Right txt -> Just txt

percentDecode :: ByteString -> Maybe ByteString
percentDecode raw = go 0 []
  where
    len = BS.length raw
    go i acc
      | i >= len = Just (BS.pack (reverse acc))
      | otherwise =
          case BS.index raw i of
            0x25 -> do
              hi <- hexValue (i + 1)
              lo <- hexValue (i + 2)
              go (i + 3) (fromIntegral (hi * 16 + lo) : acc)
            0x2B -> go (i + 1) (0x20 : acc)
            byte -> go (i + 1) (byte : acc)

    hexValue idx
      | idx >= len = Nothing
      | otherwise =
          let byte = BS.index raw idx
           in if byte >= 0x30 && byte <= 0x39
                then Just (fromIntegral (byte - 0x30) :: Int)
                else
                  if byte >= 0x41 && byte <= 0x46
                    then Just (fromIntegral (byte - 0x41 + 10))
                    else
                      if byte >= 0x61 && byte <= 0x66
                        then Just (fromIntegral (byte - 0x61 + 10))
                        else Nothing
