{- |
Module      : Haskavel.OAuth.Provider
Description : Authorization URL builder, back-channel PKCE code exchange, GitHub email verification, and OIDC Core 3.1.3.7 claim validation.
License     : MIT

Implements confidential-client authorization-code exchange over validated HTTPS
TLS without adding @jose@ or @lens@ dependencies. Provider access and refresh
tokens remain ephemeral in memory during the callback and are never persisted.
-}
module Haskavel.OAuth.Provider (
  OAuthUserIdentity (..),
  OAuthProviderError (..),
  OidcIdTokenClaims (..),
  buildAuthorizationUrl,
  validateOidcIdTokenClaims,
  exchangeAuthorizationCode,
) where

import Control.Exception (Exception, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (when)
import Crypto.Hash (Digest, SHA256 (..), hash)
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Prim (isPointValid)
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Crypto.PubKey.RSA.PKCS15 qualified as RSA
import Crypto.PubKey.RSA.Types (PublicKey (..))
import Data.Aeson (
  FromJSON (..),
  Value (..),
  eitherDecodeStrict',
  withObject,
  (.:),
  (.:?),
 )
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Haskavel.Config.Secret (exposeSecret)
import Haskavel.OAuth.Config (
  OAuthConfig (..),
  OAuthProviderConfig (..),
  OAuthProviderKind (..),
  buildOAuthRedirectUri,
 )
import Haskavel.OAuth.Jwks (
  Jwk (..),
  JwkSet (..),
  JwksCache,
  lookupJwksCache,
  storeJwksCache,
 )
import Haskavel.OAuth.Pkce (
  OAuthNonce (..),
  OAuthState (..),
  PkceChallenge (..),
  PkceVerifier (..),
  hashOAuthSecretText,
  verifyOAuthHashConstantTime,
 )
import Network.HTTP.Client (
  HttpException (..),
  HttpExceptionContent (..),
  Manager,
  Request (..),
  RequestBody (..),
  Response (..),
  brReadSome,
  parseRequest,
  responseStatus,
  responseTimeoutMicro,
  withResponse,
 )
import Network.HTTP.Types (
  hAccept,
  hAuthorization,
  hContentType,
  hUserAgent,
  renderQueryText,
  renderSimpleQuery,
  statusCode,
 )

data OAuthUserIdentity = OAuthUserIdentity
  { oiProvider :: !Text
  , oiSubject :: !Text
  , oiEmail :: !(Maybe Text)
  , oiEmailVerified :: !Bool
  , oiDisplayName :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data OAuthProviderError
  = OAuthFrontChannelIdTokenRejected
  | OAuthInsecureEndpointRejected !Text
  | OAuthHttpExchangeFailed !Text
  | OAuthInvalidTokenResponse !Text
  | OAuthInvalidIdTokenClaims !Text
  | -- | JWT header key id missing from the provider JWKS
    OAuthUnknownIdTokenKey !Text
  | OAuthGitHubProfileError !Text
  deriving stock (Eq, Show)

instance Exception OAuthProviderError

data OidcIdTokenClaims = OidcIdTokenClaims
  { oidcIssuer :: !Text
  , oidcSubject :: !Text
  , oidcAudience :: ![Text]
  , oidcAzp :: !(Maybe Text)
  , oidcExp :: !Integer
  , oidcIat :: !(Maybe Integer)
  , oidcNonce :: !(Maybe Text)
  , oidcEmail :: !(Maybe Text)
  , oidcEmailVerified :: !Bool
  , oidcName :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | Builds the provider authorization URL using PKCE S256, @response_type=code@, @response_mode=query@, and @APP_BASE_URL@ redirect_uri.
buildAuthorizationUrl ::
  OAuthConfig ->
  OAuthProviderConfig ->
  PkceChallenge ->
  OAuthState ->
  Maybe OAuthNonce ->
  Text
buildAuthorizationUrl cfg prov challenge st mNonce =
  let redirectUri = buildOAuthRedirectUri cfg prov.providerName
      baseParams =
        [ ("response_type", Just "code")
        , ("client_id", Just prov.clientId)
        , ("redirect_uri", Just redirectUri)
        , ("scope", Just (T.unwords prov.scopes))
        , ("state", Just st.unOAuthState)
        , ("code_challenge", Just challenge.unPkceChallenge)
        , ("code_challenge_method", Just "S256")
        ]
      modeParam =
        case prov.providerKind of
          OAuthProviderGitHub -> []
          _ -> [("response_mode", Just "query")]
      nonceParam =
        case mNonce of
          Just n -> [("nonce", Just n.unOAuthNonce)]
          Nothing -> []
      sep = if "?" `T.isInfixOf` prov.authorizationEndpoint then "&" else "?"
      qs =
        TE.decodeUtf8
          ( LBS.toStrict
              (Builder.toLazyByteString (renderQueryText False (baseParams <> modeParam <> nonceParam)))
          )
   in prov.authorizationEndpoint <> sep <> qs

data TokenEndpointPayload = TokenEndpointPayload
  { tepAccessToken :: !(Maybe Text)
  , tepIdToken :: !(Maybe Text)
  , tepError :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

instance FromJSON TokenEndpointPayload where
  parseJSON = withObject "TokenEndpointPayload" $ \o ->
    TokenEndpointPayload
      <$> o .:? "access_token"
      <*> o .:? "id_token"
      <*> o .:? "error"

data RawOidcClaims = RawOidcClaims
  { rocIss :: !Text
  , rocSub :: !Text
  , rocAud :: !Value
  , rocAzp :: !(Maybe Text)
  , rocExp :: !Integer
  , rocIat :: !Integer
  , rocNonce :: !(Maybe Text)
  , rocEmail :: !(Maybe Text)
  , rocEmailVerified :: !(Maybe Value)
  , rocName :: !(Maybe Text)
  }

instance FromJSON RawOidcClaims where
  parseJSON = withObject "RawOidcClaims" $ \o ->
    RawOidcClaims
      <$> o .: "iss"
      <*> o .: "sub"
      <*> o .: "aud"
      <*> o .:? "azp"
      <*> o .: "exp"
      <*> o .: "iat"
      <*> o .:? "nonce"
      <*> o .:? "email"
      <*> o .:? "email_verified"
      <*> o .:? "name"

parseAudienceValue :: Value -> Either OAuthProviderError [Text]
parseAudienceValue (String s)
  | T.null (T.strip s) = Left (OAuthInvalidIdTokenClaims "Empty aud claim")
  | otherwise = Right [s]
parseAudienceValue (Array arr) =
  let items = toList arr
   in if null items
        then Left (OAuthInvalidIdTokenClaims "Empty aud array claim")
        else traverse expectText items
  where
    expectText (String s) | not (T.null (T.strip s)) = Right s
    expectText _ = Left (OAuthInvalidIdTokenClaims "Non-string entry in aud claim")
parseAudienceValue _ = Left (OAuthInvalidIdTokenClaims "Malformed aud claim")

normalizeEmailText :: Text -> Maybe Text
normalizeEmailText raw =
  let clean = T.toLower (T.strip raw)
   in if T.null clean then Nothing else Just clean

parseStrictEmailVerified :: Maybe Value -> Bool
parseStrictEmailVerified (Just (Bool True)) = True
parseStrictEmailVerified (Just (String s)) = T.toLower (T.strip s) == "true"
parseStrictEmailVerified _ = False

data IdTokenHeader = IdTokenHeader
  { idTokenHeaderAlgorithm :: !Text
  , idTokenHeaderKeyId :: !(Maybe Text)
  , idTokenHeaderCritical :: !(Maybe [Text])
  }

instance FromJSON IdTokenHeader where
  parseJSON = withObject "IdTokenHeader" $ \obj ->
    IdTokenHeader
      <$> obj .: "alg"
      <*> obj .:? "kid"
      <*> obj .:? "crit"

data IdTokenAlgorithm
  = IdTokenRs256
  | IdTokenEs256

parseIdTokenAlgorithm :: Text -> Either OAuthProviderError IdTokenAlgorithm
parseIdTokenAlgorithm raw =
  case raw of
    "RS256" -> Right IdTokenRs256
    "ES256" -> Right IdTokenEs256
    "none" -> Left (OAuthInvalidIdTokenClaims "Unsigned id_token algorithm is not allowed")
    other ->
      Left
        (OAuthInvalidIdTokenClaims ("Unsupported id_token algorithm: " <> other))

decodeJwtPart :: Text -> Text -> Either OAuthProviderError ByteString
decodeJwtPart label raw =
  case convertFromBase Base64URLUnpadded (TE.encodeUtf8 raw) of
    Left _ -> Left (OAuthInvalidIdTokenClaims ("Invalid base64url " <> label <> " in id_token"))
    Right bytes
      | convertToBase Base64URLUnpadded (bytes :: ByteString) == TE.encodeUtf8 raw ->
          Right bytes
      | otherwise ->
          Left (OAuthInvalidIdTokenClaims ("Non-canonical base64url " <> label <> " in id_token"))

selectJwk ::
  IdTokenAlgorithm ->
  Text ->
  JwkSet ->
  Either OAuthProviderError Jwk
selectJwk algorithm keyId (JwkSet keys) =
  case filter matches keys of
    (jwk : _) -> Right jwk
    [] -> Left (OAuthUnknownIdTokenKey keyId)
  where
    algorithmText =
      case algorithm of
        IdTokenRs256 -> "RS256"
        IdTokenEs256 -> "ES256"
    matches jwk =
      jwk.jwkKeyId == Just keyId
        && maybe True (== algorithmText) jwk.jwkAlgorithm
        && maybe True (== "sig") jwk.jwkUse
        && keyTypeMatches algorithm jwk

keyTypeMatches :: IdTokenAlgorithm -> Jwk -> Bool
keyTypeMatches algorithm jwk =
  case algorithm of
    IdTokenRs256 ->
      jwk.jwkKeyType == "RSA"
        && jwk.jwkRsaModulus /= Nothing
        && jwk.jwkRsaExponent /= Nothing
    IdTokenEs256 ->
      jwk.jwkKeyType == "EC"
        && jwk.jwkCurve == Just "P-256"
        && jwk.jwkX /= Nothing
        && jwk.jwkY /= Nothing

verifyJwtSignature ::
  IdTokenAlgorithm ->
  Jwk ->
  ByteString ->
  ByteString ->
  Either OAuthProviderError ()
verifyJwtSignature algorithm jwk signingInput signature =
  case algorithm of
    IdTokenRs256 -> verifyRsaSignature jwk signingInput signature
    IdTokenEs256 -> verifyEcdsaSignature jwk signingInput signature

verifyRsaSignature :: Jwk -> ByteString -> ByteString -> Either OAuthProviderError ()
verifyRsaSignature jwk signingInput signature = do
  modulus <- requiredJwkField "n" jwk.jwkRsaModulus
  exponentRaw <- requiredJwkField "e" jwk.jwkRsaExponent
  modulusBytes <- decodeJwkBase64Url "n" modulus
  exponentBytes <- decodeJwkBase64Url "e" exponentRaw
  when (BS.take 1 modulusBytes == BS.singleton 0) $
    Left (OAuthInvalidIdTokenClaims "RSA modulus has a leading zero octet")
  when (BS.take 1 exponentBytes == BS.singleton 0) $
    Left (OAuthInvalidIdTokenClaims "RSA public exponent has a leading zero octet")
  let modulusInteger = bytesToInteger modulusBytes
      exponentInteger = bytesToInteger exponentBytes
  when (modulusInteger < 2 ^ (2047 :: Int)) $
    Left (OAuthInvalidIdTokenClaims "RS256 requires a modulus of at least 2048 bits")
  when (even modulusInteger) $
    Left (OAuthInvalidIdTokenClaims "RSA modulus must be odd")
  when (exponentInteger < 3) $
    Left (OAuthInvalidIdTokenClaims "RSA public exponent must be at least 3")
  when (even exponentInteger) $
    Left (OAuthInvalidIdTokenClaims "RSA public exponent must be odd")
  when (exponentInteger >= modulusInteger) $
    Left (OAuthInvalidIdTokenClaims "RSA public exponent must be less than modulus")
  let publicKey =
        PublicKey
          { public_size = BS.length modulusBytes
          , public_n = modulusInteger
          , public_e = exponentInteger
          }
  if RSA.verifyDigest publicKey (hash signingInput :: Digest SHA256) signature
    then Right ()
    else Left (OAuthInvalidIdTokenClaims "id_token signature is invalid")

verifyEcdsaSignature :: Jwk -> ByteString -> ByteString -> Either OAuthProviderError ()
verifyEcdsaSignature jwk signingInput signature = do
  xText <- requiredJwkField "x" jwk.jwkX
  yText <- requiredJwkField "y" jwk.jwkY
  xBytes <- decodeJwkBase64Url "x" xText
  yBytes <- decodeJwkBase64Url "y" yText
  if BS.length xBytes /= 32 || BS.length yBytes /= 32
    then Left (OAuthInvalidIdTokenClaims "ES256 public key coordinates must be 32 bytes")
    else
      if BS.length signature /= 64
        then Left (OAuthInvalidIdTokenClaims "ES256 signature must be 64 bytes")
        else do
          let curve = getCurveByName SEC_p256r1
              point = Point (bytesToInteger xBytes) (bytesToInteger yBytes)
              publicKey = ECDSA.PublicKey curve point
              (rBytes, sBytes) = BS.splitAt 32 signature
              ecdsaSignature =
                ECDSA.Signature (bytesToInteger rBytes) (bytesToInteger sBytes)
          if not (isPointValid curve point)
            then Left (OAuthInvalidIdTokenClaims "ES256 public key point is invalid")
            else
              if ECDSA.verify SHA256 publicKey ecdsaSignature signingInput
                then Right ()
                else Left (OAuthInvalidIdTokenClaims "id_token signature is invalid")

requiredJwkField :: Text -> Maybe Text -> Either OAuthProviderError Text
requiredJwkField label =
  maybe (Left (OAuthInvalidIdTokenClaims ("JWK is missing required " <> label))) Right

decodeJwkBase64Url :: Text -> Text -> Either OAuthProviderError ByteString
decodeJwkBase64Url label raw =
  case convertFromBase Base64URLUnpadded (TE.encodeUtf8 raw) of
    Left _ -> Left (OAuthInvalidIdTokenClaims ("Invalid base64url JWK " <> label))
    Right bytes
      | BS.null bytes -> Left (OAuthInvalidIdTokenClaims ("Empty JWK " <> label))
      | convertToBase Base64URLUnpadded (bytes :: ByteString) == TE.encodeUtf8 raw ->
          Right bytes
      | otherwise -> Left (OAuthInvalidIdTokenClaims ("Non-canonical base64url JWK " <> label))

bytesToInteger :: ByteString -> Integer
bytesToInteger =
  BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0

{- | Validates a signed OIDC ID token received directly from the provider's
back-channel TLS token endpoint per OIDC Core Section 3.1.3.7 (no
@jose@/@lens@ dependencies). Verifies the compact JWT signature against the
provider's JWKS, then checks exact @iss@, @aud@/@azp@, @exp@, @iat@ skew,
constant-time @nonce@ hash, non-empty @sub@, and strict boolean/@"true"@
@email_verified@.
-}
validateOidcIdTokenClaims ::
  OAuthProviderConfig ->
  Maybe Text ->
  UTCTime ->
  NominalDiffTime ->
  JwkSet ->
  Text ->
  Either OAuthProviderError OidcIdTokenClaims
validateOidcIdTokenClaims prov mExpectedNonceHash now skew jwks idTokenJwt =
  case T.splitOn "." idTokenJwt of
    [hdrSeg, payloadSeg, sigSeg]
      | not (T.null hdrSeg) && not (T.null payloadSeg) && not (T.null sigSeg) -> do
          headerBytes <- decodeJwtPart "header" hdrSeg
          header <-
            case eitherDecodeStrict' @IdTokenHeader headerBytes of
              Left err -> Left (OAuthInvalidIdTokenClaims ("Failed to decode id_token header: " <> T.pack err))
              Right parsed -> Right parsed
          case header.idTokenHeaderCritical of
            Just (_ : _) ->
              Left (OAuthInvalidIdTokenClaims "Unsupported critical id_token header parameters")
            _ -> Right ()
          algorithm <- parseIdTokenAlgorithm header.idTokenHeaderAlgorithm
          keyId <-
            maybe
              (Left (OAuthInvalidIdTokenClaims "id_token header is missing kid"))
              Right
              header.idTokenHeaderKeyId
          jwk <- selectJwk algorithm keyId jwks
          signature <- decodeJwtPart "signature" sigSeg
          verifyJwtSignature
            algorithm
            jwk
            (TE.encodeUtf8 (hdrSeg <> "." <> payloadSeg))
            signature
          payloadBytes <- decodeJwtPart "payload" payloadSeg
          raw <-
            case eitherDecodeStrict' @RawOidcClaims payloadBytes of
              Left err -> Left (OAuthInvalidIdTokenClaims ("Failed to decode id_token JSON: " <> T.pack err))
              Right r -> Right r
          auds <- parseAudienceValue raw.rocAud
          let nowSec = floor (utcTimeToPOSIXSeconds now) :: Integer
              skewSec = ceiling skew :: Integer
          case prov.expectedIssuer of
            Nothing -> Left (OAuthInvalidIdTokenClaims "Provider missing expectedIssuer configuration")
            Just expIss
              | raw.rocIss /= expIss ->
                  Left (OAuthInvalidIdTokenClaims ("Issuer mismatch: got " <> raw.rocIss))
              | T.null (T.strip raw.rocSub) ->
                  Left (OAuthInvalidIdTokenClaims "Empty sub claim in id_token")
              | prov.clientId `notElem` auds ->
                  Left (OAuthInvalidIdTokenClaims "Audience claim does not contain client_id")
              | length auds > 1 && raw.rocAzp /= Just prov.clientId ->
                  Left (OAuthInvalidIdTokenClaims "Multi-audience id_token missing matching azp claim")
              | Just azpVal <- raw.rocAzp
              , azpVal /= prov.clientId ->
                  Left (OAuthInvalidIdTokenClaims "azp claim does not match client_id")
              | raw.rocExp + skewSec <= nowSec ->
                  Left (OAuthInvalidIdTokenClaims "id_token is expired")
              | raw.rocIat > nowSec + skewSec ->
                  Left (OAuthInvalidIdTokenClaims "id_token iat is too far in the future")
              | otherwise -> do
                  case (mExpectedNonceHash, raw.rocNonce) of
                    (Just expectedHash, Just actualNonce)
                      | verifyOAuthHashConstantTime expectedHash (hashOAuthSecretText actualNonce) -> Right ()
                      | otherwise -> Left (OAuthInvalidIdTokenClaims "id_token nonce mismatch")
                    (Just _, Nothing) -> Left (OAuthInvalidIdTokenClaims "Missing required nonce claim in id_token")
                    (Nothing, _) -> Right ()
                  Right
                    OidcIdTokenClaims
                      { oidcIssuer = raw.rocIss
                      , oidcSubject = T.strip raw.rocSub
                      , oidcAudience = auds
                      , oidcAzp = raw.rocAzp
                      , oidcExp = raw.rocExp
                      , oidcIat = Just raw.rocIat
                      , oidcNonce = raw.rocNonce
                      , oidcEmail = raw.rocEmail >>= normalizeEmailText
                      , oidcEmailVerified = parseStrictEmailVerified raw.rocEmailVerified
                      , oidcName = raw.rocName >>= \n -> let s = T.strip n in if T.null s then Nothing else Just s
                      }
    _ -> Left (OAuthInvalidIdTokenClaims "Malformed JWT structure in id_token")

data GitHubUserPayload = GitHubUserPayload
  { ghuId :: !Integer
  , ghuLogin :: !Text
  , ghuName :: !(Maybe Text)
  }

instance FromJSON GitHubUserPayload where
  parseJSON = withObject "GitHubUserPayload" $ \o ->
    GitHubUserPayload
      <$> o .: "id"
      <*> o .: "login"
      <*> o .:? "name"

data GitHubEmailEntry = GitHubEmailEntry
  { gheEmail :: !Text
  , ghePrimary :: !Bool
  , gheVerified :: !Bool
  }

instance FromJSON GitHubEmailEntry where
  parseJSON = withObject "GitHubEmailEntry" $ \o ->
    GitHubEmailEntry
      <$> o .: "email"
      <*> o .: "primary"
      <*> o .: "verified"

maxOAuthHttpBodyBytes :: Int
maxOAuthHttpBodyBytes = 256 * 1024

requireHttpsEndpoint :: OAuthProviderConfig -> Text -> Either OAuthProviderError Text
requireHttpsEndpoint prov url
  | "https://" `T.isPrefixOf` T.toLower (T.strip url) = Right (T.strip url)
  | prov.allowInsecureHttpForLocalTest && isLoopbackHttpUrl url = Right (T.strip url)
  | otherwise = Left (OAuthInsecureEndpointRejected url)

isLoopbackHttpUrl :: Text -> Bool
isLoopbackHttpUrl url =
  let lower = T.toLower (T.strip url)
   in "http://127.0.0.1:" `T.isPrefixOf` lower
        || "http://127.0.0.1/" `T.isPrefixOf` lower
        || "http://localhost:" `T.isPrefixOf` lower
        || "http://[::1]:" `T.isPrefixOf` lower

summarizeHttpExceptionContent :: HttpExceptionContent -> Text
summarizeHttpExceptionContent ResponseTimeout = "provider response timed out"
summarizeHttpExceptionContent ConnectionTimeout = "provider connection timed out"
summarizeHttpExceptionContent (ConnectionFailure _) = "provider connection failed"
summarizeHttpExceptionContent (TooManyRedirects _) = "provider redirect rejected"
summarizeHttpExceptionContent (StatusCodeException resp _) =
  "provider returned HTTP " <> T.pack (show (statusCode (responseStatus resp)))
summarizeHttpExceptionContent (TlsNotSupported) = "TLS not supported by HTTP manager"
summarizeHttpExceptionContent (InternalException _) = "provider TLS or socket error"
summarizeHttpExceptionContent _ = "provider HTTP transport error"

readBoundedResponse :: Manager -> Request -> IO (Either OAuthProviderError (Int, ByteString))
readBoundedResponse mgr req = do
  let timedReq =
        req
          { responseTimeout = responseTimeoutMicro 10_000_000
          , redirectCount = 0
          }
  res <- try @SomeException $
    withResponse timedReq mgr $ \resp -> do
      let code = statusCode (responseStatus resp)
      chunks <- brReadSome (responseBody resp) (maxOAuthHttpBodyBytes + 1)
      let body = LBS.toStrict chunks
      if BS.length body > maxOAuthHttpBodyBytes
        then pure (Left (OAuthHttpExchangeFailed "Provider response exceeded 256 KiB cap"))
        else pure (Right (code, body))
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (HttpExceptionRequest _ content) <- fromException @HttpException ex ->
          pure (Left (OAuthHttpExchangeFailed (summarizeHttpExceptionContent content)))
      | Just (InvalidUrlException _ reason) <- fromException @HttpException ex ->
          pure (Left (OAuthHttpExchangeFailed ("Invalid provider URL: " <> T.pack reason)))
      | otherwise ->
          pure (Left (OAuthHttpExchangeFailed "Provider HTTP transport failure"))
    Right inner -> pure inner

oidcJwksCacheSeconds :: NominalDiffTime
oidcJwksCacheSeconds = 300

{- | Loads a provider JWKS through the bounded HTTP client. A fresh cache entry
is used unless @forceRefresh@ is set, which lets signature verification retry
once after a key rotation when the JWT's @kid@ is not in the cached set.
-}
providerJwks ::
  Manager ->
  JwksCache ->
  OAuthProviderConfig ->
  UTCTime ->
  Bool ->
  IO (Either OAuthProviderError JwkSet)
providerJwks mgr cache prov now forceRefresh =
  case prov.jwksUri of
    Nothing ->
      pure
        (Left (OAuthInvalidTokenResponse "OIDC provider is missing jwks_uri configuration"))
    Just uri -> do
      cached <-
        if forceRefresh
          then pure Nothing
          else lookupJwksCache cache uri now oidcJwksCacheSeconds
      case cached of
        Just keySet -> pure (Right keySet)
        Nothing -> do
          fetched <- fetchProviderJwks mgr prov uri
          case fetched of
            Left err -> pure (Left err)
            Right keySet -> do
              storeJwksCache cache uri now keySet
              pure (Right keySet)

fetchProviderJwks ::
  Manager ->
  OAuthProviderConfig ->
  Text ->
  IO (Either OAuthProviderError JwkSet)
fetchProviderJwks mgr prov rawUrl =
  case requireHttpsEndpoint prov rawUrl of
    Left err -> pure (Left err)
    Right jwksUrl -> do
      eReq <- try @SomeException (parseRequest (T.unpack jwksUrl))
      case eReq of
        Left ex
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise -> pure (Left (OAuthHttpExchangeFailed ("Invalid JWKS endpoint URL: " <> jwksUrl)))
        Right baseReq -> do
          let req =
                baseReq
                  { method = "GET"
                  , requestHeaders =
                      [ (hAccept, "application/json")
                      , (hUserAgent, "haskavel-oauth/0.3.0.1")
                      ]
                  }
          httpRes <- readBoundedResponse mgr req
          case httpRes of
            Left err -> pure (Left err)
            Right (codeSt, body)
              | codeSt < 200 || codeSt >= 300 ->
                  pure
                    ( Left
                        ( OAuthInvalidTokenResponse
                            ("JWKS endpoint returned HTTP " <> T.pack (show codeSt))
                        )
                    )
              | otherwise ->
                  case eitherDecodeStrict' @JwkSet body of
                    Left err ->
                      pure (Left (OAuthInvalidTokenResponse ("Malformed JWKS JSON: " <> T.pack err)))
                    Right keySet -> pure (Right keySet)

{- | Exchanges an authorization code + PKCE verifier directly over TLS (never
persisting access or refresh tokens) and returns a verified 'OAuthUserIdentity'.
-}
exchangeAuthorizationCode ::
  Manager ->
  JwksCache ->
  OAuthConfig ->
  OAuthProviderConfig ->
  Text ->
  PkceVerifier ->
  Maybe Text ->
  UTCTime ->
  IO (Either OAuthProviderError OAuthUserIdentity)
exchangeAuthorizationCode mgr jwksCache cfg prov code verifier mExpectedNonceHash now =
  case requireHttpsEndpoint prov prov.tokenEndpoint of
    Left err -> pure (Left err)
    Right tokUrl -> do
      eReq <- try @SomeException (parseRequest (T.unpack tokUrl))
      case eReq of
        Left ex
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise -> pure (Left (OAuthHttpExchangeFailed ("Invalid token endpoint URL: " <> tokUrl)))
        Right baseReq -> do
          let redirectUri = buildOAuthRedirectUri cfg prov.providerName
              formBody =
                renderSimpleQuery
                  False
                  [ ("grant_type", "authorization_code")
                  , ("code", TE.encodeUtf8 code)
                  , ("redirect_uri", TE.encodeUtf8 redirectUri)
                  , ("client_id", TE.encodeUtf8 prov.clientId)
                  , ("client_secret", exposeSecret prov.clientSecret)
                  , ("code_verifier", TE.encodeUtf8 verifier.unPkceVerifier)
                  ]
              req =
                baseReq
                  { method = "POST"
                  , requestHeaders =
                      [ (hContentType, "application/x-www-form-urlencoded")
                      , (hAccept, "application/json")
                      , (hUserAgent, "haskavel-oauth/0.3.0.1")
                      ]
                  , requestBody = RequestBodyBS formBody
                  }
          httpRes <- readBoundedResponse mgr req
          case httpRes of
            Left err -> pure (Left err)
            Right (codeSt, body)
              | codeSt < 200 || codeSt >= 300 ->
                  pure
                    ( Left
                        ( OAuthInvalidTokenResponse
                            ("Token endpoint returned HTTP " <> T.pack (show codeSt))
                        )
                    )
              | otherwise ->
                  case eitherDecodeStrict' @TokenEndpointPayload body of
                    Left err ->
                      pure (Left (OAuthInvalidTokenResponse ("Malformed token JSON: " <> T.pack err)))
                    Right tok ->
                      case tok.tepError of
                        Just provErr ->
                          pure (Left (OAuthInvalidTokenResponse ("Provider error: " <> provErr)))
                        Nothing ->
                          case prov.providerKind of
                            OAuthProviderGitHub ->
                              case tok.tepAccessToken of
                                Nothing ->
                                  pure (Left (OAuthInvalidTokenResponse "GitHub token response missing access_token"))
                                Just accessTok ->
                                  fetchGitHubIdentity mgr prov accessTok
                            _ ->
                              case tok.tepIdToken of
                                Nothing ->
                                  pure (Left (OAuthInvalidTokenResponse "OIDC token response missing id_token"))
                                Just idTok -> do
                                  eJwks <- providerJwks mgr jwksCache prov now False
                                  case eJwks of
                                    Left err -> pure (Left err)
                                    Right jwks ->
                                      case validateOidcIdTokenClaims prov mExpectedNonceHash now cfg.oauthClockSkewSeconds jwks idTok of
                                        Left (OAuthUnknownIdTokenKey _) -> do
                                          eFresh <- providerJwks mgr jwksCache prov now True
                                          case eFresh of
                                            Left err -> pure (Left err)
                                            Right fresh ->
                                              pure
                                                ( oidcIdentity prov
                                                    <$> validateOidcIdTokenClaims prov mExpectedNonceHash now cfg.oauthClockSkewSeconds fresh idTok
                                                )
                                        other ->
                                          pure (oidcIdentity prov <$> other)

oidcIdentity :: OAuthProviderConfig -> OidcIdTokenClaims -> OAuthUserIdentity
oidcIdentity prov claims =
  OAuthUserIdentity
    { oiProvider = prov.providerName
    , oiSubject = claims.oidcSubject
    , oiEmail = claims.oidcEmail
    , oiEmailVerified = claims.oidcEmailVerified
    , oiDisplayName = claims.oidcName
    }

fetchGitHubIdentity ::
  Manager ->
  OAuthProviderConfig ->
  Text ->
  IO (Either OAuthProviderError OAuthUserIdentity)
fetchGitHubIdentity mgr prov accessTok = do
  let userUrl = fromMaybe "https://api.github.com/user" prov.userInfoEndpoint
      emailsUrl = fromMaybe "https://api.github.com/user/emails" prov.emailsEndpoint
  case (requireHttpsEndpoint prov userUrl, requireHttpsEndpoint prov emailsUrl) of
    (Left err, _) -> pure (Left err)
    (_, Left err) -> pure (Left err)
    (Right uUrl, Right eUrl) -> do
      eUser <- fetchGitHubJson @GitHubUserPayload mgr accessTok uUrl
      case eUser of
        Left err -> pure (Left err)
        Right ghUser -> do
          eEmails <- fetchGitHubJson @[GitHubEmailEntry] mgr accessTok eUrl
          let (mEmail, isVerified) =
                case eEmails of
                  Right entries ->
                    case find (\e -> e.ghePrimary && e.gheVerified) entries of
                      Just verifiedPrimary ->
                        case normalizeEmailText verifiedPrimary.gheEmail of
                          Just em -> (Just em, True)
                          Nothing -> (Nothing, False)
                      Nothing ->
                        case find (.ghePrimary) entries of
                          Just unverifiedPrimary -> (normalizeEmailText unverifiedPrimary.gheEmail, False)
                          Nothing -> (Nothing, False)
                  Left _ -> (Nothing, False)
          pure $
            Right
              OAuthUserIdentity
                { oiProvider = prov.providerName
                , oiSubject = T.pack (show ghUser.ghuId)
                , oiEmail = mEmail
                , oiEmailVerified = isVerified
                , oiDisplayName = Just (fromMaybe ghUser.ghuLogin (ghUser.ghuName >>= nonEmptyText))
                }
  where
    nonEmptyText t =
      let s = T.strip t
       in if T.null s then Nothing else Just s

fetchGitHubJson ::
  forall a.
  FromJSON a =>
  Manager ->
  Text ->
  Text ->
  IO (Either OAuthProviderError a)
fetchGitHubJson mgr accessTok url = do
  eReq <- try @SomeException (parseRequest (T.unpack url))
  case eReq of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> pure (Left (OAuthGitHubProfileError ("Invalid GitHub URL: " <> url)))
    Right baseReq -> do
      let req =
            baseReq
              { method = "GET"
              , redactHeaders = Set.singleton hAuthorization
              , requestHeaders =
                  [ (hAuthorization, "Bearer " <> TE.encodeUtf8 accessTok)
                  , (hAccept, "application/vnd.github+json")
                  , (hUserAgent, "haskavel-oauth/0.3.0.1")
                  ]
              }
      res <- readBoundedResponse mgr req
      case res of
        Left err -> pure (Left err)
        Right (codeSt, body)
          | codeSt < 200 || codeSt >= 300 ->
              pure (Left (OAuthGitHubProfileError ("GitHub API returned HTTP " <> T.pack (show codeSt))))
          | otherwise ->
              case eitherDecodeStrict' @a body of
                Left err -> pure (Left (OAuthGitHubProfileError ("Malformed GitHub JSON: " <> T.pack err)))
                Right val -> pure (Right val)
