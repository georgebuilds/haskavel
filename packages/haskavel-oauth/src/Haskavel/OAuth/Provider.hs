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
import Crypto.Hash (Digest, SHA256, hash)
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
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (bimap, first)
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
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
import Haskavel.OAuth.IdTokenAlgorithm (IdTokenAlgorithm (..))
import Haskavel.OAuth.IdTokenPolicy (
  IdTokenPolicy,
  allowsAlgorithm,
  defaultIdTokenPolicy,
  idTokenAlgorithmName,
  parseIdTokenAlgorithm,
 )
import Haskavel.OAuth.Jwks (
  Jwk (..),
  JwkSet (..),
  JwksCache,
 )
import Haskavel.OAuth.JwsEcdsa (
  JwsEcdsa,
  bytesToInteger,
  jwsEcdsaCurve,
  verifyJwsEcdsa,
 )
import Haskavel.OAuth.KeySet (
  CachedKeySet (..),
  HasKeySetCache (..),
  KeySetCache,
  UnusableKey (..),
  cacheClock,
  decodeKeySet,
  keySetAge,
  lookupKeySet,
  refreshKeySet,
  storeKeySet,
 )
import Haskavel.OAuth.Pkce (
  OAuthNonce (..),
  OAuthState (..),
  PkceChallenge (..),
  PkceVerifier (..),
  hashOAuthSecretText,
  verifyOAuthHashConstantTime,
 )
import Haskavel.OAuth.StrictJson (decodeUnique)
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
  , idTokenHeaderHasCritical :: !Bool
  -- ^ Haskavel does not implement any critical extension, so presence is enough to refuse.
  }

instance FromJSON IdTokenHeader where
  parseJSON = withObject "IdTokenHeader" $ \obj ->
    IdTokenHeader
      <$> obj .: "alg"
      <*> obj .:? "kid"
      <*> pure (KeyMap.member "crit" obj)

-- | Resolves the header @alg@ and applies the provider's policy to it.
acceptedAlgorithm :: IdTokenPolicy -> Text -> Either OAuthProviderError IdTokenAlgorithm
acceptedAlgorithm policy name =
  case parseIdTokenAlgorithm name of
    Just algorithm
      | allowsAlgorithm policy algorithm -> Right algorithm
      | otherwise -> refuse ("id_token algorithm is not allowed for this provider: " <> name)
    Nothing
      | name == "none" -> refuse "Unsigned id_token algorithm is not allowed"
      | otherwise -> refuse ("Unsupported id_token algorithm: " <> name)
  where
    refuse = Left . OAuthInvalidIdTokenClaims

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
    algorithmText = idTokenAlgorithmName algorithm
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
    IdTokenEcdsa ecdsa ->
      jwk.jwkKeyType == "EC"
        && jwk.jwkCurve == Just (jwsEcdsaCurve ecdsa)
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
    IdTokenEcdsa ecdsa -> verifyEcdsaSignature ecdsa jwk signingInput signature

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

verifyEcdsaSignature ::
  JwsEcdsa -> Jwk -> ByteString -> ByteString -> Either OAuthProviderError ()
verifyEcdsaSignature ecdsa jwk signingInput signature = do
  xBytes <- requiredJwkField "x" jwk.jwkX >>= decodeJwkBase64Url "x"
  yBytes <- requiredJwkField "y" jwk.jwkY >>= decodeJwkBase64Url "y"
  first OAuthInvalidIdTokenClaims (verifyJwsEcdsa ecdsa xBytes yBytes signingInput signature)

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

-- | An ID token whose header passed every check that does not need a key.
data CheckedIdToken = CheckedIdToken
  { checkedAlgorithm :: !IdTokenAlgorithm
  , checkedKeyId :: !Text
  , checkedSigningInput :: !ByteString
  , checkedPayload :: !Text
  , checkedSignature :: !Text
  }

{- | Checks the token's shape, its header, and the provider's policy. This runs
before the keys are fetched, so a forbidden token does not cause a request.
-}
checkIdTokenHeader :: OAuthProviderConfig -> Text -> Either OAuthProviderError CheckedIdToken
checkIdTokenHeader prov idTokenJwt =
  case T.splitOn "." idTokenJwt of
    [hdrSeg, payloadSeg, sigSeg]
      | not (T.null hdrSeg) && not (T.null payloadSeg) && not (T.null sigSeg) -> do
          headerBytes <- decodeJwtPart "header" hdrSeg
          header <-
            first
              (OAuthInvalidIdTokenClaims . ("Failed to decode id_token header: " <>))
              (decodeUnique @IdTokenHeader headerBytes)
          when header.idTokenHeaderHasCritical $
            Left (OAuthInvalidIdTokenClaims "Unsupported critical id_token header parameters")
          algorithm <- acceptedAlgorithm prov.idTokenPolicy header.idTokenHeaderAlgorithm
          keyId <-
            maybe
              (Left (OAuthInvalidIdTokenClaims "id_token header is missing kid"))
              Right
              header.idTokenHeaderKeyId
          Right
            CheckedIdToken
              { checkedAlgorithm = algorithm
              , checkedKeyId = keyId
              , checkedSigningInput = TE.encodeUtf8 (hdrSeg <> "." <> payloadSeg)
              , checkedPayload = payloadSeg
              , checkedSignature = sigSeg
              }
    _ -> Left (OAuthInvalidIdTokenClaims "Malformed JWT structure in id_token")

{- | Validates a signed OIDC ID token received directly from the provider's
back-channel TLS token endpoint per OIDC Core Section 3.1.3.7 (no
@jose@/@lens@ dependencies). Refuses an algorithm outside the provider's
'IdTokenPolicy', verifies the compact JWT signature against the provider's JWKS, then checks exact @iss@, @aud@/@azp@, @exp@, @iat@ skew,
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
  checkIdTokenHeader prov idTokenJwt >>= verifyIdToken prov mExpectedNonceHash now skew jwks

-- | Verifies the signature of a checked token, and then its claims.
verifyIdToken ::
  OAuthProviderConfig ->
  Maybe Text ->
  UTCTime ->
  NominalDiffTime ->
  JwkSet ->
  CheckedIdToken ->
  Either OAuthProviderError OidcIdTokenClaims
verifyIdToken prov mExpectedNonceHash now skew jwks token = do
  jwk <- selectJwk token.checkedAlgorithm token.checkedKeyId jwks
  signature <- decodeJwtPart "signature" token.checkedSignature
  verifyJwtSignature token.checkedAlgorithm jwk token.checkedSigningInput signature
  payloadBytes <- decodeJwtPart "payload" token.checkedPayload
  raw <-
    first
      (OAuthInvalidIdTokenClaims . ("Failed to decode id_token JSON: " <>))
      (decodeUnique @RawOidcClaims payloadBytes)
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

{- | The shortest time between two refreshes that an unknown key ID causes for one
@jwks_uri@. A provider that keeps signing with a key it does not publish would
otherwise cause a request for every callback.
-}
unknownKeyRefreshSeconds :: NominalDiffTime
unknownKeyRefreshSeconds = 10

{- | Verifies a checked ID token with the provider's keys. Cached keys are used
for five minutes. A key ID that is missing from them causes one refresh, which
lets a sign-in succeed after a key rotation. A key that the provider publishes
but that Haskavel skipped does not cause a refresh.
-}
verifyWithProviderKeys ::
  Manager ->
  JwksCache ->
  OAuthProviderConfig ->
  UTCTime ->
  CheckedIdToken ->
  (JwkSet -> Either OAuthProviderError a) ->
  IO (Either OAuthProviderError a)
verifyWithProviderKeys mgr jwksCache prov now token verify =
  case prov.jwksUri of
    Nothing ->
      pure
        (Left (OAuthInvalidTokenResponse "OIDC provider is missing jwks_uri configuration"))
    Just uri -> do
      cached <- lookupKeySet cache uri
      -- Elapsed time, because a corrected system clock must not keep old keys.
      age <- traverse (keySetAge cache) cached
      case cached of
        Just keySet
          | age <= Just oidcJwksCacheSeconds ->
              case verifyWith keySet of
                Left (OAuthUnknownIdTokenKey _) ->
                  (>>= verifyWith)
                    <$> refreshKeySet cache uri unknownKeyRefreshSeconds keySet (fetchAndStore uri)
                result -> pure result
        _ -> (>>= verifyWith) <$> fetchAndStore uri
  where
    cache = keySetCache jwksCache :: KeySetCache JwkSet
    fetchAndStore uri = do
      since <- cacheClock cache
      fetched <- fetchProviderJwks mgr prov uri
      case fetched of
        Left err -> pure (Left err)
        Right (keys, unusable) -> Right <$> storeKeySet cache uri now since keys unusable
    verifyWith keySet =
      case verify keySet.cachedKeys of
        Left (OAuthUnknownIdTokenKey keyId)
          | Just key <- find (elem token.checkedKeyId . (.unusableKeyIds)) keySet.cachedUnusable ->
              Left
                ( OAuthInvalidTokenResponse
                    ("The provider's key " <> keyId <> " is not usable: " <> key.unusableReason)
                )
        result -> result

fetchProviderJwks ::
  Manager ->
  OAuthProviderConfig ->
  Text ->
  IO (Either OAuthProviderError (JwkSet, [UnusableKey]))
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
                      , (hUserAgent, "haskavel-oauth/0.3.0.2")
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
                  pure $
                    bimap
                      (OAuthInvalidTokenResponse . ("Invalid JWKS: " <>))
                      (first JwkSet)
                      (decodeKeySet body)

{- | GitHub sign-in reads the profile API and does not verify an ID token. A
configuration that also sets OIDC fields asks for a check that would not happen.
-}
refuseUnusedOidcSettings :: OAuthProviderConfig -> Either OAuthProviderError ()
refuseUnusedOidcSettings prov =
  when
    ( prov.providerKind == OAuthProviderGitHub
        && ( isJust prov.jwksUri
               || isJust prov.expectedIssuer
               || prov.idTokenPolicy /= defaultIdTokenPolicy
           )
    )
    $ Left
      ( OAuthInvalidTokenResponse
          "OAuthProviderGitHub does not verify ID tokens, so jwksUri, expectedIssuer, and idTokenPolicy must keep their defaults"
      )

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
  case refuseUnusedOidcSettings prov >> requireHttpsEndpoint prov prov.tokenEndpoint of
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
                      , (hUserAgent, "haskavel-oauth/0.3.0.2")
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
                                Just idTok ->
                                  case checkIdTokenHeader prov idTok of
                                    Left err -> pure (Left err)
                                    Right token ->
                                      fmap (oidcIdentity prov)
                                        <$> verifyWithProviderKeys
                                          mgr
                                          jwksCache
                                          prov
                                          now
                                          token
                                          ( \jwks ->
                                              verifyIdToken
                                                prov
                                                mExpectedNonceHash
                                                now
                                                cfg.oauthClockSkewSeconds
                                                jwks
                                                token
                                          )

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
                  , (hUserAgent, "haskavel-oauth/0.3.0.2")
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
