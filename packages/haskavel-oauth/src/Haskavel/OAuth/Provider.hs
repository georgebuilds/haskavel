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
import Data.Either (isRight, lefts)
import Data.Foldable (toList)
import Data.List (find, nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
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
  ps256,
  rs256,
 )
import Haskavel.OAuth.Jwks (
  Jwk (..),
  JwkSet (..),
  JwksCache,
 )
import Haskavel.OAuth.JwsEcdsa (
  JwsEcdsa,
  jwsEcdsaCurve,
  verifyJwsEcdsa,
 )
import Haskavel.OAuth.JwsMlDsa (JwsMlDsa, jwsMlDsaName, verifyJwsMlDsa)
import Haskavel.OAuth.JwsRsa (JwsRsa, verifyJwsRsa)
import Haskavel.OAuth.KeyMaterial (ecdsaCoordinates, mlDsaPublicKey, rsaPublicKey)
import Haskavel.OAuth.KeySet (
  Answer (..),
  CachedKeySet (..),
  HasKeySetCache (..),
  KeysTooOld (..),
  Need (..),
  UnusableKey (..),
  decodeKeySet,
  requestKeySet,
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
import System.Timeout (timeout)

data OAuthUserIdentity = OAuthUserIdentity
  { oiProvider :: !Text
  , oiSubject :: !Text
  -- ^ The provider's ID for the user, unchanged. Compare it exactly, also with the @sub@ of a UserInfo response that your code requests.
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

-- | The matching keys that the policy lets Haskavel use, at least one.
selectJwks :: IdTokenPolicy -> CheckedIdToken -> JwkSet -> Either OAuthProviderError [Jwk]
selectJwks policy token keys =
  case filter (isNothing . rsaKeyConflict policy keys) (matchingJwks token keys) of
    [] -> Left (OAuthUnknownIdTokenKey token.checkedKeyId)
    usable -> Right usable

{- | The number of keys that one token is checked with. RFC 7517 section 4.5 says that
keys should have different IDs, so more than one is rare. The limit bounds the work
for one token.
-}
maxKeysForToken :: Int
maxKeysForToken = 4

{- | Checks the signature with each key in the order of the key set, until one fits. The
error also names a key with the same ID that is not usable, because the token can be
signed by that one.
-}
verifyWithAnyKey :: CheckedIdToken -> [UnusableKey] -> [Jwk] -> ByteString -> Either Text ()
verifyWithAnyKey token unusable keys signature
  | any isRight results = Right ()
  | otherwise = Left (T.intercalate "; " (nub (lefts results)) <> tried <> unusableNote)
  where
    results =
      [ verifyJwtSignature token.checkedAlgorithm jwk token.checkedSigningInput signature
      | jwk <- take maxKeysForToken keys
      ]
    count = T.pack . show
    tried
      | length keys > maxKeysForToken =
          " (tried the first "
            <> count maxKeysForToken
            <> " of "
            <> count (length keys)
            <> " keys with this key ID)"
      | length keys > 1 = " (tried " <> count (length keys) <> " keys with this key ID)"
      | otherwise = ""
    unusableNote =
      foldMap
        (("; another key with this key ID is not usable: " <>) . (.unusableReason))
        (unusableKeyFor token unusable)

-- | The keys that fit the key ID and the algorithm of the token.
matchingJwks :: CheckedIdToken -> JwkSet -> [Jwk]
matchingJwks token (JwkSet keys) = filter matches keys
  where
    algorithm = token.checkedAlgorithm
    keyId = token.checkedKeyId
    algorithmText = idTokenAlgorithmName algorithm
    matches jwk =
      jwk.jwkKeyId == Just keyId
        && maybe True (== algorithmText) jwk.jwkAlgorithm
        && maybe True (== "sig") jwk.jwkUse
        && keyTypeMatches algorithm jwk

{- | RFC 8725 section 3.1: a key is used with one algorithm only. An RSA key fits
two, so a policy that allows both needs the provider to say which one each key is
for. Only the entries of this set count, so an entry that was skipped during decoding
does not. The modulus identifies the key, whatever its key ID. Comparing the encoded
values is enough, because 'rsaPublicKey' accepts one encoding of each number.
-}
rsaKeyConflict :: IdTokenPolicy -> JwkSet -> Jwk -> Maybe Text
rsaKeyConflict policy (JwkSet keys) jwk
  | jwk.jwkKeyType /= "RSA" || not (all (allowsAlgorithm policy) [rs256, ps256]) = Nothing
  | isNothing jwk.jwkAlgorithm =
      Just "the RSA key does not have an alg, and the policy allows RS256 and PS256"
  | all ((`elem` publishedFor) . Just . idTokenAlgorithmName) [rs256, ps256] =
      Just "the RSA key is published for both RS256 and PS256"
  | otherwise = Nothing
  where
    publishedFor =
      [ other.jwkAlgorithm
      | other <- keys
      , other.jwkKeyType == "RSA"
      , other.jwkRsaModulus == jwk.jwkRsaModulus
      ]

{- | Keys that fit the token, but that the policy does not let Haskavel use. They are
found here and not in the cache, because providers with different policies can share
a key set.
-}
conflictingKeys :: IdTokenPolicy -> CheckedIdToken -> JwkSet -> [UnusableKey]
conflictingKeys policy token keys =
  [ UnusableKey {unusableKeyIds = [token.checkedKeyId], unusableReason = reason}
  | Just reason <- rsaKeyConflict policy keys <$> matchingJwks token keys
  ]

-- | The first unusable key with the key ID of the token.
unusableKeyFor :: CheckedIdToken -> [UnusableKey] -> Maybe UnusableKey
unusableKeyFor token = find (elem token.checkedKeyId . (.unusableKeyIds))

-- | Replaces an unknown key error if one of the unusable keys has the token's key ID.
withUnusableReason ::
  CheckedIdToken -> [UnusableKey] -> Either OAuthProviderError a -> Either OAuthProviderError a
withUnusableReason token unusable result =
  case (result, unusableKeyFor token unusable) of
    (Left (OAuthUnknownIdTokenKey keyId), Just key) ->
      Left
        ( OAuthInvalidTokenResponse
            ("The provider's key " <> keyId <> " is not usable: " <> key.unusableReason)
        )
    _ -> result

keyTypeMatches :: IdTokenAlgorithm -> Jwk -> Bool
keyTypeMatches algorithm jwk =
  case algorithm of
    IdTokenRsa _ ->
      jwk.jwkKeyType == "RSA"
        && jwk.jwkRsaModulus /= Nothing
        && jwk.jwkRsaExponent /= Nothing
    IdTokenEcdsa ecdsa ->
      jwk.jwkKeyType == "EC"
        && jwk.jwkCurve == Just (jwsEcdsaCurve ecdsa)
        && jwk.jwkX /= Nothing
        && jwk.jwkY /= Nothing
    IdTokenMlDsa mlDsa ->
      jwk.jwkKeyType == "AKP"
        && jwk.jwkAlgorithm == Just (jwsMlDsaName mlDsa)
        && jwk.jwkPublicKey /= Nothing

verifyJwtSignature ::
  IdTokenAlgorithm ->
  Jwk ->
  ByteString ->
  ByteString ->
  Either Text ()
verifyJwtSignature algorithm jwk signingInput signature =
  case algorithm of
    IdTokenRsa rsa -> verifyRsaSignature rsa jwk signingInput signature
    IdTokenEcdsa ecdsa -> verifyEcdsaSignature ecdsa jwk signingInput signature
    IdTokenMlDsa mlDsa -> verifyMlDsaSignature mlDsa jwk signingInput signature

verifyRsaSignature :: JwsRsa -> Jwk -> ByteString -> ByteString -> Either Text ()
verifyRsaSignature rsa jwk signingInput signature = do
  publicKey <- rsaPublicKey jwk.jwkRsaModulus jwk.jwkRsaExponent
  if verifyJwsRsa rsa publicKey signingInput signature
    then Right ()
    else Left "id_token signature is invalid"

verifyEcdsaSignature :: JwsEcdsa -> Jwk -> ByteString -> ByteString -> Either Text ()
verifyEcdsaSignature ecdsa jwk signingInput signature = do
  (xBytes, yBytes) <- ecdsaCoordinates ecdsa jwk.jwkX jwk.jwkY
  verifyJwsEcdsa ecdsa xBytes yBytes signingInput signature

verifyMlDsaSignature :: JwsMlDsa -> Jwk -> ByteString -> ByteString -> Either Text ()
verifyMlDsaSignature mlDsa jwk signingInput signature = do
  publicKey <- mlDsaPublicKey mlDsa jwk.jwkPublicKey
  verifyJwsMlDsa mlDsa publicKey signingInput signature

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
'IdTokenPolicy', verifies the compact JWT signature against the provider's JWKS, then checks exact @iss@, @aud@ (only the client ID and 'trustedAudiences') and @azp@, @exp@, @iat@ skew,
constant-time @nonce@ hash, a @sub@ that is not empty or only whitespace, and strict boolean/@"true"@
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
  checkIdTokenHeader prov idTokenJwt >>= \token ->
    let unusable = conflictingKeys prov.idTokenPolicy token jwks
     in withUnusableReason token unusable $
          verifyIdToken prov mExpectedNonceHash now skew unusable jwks token

-- | Verifies the signature of a checked token, and then its claims.
verifyIdToken ::
  OAuthProviderConfig ->
  Maybe Text ->
  UTCTime ->
  NominalDiffTime ->
  [UnusableKey] ->
  JwkSet ->
  CheckedIdToken ->
  Either OAuthProviderError OidcIdTokenClaims
verifyIdToken prov mExpectedNonceHash now skew unusable jwks token = do
  keys <- selectJwks prov.idTokenPolicy token jwks
  signature <- decodeJwtPart "signature" token.checkedSignature
  first OAuthInvalidIdTokenClaims (verifyWithAnyKey token unusable keys signature)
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
          Left (OAuthInvalidIdTokenClaims "The sub claim in id_token is empty or only whitespace")
      | prov.clientId `notElem` auds ->
          Left (OAuthInvalidIdTokenClaims "Audience claim does not contain client_id")
      | length auds > 1 && raw.rocAzp /= Just prov.clientId ->
          Left (OAuthInvalidIdTokenClaims "Multi-audience id_token missing matching azp claim")
      | Just azpVal <- raw.rocAzp
      , azpVal /= prov.clientId ->
          Left (OAuthInvalidIdTokenClaims "azp claim does not match client_id")
      | any (`notElem` prov.clientId : prov.trustedAudiences) auds ->
          Left (OAuthInvalidIdTokenClaims (untrustedAudience prov.providerKind))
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
              , oidcSubject = raw.rocSub
              , oidcAudience = auds
              , oidcAzp = raw.rocAzp
              , oidcExp = raw.rocExp
              , oidcIat = Just raw.rocIat
              , oidcNonce = raw.rocNonce
              , oidcEmail = raw.rocEmail >>= normalizeEmailText
              , oidcEmailVerified = parseStrictEmailVerified raw.rocEmailVerified
              , oidcName = raw.rocName >>= \n -> let s = T.strip n in if T.null s then Nothing else Just s
              }

-- | The refused audience is token content, so the error does not repeat it.
untrustedAudience :: OAuthProviderKind -> Text
untrustedAudience kind =
  "id_token names an untrusted audience. If you trust every audience that this provider adds, list them in "
    <> case kind of
      OAuthProviderGoogle -> "OAUTH_GOOGLE_TRUSTED_AUDIENCES"
      _ -> "OAUTH_OIDC_TRUSTED_AUDIENCES"
    <> " or the trustedAudiences field"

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

{- | The time limit for one HTTP request to a provider, including the response
body. The @responseTimeout@ of http-client ends when the response headers arrive.
A DNS lookup cannot be interrupted, so a slow one can take longer than this.
-}
providerRequestMicroseconds :: Int
providerRequestMicroseconds = 10_000_000

readBoundedResponse :: Manager -> Request -> IO (Either OAuthProviderError (Int, ByteString))
readBoundedResponse mgr req = do
  let timedReq =
        req
          { responseTimeout = responseTimeoutMicro providerRequestMicroseconds
          , redirectCount = 0
          }
  res <- try @SomeException . timeout providerRequestMicroseconds $
    withResponse timedReq mgr $ \resp -> do
      let code = statusCode (responseStatus resp)
      chunks <- brReadSome (responseBody resp) (maxOAuthHttpBodyBytes + 1)
      let body = LBS.toStrict chunks
      if BS.length body > maxOAuthHttpBodyBytes
        then pure (Left (OAuthHttpExchangeFailed "Provider response exceeded 256 KiB cap"))
        else pure (Right (code, body))
  case res of
    Right Nothing -> pure (Left (OAuthHttpExchangeFailed (summarizeHttpExceptionContent ResponseTimeout)))
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (HttpExceptionRequest _ content) <- fromException @HttpException ex ->
          pure (Left (OAuthHttpExchangeFailed (summarizeHttpExceptionContent content)))
      | Just (InvalidUrlException _ reason) <- fromException @HttpException ex ->
          pure (Left (OAuthHttpExchangeFailed ("Invalid provider URL: " <> T.pack reason)))
      | otherwise ->
          pure (Left (OAuthHttpExchangeFailed "Provider HTTP transport failure"))
    Right (Just inner) -> pure inner

oidcJwksCacheSeconds :: NominalDiffTime
oidcJwksCacheSeconds = 300

{- | The shortest time between two refreshes that an unknown key ID causes for one
@jwks_uri@. A provider that keeps signing with a key it does not publish would
otherwise cause a request for every callback.
-}
unknownKeyRefreshSeconds :: NominalDiffTime
unknownKeyRefreshSeconds = 10

-- | The number of key requests that one token verification can start or join.
keyRequestBudget :: Int
keyRequestBudget = 2

{- | Verifies a checked ID token with the provider's keys. Keys are used for
five minutes from the start of their request, also when the response is late. A key
ID without a usable key in the cached set causes a refresh, which lets a sign-in
succeed after the provider rotates or corrects a key. Keys that this callback
requested do not cause a refresh, and neither does a signature that does not fit. A response that arrives too late causes another
request. All of this together uses at most 'keyRequestBudget' requests.
-}
verifyWithProviderKeys ::
  Manager ->
  JwksCache ->
  OAuthProviderConfig ->
  CheckedIdToken ->
  ([UnusableKey] -> JwkSet -> Either OAuthProviderError a) ->
  IO (Either OAuthProviderError a)
verifyWithProviderKeys mgr jwksCache prov token verify =
  -- The endpoint is checked before the cache, which can have keys that another
  -- provider fetched over HTTP.
  case maybe missingUri (requireHttpsEndpoint prov) prov.jwksUri of
    Left err -> pure (Left err)
    Right uri -> do
      let request need =
            requestKeySet (keySetCache jwksCache) uri need $
              fetchProviderJwks mgr uri >>= either throwIO pure
          -- Asks again after a late response while the budget allows it. Gives the
          -- rest of the budget, which is at least 1 with a cached set.
          ask budget need = do
            answer <- request need
            case answer of
              Cached _ -> pure (budget, answer)
              Requested (Left ex) | isTooOld ex, budget > 1 -> ask (budget - 1) need
              Requested _ -> pure (budget - 1, answer)
      (remaining, answer) <- ask keyRequestBudget (FreshWithin oidcJwksCacheSeconds)
      case answer of
        Cached keySet
          | Left (OAuthUnknownIdTokenKey _) <- attempt keySet -> do
              (_, newer) <-
                ask remaining (NewerThan keySet unknownKeyRefreshSeconds oidcJwksCacheSeconds)
              pure $ case newer of
                -- The reason for an unusable key says more than a failed refresh, but
                -- not more than keys that are too old.
                Requested (Left ex)
                  | not (isTooOld ex), isJust (unusableKeyFor token (unusableKeys keySet)) -> verifyWith keySet
                _ -> settle newer
        _ -> pure (settle answer)
  where
    missingUri =
      Left (OAuthInvalidTokenResponse "OIDC provider is missing jwks_uri configuration")
    isTooOld ex = fromException ex == Just KeysTooOld
    settle (Cached keySet) = verifyWith keySet
    settle (Requested (Right keySet)) = verifyWith keySet
    settle (Requested (Left ex))
      | isTooOld ex =
          Left (OAuthHttpExchangeFailed "The provider's keys were too old when they arrived")
    settle (Requested (Left ex)) =
      Left $
        fromMaybe
          (OAuthHttpExchangeFailed "The provider key request was cancelled")
          (fromException ex)
    unusableKeys keySet =
      conflictingKeys prov.idTokenPolicy token keySet.cachedKeys <> keySet.cachedUnusable
    attempt keySet = verify (unusableKeys keySet) keySet.cachedKeys
    verifyWith keySet = withUnusableReason token (unusableKeys keySet) (attempt keySet)

fetchProviderJwks :: Manager -> Text -> IO (Either OAuthProviderError (JwkSet, [UnusableKey]))
fetchProviderJwks mgr jwksUrl = do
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
      pure $ do
        (codeSt, body) <- httpRes
        when (codeSt < 200 || codeSt >= 300) $
          Left (OAuthInvalidTokenResponse ("JWKS endpoint returned HTTP " <> T.pack (show codeSt)))
        bimap (OAuthInvalidTokenResponse . ("Invalid JWKS: " <>)) (first JwkSet) (decodeKeySet body)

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
               || not (null prov.trustedAudiences)
               || "openid" `elem` concatMap T.words prov.scopes
           )
    )
    $ Left
      ( OAuthInvalidTokenResponse
          "OAuthProviderGitHub does not verify ID tokens, so jwksUri and expectedIssuer must be Nothing, idTokenPolicy must be the default, trustedAudiences must be empty, and scopes must not have openid"
      )

{- | Exchanges an authorization code + PKCE verifier directly over TLS (never
persisting access or refresh tokens) and returns a verified 'OAuthUserIdentity'.
The supplied 'UTCTime' is for the time claims of the ID token. The age of cached
keys comes from the clock of the 'JwksCache', because the token request can be slow.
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
                                          token
                                          ( \unusable jwks ->
                                              verifyIdToken
                                                prov
                                                mExpectedNonceHash
                                                now
                                                cfg.oauthClockSkewSeconds
                                                unusable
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
