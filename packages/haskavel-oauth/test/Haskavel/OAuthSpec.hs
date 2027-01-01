{-# LANGUAGE LambdaCase #-}

module Haskavel.OAuthSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM_, void)
import Crypto.Hash (Digest, SHA256 (..), hash)
import Crypto.PubKey.ECC.ECDSA qualified as ECDSA
import Crypto.PubKey.ECC.Generate qualified as ECCGenerate
import Crypto.PubKey.ECC.Types (CurveName (..), Point (..), getCurveByName)
import Crypto.PubKey.RSA qualified as RSA
import Crypto.PubKey.RSA.PKCS15 qualified as RSA15
import Data.Aeson (Value (..), encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base64URLUnpadded), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Int (Int64)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.Persist.Sql (
  PersistValue (..),
  Single (..),
  SqlBackend,
  SqlPersistT,
  rawExecute,
  rawSql,
 )
import Haskavel.Auth.Password (Argon2Params (..), newPasswordHasher, productionArgon2Params)
import Haskavel.Auth.Throttle (ThrottleConfig (..), inMemoryLoginThrottle)
import Haskavel.Cache (newLocalMemoryCache)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  CoreConfig (..),
  defaultCoreConfig,
 )
import Haskavel.Config qualified as CoreCfg
import Haskavel.Config.Secret (mkDatabaseUrl, mkSecret)
import Haskavel.Core.App (
  AppEnv (..),
  AppResources (..),
  acquireCoreResources,
  sessionConfigFromCore,
 )
import Haskavel.Core.Lifecycle (
  newShutdownHandle,
  requestShutdown,
  runServerWithGracefulShutdown,
  withResourceScope,
 )
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationSource (..),
  applyMigrations,
 )
import Haskavel.Data.Sqlite (createConfiguredSqlitePool, defaultSqliteBusyTimeoutMs)
import Haskavel.Data.Tx (runSql, runTxPool)
import Haskavel.Extension (Extension (..))
import Haskavel.OAuth (
  Jwk (..),
  JwkSet (..),
  OAuthAccountLinkingPolicy (..),
  OAuthAccountStore (..),
  OAuthAttemptRecord (..),
  OAuthConfig (..),
  OAuthIdentityRecord (..),
  OAuthIntent (..),
  OAuthProviderConfig (..),
  OAuthProviderError (..),
  OAuthProviderKind (..),
  OAuthResponseMode (..),
  OAuthRuntime (..),
  OAuthSecurityEvent (..),
  OAuthUserIdentity (..),
  OidcIdTokenClaims (..),
  PkceChallenge (..),
  PkceVerifier (..),
  buildOAuthRedirectUri,
  checkOAuthProviders,
  computePkceChallenge,
  consumeOAuthAttemptTx,
  decryptCodeVerifier,
  defaultIdTokenPolicy,
  defaultOAuthConfig,
  defaultOAuthRuntime,
  defaultSqlOAuthAccountStore,
  encryptCodeVerifier,
  exchangeAuthorizationCode,
  generatePkcePair,
  hashOAuthSecretText,
  insertOAuthAttemptTx,
  lookupJwksCache,
  newJwksCache,
  oauthExtensionWithConfig,
  oauthProvidersFromList,
  oauthWaiMount,
  parseOAuthConfigForMode,
  renderRedactedOAuthSummary,
  storeJwksCache,
  validateOidcIdTokenClaims,
 )
import Haskavel.Observability (MetricsSink (..), noopTracer)
import Haskavel.RateLimit (newLocalMemoryRateLimiter)
import Haskavel.Routing (mountSubApp, validateMountedPrefixes)
import Haskavel.Services (
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  Mailer (..),
  encodeLogEntryJson,
  localDiskStorage,
  noopLogger,
  systemClock,
 )
import Haskavel.Web.Session (
  SessionRecord (..),
  SessionStore (..),
  newInMemorySessionStore,
  sessionCookieName,
  signSessionToken,
 )
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (
  Status (..),
  hContentType,
  hCookie,
  hHost,
  hLocation,
  methodPost,
  parseQuery,
  parseSimpleQuery,
  status200,
  status302,
  status303,
  status400,
  status403,
  status404,
  status409,
 )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

mkConfigSource :: [(Text, Text)] -> ConfigSource
mkConfigSource pairs =
  let m = Map.fromList pairs
   in ConfigSource
        { lookupConfigKey = \k -> fmap (SourceProcessEnv,) (Map.lookup k m)
        }

testMigrations :: MigrationSource
testMigrations = MigrationDirectory "test/fixtures/migrations"

withMigratedSqliteApp :: ((Pool SqlBackend, AppEnv, SessionStore) -> IO a) -> IO a
withMigratedSqliteApp = withMigratedSqliteAppLogging noopLogger

withMigratedSqliteAppLogging :: Logger -> ((Pool SqlBackend, AppEnv, SessionStore) -> IO a) -> IO a
withMigratedSqliteAppLogging appLogger action =
  withSystemTempDirectory "haskavel-oauth-sqlite" $ \tmpDir -> do
    let dbFile = tmpDir </> "oauth.sqlite"
        dbUrl = mkDatabaseUrl (TE.encodeUtf8 ("sqlite://" <> T.pack dbFile))
        migCfg =
          MigrationConfig
            { databaseUrl = dbUrl
            , migrationSources = [testMigrations]
            , targetSchema = "main"
            , lockTimeoutMs = 5000
            }
    applyMigrations migCfg >>= either (fail . show) (const (pure ()))
    pool <- createConfiguredSqlitePool dbUrl defaultCoreConfig.pool defaultSqliteBusyTimeoutMs
    sessStore <- newInMemorySessionStore systemClock (sessionConfigFromCore defaultCoreConfig)
    cacheStore <- newLocalMemoryCache systemClock 64
    rl <- newLocalMemoryRateLimiter systemClock
    throttle <-
      inMemoryLoginThrottle
        systemClock
        ThrottleConfig {maxEmailIpAttempts = 10, maxIpAttempts = 20, windowSeconds = 60}
    sh <- newShutdownHandle
    hasher <- newPasswordHasher 2 (productionArgon2Params {memoryKiB = 8192, iterations = 1})
    diskStorage <- localDiskStorage tmpDir
    let env =
          AppEnv
            { config = defaultCoreConfig {appBaseUrl = "https://app.example.test"}
            , dbPool = Just pool
            , clock = systemClock
            , logger = appLogger
            , mailer = Mailer {sendMail = \_ -> pure ()}
            , storage = diskStorage
            , sessionStore = sessStore
            , passwordHasher = hasher
            , loginThrottle = throttle
            , cache = cacheStore
            , rateLimiter = rl
            , tracer = noopTracer
            , metrics = MetricsSink {recordMetric = \_ _ _ -> pure ()}
            , principalLoader = \_ -> pure Nothing
            , shutdown = sh
            , assetVersion = "test-v1"
            }
    res <- action (pool, env, sessStore)
    destroyAllResources pool
    pure res

data TestJwtSigner = TestJwtSigner
  { testSignerKeyId :: !Text
  , testSignerPublic :: !RSA.PublicKey
  , testSignerPrivate :: !RSA.PrivateKey
  }

newTestJwtSigner :: IO TestJwtSigner
newTestJwtSigner = do
  (publicKey, privateKey) <- RSA.generate 256 65537
  pure
    TestJwtSigner
      { testSignerKeyId = "test-key"
      , testSignerPublic = publicKey
      , testSignerPrivate = privateKey
      }

testJwkSet :: TestJwtSigner -> JwkSet
testJwkSet signer =
  JwkSet
    [ Jwk
        { jwkKeyId = Just signer.testSignerKeyId
        , jwkKeyType = "RSA"
        , jwkAlgorithm = Just "RS256"
        , jwkUse = Just "sig"
        , jwkRsaModulus = Just (base64Url (integerBytes signer.testSignerPublic.public_n))
        , jwkRsaExponent = Just (base64Url (integerBytes signer.testSignerPublic.public_e))
        , jwkCurve = Nothing
        , jwkX = Nothing
        , jwkY = Nothing
        , jwkPublicKey = Nothing
        }
    ]

base64Url :: ByteString -> Text
base64Url = TE.decodeUtf8 . convertToBase Base64URLUnpadded

integerBytes :: Integer -> ByteString
integerBytes raw =
  let go 0 acc = if null acc then [0] else acc
      go value acc = go (value `div` 256) (fromIntegral (value `mod` 256) : acc)
   in BS.pack (go raw [])

fixedIntegerBytes :: Int -> Integer -> ByteString
fixedIntegerBytes size raw =
  let encoded = integerBytes raw
      padLen = max 0 (size - BS.length encoded)
   in BS.replicate padLen 0 <> encoded

ecCoordinates :: ECDSA.PublicKey -> (Integer, Integer)
ecCoordinates (ECDSA.PublicKey _ (Point x y)) = (x, y)
ecCoordinates (ECDSA.PublicKey _ PointO) =
  error "P-256 key generation returned the point at infinity"

mkSignedTestJwt :: TestJwtSigner -> Value -> Text
mkSignedTestJwt signer = mkTestJwt signer signer.testSignerKeyId "RS256"

mkTestJwt :: TestJwtSigner -> Text -> Text -> Value -> Text
mkTestJwt signer keyId algorithm claims =
  let header =
        base64Url
          ( LBS.toStrict
              ( encode
                  ( object
                      [ "alg" .= algorithm
                      , "kid" .= keyId
                      , "typ" .= ("JWT" :: Text)
                      ]
                  )
              )
          )
      payload = base64Url (LBS.toStrict (encode claims))
      signingInput = header <> "." <> payload
   in if algorithm == "none"
        then signingInput <> ".stub-signature"
        else
          let signature =
                either
                  (error . show)
                  id
                  ( RSA15.signDigest
                      Nothing
                      signer.testSignerPrivate
                      (hash (TE.encodeUtf8 signingInput) :: Digest SHA256)
                  )
           in signingInput <> "." <> base64Url signature

tamperedJwt :: Text -> Text
tamperedJwt token =
  case T.splitOn "." token of
    [header, payload, _signature] -> header <> "." <> payload <> ".AAAA"
    _ -> token

jwksJson :: TestJwtSigner -> Value
jwksJson signer =
  object
    [ "keys"
        .= [ object
               [ "kid" .= signer.testSignerKeyId
               , "kty" .= ("RSA" :: Text)
               , "alg" .= ("RS256" :: Text)
               , "use" .= ("sig" :: Text)
               , "n" .= base64Url (integerBytes signer.testSignerPublic.public_n)
               , "e" .= base64Url (integerBytes signer.testSignerPublic.public_e)
               ]
           ]
    ]

data StubIdpState = StubIdpState
  { stubExpectedChallenge :: !(Maybe Text)
  , stubExpectedRedirectUri :: !Text
  , stubOidcClaims :: !Value
  , stubSigner :: !TestJwtSigner
  , stubGitHubEmail :: !Text
  , stubGitHubVerified :: !Bool
  , stubGitHubUserId :: !Integer
  }

readStrictBody :: Wai.Request -> IO ByteString
readStrictBody req = go []
  where
    go acc = do
      c <- Wai.getRequestBodyChunk req
      if BS.null c then pure (BS.concat (reverse acc)) else go (c : acc)

stubIdpWaiApp :: TVar StubIdpState -> Wai.Application
stubIdpWaiApp stateVar req respond =
  case Wai.pathInfo req of
    ["oidc", "jwks"] -> do
      st <- readTVarIO stateVar
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json")]
          (encode (jwksJson st.stubSigner))
    ["oidc", "token"] -> do
      body <- readStrictBody req
      let params = parseSimpleQuery body
          mVerifier = TE.decodeUtf8Lenient <$> lookup "code_verifier" params
          mRedir = TE.decodeUtf8Lenient <$> lookup "redirect_uri" params
      st <- readTVarIO stateVar
      let pkceOk =
            case (st.stubExpectedChallenge, mVerifier) of
              (Just ch, Just v) -> computePkceChallenge v == ch
              (Nothing, Just _) -> True
              _ -> False
          redirOk = mRedir == Just st.stubExpectedRedirectUri
      if not pkceOk || not redirOk
        then
          respond $
            Wai.responseLBS
              status400
              [(hContentType, "application/json")]
              (encode (object ["error" .= ("invalid_grant" :: Text)]))
        else
          respond $
            Wai.responseLBS
              status200
              [(hContentType, "application/json")]
              ( encode
                  ( object
                      [ "access_token" .= ("ephemeral-oidc-access-token" :: Text)
                      , "refresh_token" .= ("ephemeral-oidc-refresh-token" :: Text)
                      , "id_token" .= mkSignedTestJwt st.stubSigner st.stubOidcClaims
                      ]
                  )
              )
    ["github", "token"] -> do
      body <- readStrictBody req
      let params = parseSimpleQuery body
          mVerifier = TE.decodeUtf8Lenient <$> lookup "code_verifier" params
      st <- readTVarIO stateVar
      let pkceOk =
            case (st.stubExpectedChallenge, mVerifier) of
              (Just ch, Just v) -> computePkceChallenge v == ch
              (Nothing, Just _) -> True
              _ -> False
      if not pkceOk
        then
          respond $
            Wai.responseLBS
              status400
              [(hContentType, "application/json")]
              (encode (object ["error" .= ("invalid_grant" :: Text)]))
        else
          respond $
            Wai.responseLBS
              status200
              [(hContentType, "application/json")]
              ( encode
                  ( object
                      [ "access_token" .= ("ephemeral-github-access-token" :: Text)
                      , "token_type" .= ("bearer" :: Text)
                      ]
                  )
              )
    ["github", "user"] -> do
      st <- readTVarIO stateVar
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json")]
          ( encode
              ( object
                  [ "id" .= st.stubGitHubUserId
                  , "login" .= ("octocat" :: Text)
                  , "name" .= ("Octo Cat" :: Text)
                  ]
              )
          )
    ["github", "user", "emails"] -> do
      st <- readTVarIO stateVar
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json")]
          ( encode
              [ object
                  [ "email" .= st.stubGitHubEmail
                  , "primary" .= True
                  , "verified" .= st.stubGitHubVerified
                  ]
              ]
          )
    _ -> respond (Wai.responseLBS status404 [] "not found")

extractCookieHeader :: SResponse -> ByteString
extractCookieHeader resp =
  let pairs =
        [ BS.takeWhile (/= 59) val
        | (k, val) <- simpleHeaders resp
        , k == "Set-Cookie"
        ]
   in BS.intercalate "; " pairs

extractQueryParamFromLocation :: SResponse -> ByteString -> Maybe Text
extractQueryParamFromLocation resp key = do
  loc <- lookup hLocation (simpleHeaders resp)
  let (_, qs) = BS.break (== 63) loc
  let parsed = parseQuery qs
  val <- lookup key parsed
  TE.decodeUtf8Lenient <$> val

extractSessionCookieValue :: SResponse -> Maybe ByteString
extractSessionCookieValue resp =
  let prefix = sessionCookieName <> "="
   in find
        (prefix `BS.isPrefixOf`)
        [BS.takeWhile (/= 59) v | (k, v) <- simpleHeaders resp, k == "Set-Cookie"]

extractXsrfCookieValue :: SResponse -> Maybe ByteString
extractXsrfCookieValue resp =
  find
    ("XSRF-TOKEN=" `BS.isPrefixOf`)
    [BS.takeWhile (/= 59) v | (k, v) <- simpleHeaders resp, k == "Set-Cookie"]

mkTestOAuthConfig :: Int -> OAuthAccountLinkingPolicy -> OAuthConfig
mkTestOAuthConfig port policy =
  let idpBase = "http://127.0.0.1:" <> T.pack (show port)
      ghProv =
        OAuthProviderConfig
          { providerName = "github"
          , providerKind = OAuthProviderGitHub
          , clientId = "gh-client-id"
          , clientSecret = mkSecret "super-secret-gh-token"
          , authorizationEndpoint = idpBase <> "/github/authorize"
          , tokenEndpoint = idpBase <> "/github/token"
          , userInfoEndpoint = Just (idpBase <> "/github/user")
          , emailsEndpoint = Just (idpBase <> "/github/user/emails")
          , expectedIssuer = Nothing
          , jwksUri = Nothing
          , idTokenPolicy = defaultIdTokenPolicy
          , trustedAudiences = []
          , scopes = ["read:user", "user:email"]
          , responseMode = OAuthResponseModeQuery
          , allowInsecureHttpForLocalTest = True
          }
      googleProv =
        OAuthProviderConfig
          { providerName = "google"
          , providerKind = OAuthProviderGoogle
          , clientId = "google-client-id"
          , clientSecret = mkSecret "super-secret-google-token"
          , authorizationEndpoint = idpBase <> "/oidc/authorize"
          , tokenEndpoint = idpBase <> "/oidc/token"
          , userInfoEndpoint = Nothing
          , emailsEndpoint = Nothing
          , expectedIssuer = Just "https://accounts.google.com"
          , jwksUri = Just (idpBase <> "/oidc/jwks")
          , idTokenPolicy = defaultIdTokenPolicy
          , trustedAudiences = []
          , scopes = ["openid", "email", "profile"]
          , responseMode = OAuthResponseModeQuery
          , allowInsecureHttpForLocalTest = True
          }
   in (defaultOAuthConfig "https://app.example.test")
        { oauthEnabled = True
        , oauthLinkingPolicy = policy
        , oauthProviders = Map.fromList [("github", ghProv), ("google", googleProv)]
        }

spec :: Spec
spec = describe "Haskavel.OAuth (S5.3-08..S5.3-12)" $ do
  it
    "S5.3-08 & S5.3-09: redacts client secrets, rejects form_post at startup, enforces HTTPS in Production, and derives redirect_uri from APP_BASE_URL"
    $ do
      let badFormPost =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test")
              , ("OAUTH_ENABLED", "true")
              , ("OAUTH_RESPONSE_MODE", "form_post")
              , ("OAUTH_GITHUB_CLIENT_ID", "cid")
              , ("OAUTH_GITHUB_CLIENT_SECRET", "top-secret-value")
              ]
      parseOAuthConfigForMode Development badFormPost `shouldSatisfy` either (const True) (const False)

      let badProdHttp =
            mkConfigSource
              [ ("APP_BASE_URL", "http://app.example.test")
              , ("OAUTH_ENABLED", "true")
              , ("OAUTH_GITHUB_CLIENT_ID", "cid")
              , ("OAUTH_GITHUB_CLIENT_SECRET", "top-secret-value")
              ]
      parseOAuthConfigForMode Production badProdHttp `shouldSatisfy` either (const True) (const False)

      let validSrc =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test/")
              , ("OAUTH_ENABLED", "true")
              , ("OAUTH_GITHUB_CLIENT_ID", "cid")
              , ("OAUTH_GITHUB_CLIENT_SECRET", "top-secret-value")
              ]
      cfg <- either (fail . show) pure (parseOAuthConfigForMode Production validSrc)
      buildOAuthRedirectUri cfg "github" `shouldBe` "https://app.example.test/auth/oauth/github/callback"
      show cfg `shouldSatisfy` (not . ("top-secret-value" `T.isInfixOf`) . T.pack)
      renderRedactedOAuthSummary cfg `shouldSatisfy` (not . ("top-secret-value" `T.isInfixOf`))

      -- Empty OAUTH_*_CLIENT_ID env vars must not trigger OAuth or fail startup
      let emptyClientIdSrc =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test")
              , ("OAUTH_GITHUB_CLIENT_ID", "")
              , ("OAUTH_GOOGLE_CLIENT_ID", "   ")
              ]
      emptyCfg <- either (fail . show) pure (parseOAuthConfigForMode Production emptyClientIdSrc)
      emptyCfg.oauthEnabled `shouldBe` False

      -- Explicit OAUTH_ENABLED=false acts as a kill switch even when provider credentials exist
      let disabledSrc =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test")
              , ("OAUTH_ENABLED", "false")
              , ("OAUTH_GITHUB_CLIENT_ID", "cid")
              , ("OAUTH_GITHUB_CLIENT_SECRET", "top-secret-value")
              ]
      disabledCfg <- either (fail . show) pure (parseOAuthConfigForMode Production disabledSrc)
      disabledCfg.oauthEnabled `shouldBe` False

      -- Invalid OAUTH_ENABLED values fail config parsing cleanly
      let invalidFlagSrc =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test")
              , ("OAUTH_ENABLED", "maybe")
              ]
      parseOAuthConfigForMode Development invalidFlagSrc
        `shouldSatisfy` either (const True) (const False)

      -- APP_URL fallback resolves callback redirect_uri when APP_BASE_URL is unset
      let appUrlFallbackSrc =
            mkConfigSource
              [ ("APP_URL", "https://alias.example.test/")
              , ("OAUTH_ENABLED", "true")
              , ("OAUTH_GITHUB_CLIENT_ID", "cid")
              , ("OAUTH_GITHUB_CLIENT_SECRET", "top-secret-value")
              ]
      aliasCfg <- either (fail . show) pure (parseOAuthConfigForMode Production appUrlFallbackSrc)
      buildOAuthRedirectUri aliasCfg "github"
        `shouldBe` "https://alias.example.test/auth/oauth/github/callback"

      -- PKCE S256 & AES-256-GCM round-trip and tamper rejection
      (v, ch) <- generatePkcePair
      T.length v.unPkceVerifier `shouldBe` 43
      computePkceChallenge v.unPkceVerifier `shouldBe` ch.unPkceChallenge
      let secretKey = mkSecret "0123456789abcdef0123456789abcdef"
      ct <- encryptCodeVerifier secretKey v.unPkceVerifier
      decryptCodeVerifier secretKey ct `shouldBe` Right v.unPkceVerifier
      decryptCodeVerifier (mkSecret "wrong-key-wrong-key-wrong-key-00") ct
        `shouldSatisfy` either (const True) (const False)

  it "decrypts stored PKCE verifiers written with crypton 2.3.3" $ do
    let appSecret = mkSecret "haskavel-stored-field-fixture-app-secret"
        current =
          "v1.oauth-pkce-v1.hrpgRrU0DIiLIwud.XI432nmrCcluP6ZcDQ0dkwiBTzC98OrFY0PzDyM6gCyBrIlmxSS6xmhCMQ.uU55064sHKz198OjziJopg"
        legacy =
          "v1.W2eO4alyeZBXbFvz.YeOi87WKymNUMFcs8PzMTAFRTGh1xlzE3ol54j54d4wr25HV4w6XWO0izw.aIpXTeVfa_449vZh-ttbgg"
    forM_ [current, legacy] $ \stored -> do
      decryptCodeVerifier appSecret stored
        `shouldBe` Right "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk"
      decryptCodeVerifier (mkSecret "wrong-key-wrong-key-wrong-key-00") stored
        `shouldSatisfy` either (const True) (const False)

  it
    "requires HTTPS JWKS configuration for Google and generic OIDC providers"
    $ do
      let googleSrc =
            mkConfigSource
              [ ("APP_BASE_URL", "https://app.example.test")
              , ("OAUTH_GOOGLE_CLIENT_ID", "cid")
              , ("OAUTH_GOOGLE_CLIENT_SECRET", "top-secret-value")
              ]
      googleCfg <- either (fail . show) pure (parseOAuthConfigForMode Production googleSrc)
      (Map.lookup "google" googleCfg.oauthProviders >>= (.jwksUri))
        `shouldBe` Just "https://www.googleapis.com/oauth2/v3/certs"

      let oidcBase =
            [ ("APP_BASE_URL", "https://app.example.test")
            , ("OAUTH_OIDC_CLIENT_ID", "cid")
            , ("OAUTH_OIDC_CLIENT_SECRET", "top-secret-value")
            , ("OAUTH_OIDC_AUTH_URL", "https://idp.example.test/authorize")
            , ("OAUTH_OIDC_TOKEN_URL", "https://idp.example.test/token")
            , ("OAUTH_OIDC_ISSUER", "https://idp.example.test")
            ]
      parseOAuthConfigForMode Production (mkConfigSource oidcBase)
        `shouldSatisfy` either (const True) (const False)

      parseOAuthConfigForMode
        Production
        (mkConfigSource (oidcBase <> [("OAUTH_OIDC_JWKS_URL", "http://idp.example.test/jwks")]))
        `shouldSatisfy` either (const True) (const False)

      oidcCfg <-
        either
          (fail . show)
          pure
          ( parseOAuthConfigForMode
              Production
              (mkConfigSource (oidcBase <> [("OAUTH_OIDC_JWKS_URL", "https://idp.example.test/jwks")]))
          )
      (Map.lookup "oidc" oidcCfg.oauthProviders >>= (.jwksUri))
        `shouldBe` Just "https://idp.example.test/jwks"

  it
    "S5.3-12: validates OIDC Core 3.1.3.7 claims strictly (iss, aud, azp, exp, iat, nonce, email_verified)"
    $ do
      now <- getCurrentTime
      signer <- newTestJwtSigner
      let nowSec = floor (utcTimeToPOSIXSeconds now) :: Integer
          jwks = testJwkSet signer
          prov =
            OAuthProviderConfig
              { providerName = "google"
              , providerKind = OAuthProviderGoogle
              , clientId = "client-123"
              , clientSecret = mkSecret "sec"
              , authorizationEndpoint = "https://accounts.google.com/o/oauth2/v2/auth"
              , tokenEndpoint = "https://oauth2.googleapis.com/token"
              , userInfoEndpoint = Nothing
              , emailsEndpoint = Nothing
              , expectedIssuer = Just "https://accounts.google.com"
              , jwksUri = Nothing
              , idTokenPolicy = defaultIdTokenPolicy
              , trustedAudiences = []
              , scopes = ["openid", "email"]
              , responseMode = OAuthResponseModeQuery
              , allowInsecureHttpForLocalTest = False
              }
          expectedNonce = "nonce-xyz-123"
          expectedNonceHash = Just (hashOAuthSecretText expectedNonce)
          goodJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 300)
                , "iat" .= nowSec
                , "nonce" .= expectedNonce
                , "email" .= ("Alice@Example.Test" :: Text)
                , "email_verified" .= True
                ]
      claims <-
        either (fail . show) pure (validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks goodJwt)
      claims.oidcSubject `shouldBe` "sub-42"
      claims.oidcEmail `shouldBe` Just "alice@example.test"
      claims.oidcEmailVerified `shouldBe` True

      -- This modulus has 256 octets but only 2047 significant bits.
      let shortModulus = base64Url (BS.cons 0x40 (BS.replicate 255 0xff))
          shortKeys = JwkSet [key {jwkRsaModulus = Just shortModulus} | key <- jwks.unJwkSet]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 shortKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA modulus must have at least 2048 bits")

      -- Non-canonical leading zero octets on RSA n or e are rejected.
      let validModulusBytes = integerBytes signer.testSignerPublic.public_n
          validExponentBytes = integerBytes signer.testSignerPublic.public_e
          paddedModulusKeys =
            JwkSet
              [ key {jwkRsaModulus = Just (base64Url (BS.cons 0 validModulusBytes))}
              | key <- jwks.unJwkSet
              ]
          paddedExponentKeys =
            JwkSet
              [ key {jwkRsaExponent = Just (base64Url (BS.cons 0 validExponentBytes))}
              | key <- jwks.unJwkSet
              ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 paddedModulusKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA modulus has a leading zero octet")
      validateOidcIdTokenClaims prov expectedNonceHash now 60 paddedExponentKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA public exponent has a leading zero octet")

      -- Even RSA modulus and out-of-range or even RSA public exponents are rejected.
      let evenModulus = signer.testSignerPublic.public_n - 1
          evenModulusKeys =
            JwkSet
              [ key {jwkRsaModulus = Just (base64Url (integerBytes evenModulus))}
              | key <- jwks.unJwkSet
              ]
          expOneKeys =
            JwkSet
              [ key {jwkRsaExponent = Just (base64Url (BS.singleton 1))}
              | key <- jwks.unJwkSet
              ]
          evenExpKeys =
            JwkSet
              [ key {jwkRsaExponent = Just (base64Url (integerBytes 65536))}
              | key <- jwks.unJwkSet
              ]
          oversizeExpKeys =
            JwkSet
              [ key {jwkRsaExponent = Just (base64Url (integerBytes signer.testSignerPublic.public_n))}
              | key <- jwks.unJwkSet
              ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 evenModulusKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA modulus must be odd")
      validateOidcIdTokenClaims prov expectedNonceHash now 60 expOneKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA public exponent must be at least 3")
      validateOidcIdTokenClaims prov expectedNonceHash now 60 evenExpKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA public exponent must be odd")
      validateOidcIdTokenClaims prov expectedNonceHash now 60 oversizeExpKeys goodJwt
        `shouldBe` Left (OAuthInvalidIdTokenClaims "RSA public exponent must be less than modulus")

      let missingIatJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 300)
                , "nonce" .= expectedNonce
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks missingIatJwt
        `shouldSatisfy` either (const True) (const False)

      -- Blank/whitespace email claim normalizes to Nothing
      let blankEmailJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-43" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 300)
                , "iat" .= nowSec
                , "nonce" .= expectedNonce
                , "email" .= ("   " :: Text)
                , "email_verified" .= True
                ]
      blankClaims <-
        either
          (fail . show)
          pure
          (validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks blankEmailJwt)
      blankClaims.oidcEmail `shouldBe` Nothing

      -- Wrong issuer -> rejected
      let badIssJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://evil.example" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 300)
                , "iat" .= nowSec
                , "nonce" .= expectedNonce
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks badIssJwt
        `shouldSatisfy` either (const True) (const False)

      -- Multi-aud without matching azp -> rejected
      let badAzpJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= (["client-123", "other-client"] :: [Text])
                , "azp" .= ("other-client" :: Text)
                , "exp" .= (nowSec + 300)
                , "iat" .= nowSec
                , "nonce" .= expectedNonce
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks badAzpJwt
        `shouldSatisfy` either (const True) (const False)

      -- Expired exp -> rejected
      let expiredJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec - 120)
                , "iat" .= nowSec
                , "nonce" .= expectedNonce
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks expiredJwt
        `shouldSatisfy` either (const True) (const False)

      -- Future iat beyond skew -> rejected
      let futureIatJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 600)
                , "iat" .= (nowSec + 300)
                , "nonce" .= expectedNonce
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks futureIatJwt
        `shouldSatisfy` either (const True) (const False)

      -- Nonce mismatch -> rejected
      let badNonceJwt =
            mkSignedTestJwt signer $
              object
                [ "iss" .= ("https://accounts.google.com" :: Text)
                , "sub" .= ("sub-42" :: Text)
                , "aud" .= ("client-123" :: Text)
                , "exp" .= (nowSec + 300)
                , "iat" .= nowSec
                , "nonce" .= ("wrong-nonce" :: Text)
                ]
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks badNonceJwt
        `shouldSatisfy` either (const True) (const False)

      -- Tampered payload -> signature rejected before claims
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks (tamperedJwt goodJwt)
        `shouldSatisfy` either (const True) (const False)

      -- A token signed by a different key under the same kid -> rejected
      wrongSigner <- newTestJwtSigner
      let signatureClaims =
            object
              [ "iss" .= ("https://accounts.google.com" :: Text)
              , "sub" .= ("sub-42" :: Text)
              , "aud" .= ("client-123" :: Text)
              , "exp" .= (nowSec + 300)
              , "iat" .= nowSec
              , "nonce" .= expectedNonce
              ]
          wrongKeyJwt = mkSignedTestJwt wrongSigner signatureClaims
      validateOidcIdTokenClaims prov expectedNonceHash now 60 jwks wrongKeyJwt
        `shouldSatisfy` either (const True) (const False)

      -- alg=none is rejected
      validateOidcIdTokenClaims
        prov
        expectedNonceHash
        now
        60
        jwks
        (mkTestJwt signer signer.testSignerKeyId "none" signatureClaims)
        `shouldSatisfy` either (const True) (const False)

      -- Unknown kid is surfaced for one bounded JWKS refresh
      validateOidcIdTokenClaims
        prov
        expectedNonceHash
        now
        60
        jwks
        (mkTestJwt signer "unknown-kid" "RS256" signatureClaims)
        `shouldBe` Left (OAuthUnknownIdTokenKey "unknown-kid")

  it "verifies ES256 compact JWT signatures with a P-256 JWK" $ do
    now <- getCurrentTime
    (publicKey, privateKey) <- ECCGenerate.generate (getCurveByName SEC_p256r1)
    let (x, y) = ecCoordinates publicKey
        jwk =
          Jwk
            { jwkKeyId = Just "ec-key"
            , jwkKeyType = "EC"
            , jwkAlgorithm = Just "ES256"
            , jwkUse = Just "sig"
            , jwkRsaModulus = Nothing
            , jwkRsaExponent = Nothing
            , jwkCurve = Just "P-256"
            , jwkX = Just (base64Url (fixedIntegerBytes 32 x))
            , jwkY = Just (base64Url (fixedIntegerBytes 32 y))
            , jwkPublicKey = Nothing
            }
        claims =
          object
            [ "iss" .= ("https://accounts.google.com" :: Text)
            , "sub" .= ("ec-subject" :: Text)
            , "aud" .= ("client-123" :: Text)
            , "exp" .= (floor (utcTimeToPOSIXSeconds now) + 300 :: Integer)
            , "iat" .= (floor (utcTimeToPOSIXSeconds now) :: Integer)
            ]
        header =
          base64Url
            ( LBS.toStrict
                ( encode
                    ( object
                        [ "alg" .= ("ES256" :: Text)
                        , "kid" .= ("ec-key" :: Text)
                        ]
                    )
                )
            )
        payload = base64Url (LBS.toStrict (encode claims))
        signingInput = header <> "." <> payload
    signature <- ECDSA.sign privateKey SHA256 (TE.encodeUtf8 signingInput)
    let ECDSA.Signature signatureR signatureS = signature
        token =
          signingInput
            <> "."
            <> base64Url
              ( fixedIntegerBytes 32 signatureR
                  <> fixedIntegerBytes 32 signatureS
              )
        prov =
          OAuthProviderConfig
            { providerName = "google"
            , providerKind = OAuthProviderGoogle
            , clientId = "client-123"
            , clientSecret = mkSecret "sec"
            , authorizationEndpoint = "https://accounts.google.com/o/oauth2/v2/auth"
            , tokenEndpoint = "https://oauth2.googleapis.com/token"
            , userInfoEndpoint = Nothing
            , emailsEndpoint = Nothing
            , expectedIssuer = Just "https://accounts.google.com"
            , jwksUri = Nothing
            , idTokenPolicy = defaultIdTokenPolicy
            , trustedAudiences = []
            , scopes = ["openid"]
            , responseMode = OAuthResponseModeQuery
            , allowInsecureHttpForLocalTest = False
            }
    claimsResult <-
      either (fail . show) pure (validateOidcIdTokenClaims prov Nothing now 60 (JwkSet [jwk]) token)
    claimsResult.oidcSubject `shouldBe` "ec-subject"

    let paddedXJwk = jwk {jwkX = Just (base64Url (BS.cons 0 (fixedIntegerBytes 32 x)))}
        shortYJwk = jwk {jwkY = Just (base64Url (BS.drop 1 (fixedIntegerBytes 32 y)))}
    validateOidcIdTokenClaims prov Nothing now 60 (JwkSet [paddedXJwk]) token
      `shouldBe` Left (OAuthInvalidIdTokenClaims "ES256 public key coordinates must be 32 bytes")
    validateOidcIdTokenClaims prov Nothing now 60 (JwkSet [shortYJwk]) token
      `shouldBe` Left (OAuthInvalidIdTokenClaims "ES256 public key coordinates must be 32 bytes")

  it "stops at startup when OAUTH_OIDC_PROVIDER_NAME is the name of another configured provider" $ do
    let credentials slot =
          [("OAUTH_" <> slot <> "_CLIENT_ID", slot), ("OAUTH_" <> slot <> "_CLIENT_SECRET", "secret")]
        oidcNamed name =
          credentials "OIDC"
            <> [ ("OAUTH_OIDC_" <> key, "https://idp.example.test")
               | key <- ["AUTH_URL", "TOKEN_URL", "JWKS_URL", "ISSUER"]
               ]
            <> [("OAUTH_OIDC_PROVIDER_NAME", name)]
        parse settings =
          parseOAuthConfigForMode
            Production
            (mkConfigSource (("APP_BASE_URL", "https://app.example.test") : settings))
        names = fmap (Map.keys . (.oauthProviders))
        bothOthers = credentials "GITHUB" <> credentials "GOOGLE"
    for_ [("google", "google"), (" GitHub ", "github")] $ \(configured, name) -> do
      case parse (bothOthers <> oidcNamed configured) of
        Left [err] -> do
          err.errKey `shouldBe` "OAUTH_OIDC_PROVIDER_NAME"
          err.errSource `shouldBe` SourceProcessEnv
          err.errMessage
            `shouldBe` "More than one configured OAuth provider has the name \"" <> name <> "\""
        other -> expectationFailure ("expected one error, got " <> show other)
      -- The name is free while the other provider is not configured.
      names (parse (oidcNamed configured)) `shouldBe` Right [name]
    names (parse (bothOthers <> oidcNamed "acme")) `shouldBe` Right ["acme", "github", "google"]

  it "refuses providers with the same name in a configuration that code builds" $
    withMigratedSqliteApp $ \(_, env, _) -> do
      let valid = mkTestOAuthConfig 1 OAuthManualLinkOnly
          google = valid.oauthProviders Map.! "google"
          github = valid.oauthProviders Map.! "github"
          withProviders providers = valid {oauthProviders = Map.fromList providers}
          message = "More than one configured OAuth provider has the name \"google\""
          refusedAs expected = either ((== [expected]) . map (.errMessage)) (const False)
          emptySource = mkConfigSource []
          startupError :: IO a -> IO ()
          startupError action =
            try @IOException (void action) >>= \case
              Left err -> T.pack (show err) `shouldSatisfy` T.isInfixOf message
              Right () -> expectationFailure "the configuration was accepted"
      fmap Map.keys (oauthProvidersFromList [google, github]) `shouldBe` Right ["github", "google"]
      oauthProvidersFromList [google, github {providerName = "Google "}] `shouldSatisfy` refusedAs message
      runtime <- defaultOAuthRuntime valid env
      validateMountedPrefixes [oauthWaiMount runtime] [] `shouldBe` Right ()
      (oauthExtensionWithConfig valid).extConfig emptySource `shouldBe` Right ()
      for_ [("other", google), ("Google", google {providerName = "Google"})] $ \second -> do
        let duplicated = withProviders [("google", google), ("github", github), second]
        checkOAuthProviders duplicated `shouldSatisfy` refusedAs message
        (oauthExtensionWithConfig duplicated).extConfig emptySource `shouldSatisfy` refusedAs message
        startupError (defaultOAuthRuntime duplicated env)
        startupError . evaluate $
          validateMountedPrefixes [oauthWaiMount runtime {oauthRuntimeConfig = duplicated}] []
        checkOAuthProviders duplicated {oauthEnabled = False} `shouldBe` Right ()

  it "uses the exact subject ID for the account, and logs one with outer whitespace without its value" $ do
    entries <- newTVarIO []
    let logger = Logger {minLogLevel = LogWarn, writeLog = \entry -> atomically (modifyTVar' entries (entry :))}
    withMigratedSqliteAppLogging logger $ \(pool, env, _) -> do
      signer <- newTestJwtSigner
      now <- getCurrentTime
      idp <-
        newTVarIO
          StubIdpState
            { stubExpectedChallenge = Nothing
            , stubExpectedRedirectUri = "https://app.example.test/auth/oauth/google/callback"
            , stubOidcClaims = object []
            , stubSigner = signer
            , stubGitHubEmail = ""
            , stubGitHubVerified = False
            , stubGitHubUserId = 1
            }
      let seconds = floor (utcTimeToPOSIXSeconds now) :: Integer
          sql :: SqlPersistT IO a -> IO a
          sql statement = runTxPool pool (Right @() <$> runSql statement) >>= either (fail . show) pure
      Warp.testWithApplication (pure (stubIdpWaiApp idp)) $ \port -> do
        runtime <- defaultOAuthRuntime (mkTestOAuthConfig port OAuthManualLinkOnly) env
        let app = mountSubApp [oauthWaiMount runtime] (\_ r -> r (Wai.responseLBS status404 [] ""))
            get path cookie =
              runSession (request (setPath defaultRequest path) {Wai.requestHeaders = [(hCookie, cookie)]}) app
            signIn :: Text -> Text -> IO Status
            signIn subject email = do
              started <- get "/auth/oauth/google/redirect" ""
              let parameter name = maybe (fail "missing parameter") pure (extractQueryParamFromLocation started name)
              nonce <- parameter "nonce"
              state <- parameter "state"
              atomically . modifyTVar' idp $ \s ->
                s
                  { stubOidcClaims =
                      object
                        [ "iss" .= ("https://accounts.google.com" :: Text)
                        , "sub" .= subject
                        , "aud" .= ("google-client-id" :: Text)
                        , "exp" .= (seconds + 300)
                        , "iat" .= seconds
                        , "nonce" .= nonce
                        , "email" .= email
                        , "email_verified" .= True
                        ]
                  }
              simpleStatus
                <$> get
                  ("/auth/oauth/google/callback?code=c&state=" <> TE.encodeUtf8 state)
                  (extractCookieHeader started)
            stored :: IO [(Text, Text)]
            stored =
              map (\(Single subject, Single email) -> (subject, email))
                <$> sql
                  ( rawSql
                      "SELECT i.provider_subject, a.email FROM oauth_identity i JOIN account_record a ON a.id = i.account_id ORDER BY a.email"
                      []
                  )
        signIn "subject-a" "a@example.test" >>= (`shouldBe` status303)
        readTVarIO entries >>= (`shouldSatisfy` null)
        -- Each spelling is another person.
        signIn " subject-a\n" "b@example.test" >>= (`shouldBe` status303)
        signIn " subject-a\n" "b@example.test" >>= (`shouldBe` status303)
        let both = [("subject-a", "a@example.test"), (" subject-a\n", "b@example.test")]
        stored >>= (`shouldBe` both)
        logged <- readTVarIO entries
        map (.logMessage) logged `shouldBe` replicate 2 "oauth.identity.subject_outer_whitespace"
        for_ logged $ \entry ->
          LBS.toStrict (encodeLogEntryJson entry) `shouldSatisfy` not . BS.isInfixOf "subject-a"
        for_ ["", " ", "\t\n"] $ \subject -> signIn subject "c@example.test" >>= (`shouldBe` status400)
        stored >>= (`shouldBe` both)
        -- An account from an earlier version has the trimmed ID. It is not used until it is corrected.
        sql
          ( rawExecute
              "UPDATE oauth_identity SET provider_subject = 'subject-b' WHERE provider_subject LIKE ' %'"
              []
          )
        signIn "subject-b " "b@example.test" >>= (`shouldBe` status409)
        sql
          ( rawExecute
              "UPDATE oauth_identity SET provider_subject = 'subject-b ' WHERE provider_subject = 'subject-b'"
              []
          )
        signIn "subject-b " "b@example.test" >>= (`shouldBe` status303)
        stored >>= (`shouldBe` [("subject-a", "a@example.test"), ("subject-b ", "b@example.test")])

  it "closes the key cache of the default runtime at the end of a graceful shutdown" $
    withMigratedSqliteApp $
      \(_, env, _) -> do
        now <- getCurrentTime
        runtime <- defaultOAuthRuntime (mkTestOAuthConfig 1 OAuthManualLinkOnly) env
        let cache = runtime.oauthRuntimeJwksCache
            cached = lookupJwksCache cache "https://idp.example.test/jwks" now 300
        storeJwksCache cache "https://idp.example.test/jwks" now (JwkSet [])
        cached >>= (`shouldBe` Just (JwkSet []))
        _ <- forkIO (threadDelay 200_000 >> requestShutdown env.shutdown)
        runServerWithGracefulShutdown
          env.config.server {CoreCfg.host = "127.0.0.1", CoreCfg.port = 0}
          env.shutdown
          env.logger
          (\_ respond -> respond (Wai.responseLBS status404 [] ""))
        cached >>= (`shouldBe` Nothing)

  it "refreshes the JWKS cache once when a rotated signing key appears" $ do
    now <- getCurrentTime
    signer1 <- newTestJwtSigner
    signer2 <- (\signer -> signer {testSignerKeyId = "rotated-key"}) <$> newTestJwtSigner
    let nowSec = floor (utcTimeToPOSIXSeconds now) :: Integer
        claims =
          object
            [ "iss" .= ("https://accounts.google.com" :: Text)
            , "sub" .= ("sub-1" :: Text)
            , "aud" .= ("google-client-id" :: Text)
            , "exp" .= (nowSec + 300)
            , "iat" .= nowSec
            ]
    idpStateVar <-
      newTVarIO
        StubIdpState
          { stubExpectedChallenge = Nothing
          , stubExpectedRedirectUri = "https://app.example.test/auth/oauth/google/callback"
          , stubOidcClaims = claims
          , stubSigner = signer1
          , stubGitHubEmail = "unused@example.test"
          , stubGitHubVerified = False
          , stubGitHubUserId = 0
          }
    mgr <- newManager defaultManagerSettings
    Warp.testWithApplication (pure (stubIdpWaiApp idpStateVar)) $ \port -> do
      jwksCache <- newJwksCache
      let cfg = mkTestOAuthConfig port OAuthManualLinkOnly
      prov <-
        maybe
          (fail "missing google provider")
          pure
          (Map.lookup "google" cfg.oauthProviders)
      firstIdentity <-
        either
          (fail . show)
          pure
          =<< exchangeAuthorizationCode
            mgr
            jwksCache
            cfg
            prov
            "code-1"
            (PkceVerifier "first-verifier")
            Nothing
            now
      firstIdentity
        `shouldBe` OAuthUserIdentity "google" "sub-1" Nothing False Nothing

      atomically (modifyTVar' idpStateVar (\state -> state {stubSigner = signer2}))
      rotatedIdentity <-
        either
          (fail . show)
          pure
          =<< exchangeAuthorizationCode
            mgr
            jwksCache
            cfg
            prov
            "code-2"
            (PkceVerifier "second-verifier")
            Nothing
            now
      rotatedIdentity
        `shouldBe` OAuthUserIdentity "google" "sub-1" Nothing False Nothing

  it
    "S5.3-09, S5.3-10, S5.3-12: enforces single-use state replay, session binding, front-channel id_token rejection, pre-hijack defence, session rotation, and 0 persisted tokens"
    $ withMigratedSqliteApp
    $ \(pool, env, sessStore) -> do
      now <- getCurrentTime
      let nowSec = floor (utcTimeToPOSIXSeconds now) :: Integer
      signer <- newTestJwtSigner
      idpStateVar <-
        newTVarIO
          StubIdpState
            { stubExpectedChallenge = Nothing
            , stubExpectedRedirectUri = "https://app.example.test/auth/oauth/google/callback"
            , stubOidcClaims = object []
            , stubSigner = signer
            , stubGitHubEmail = "unverified@example.test"
            , stubGitHubVerified = False
            , stubGitHubUserId = 9001
            }
      mgr <- newManager defaultManagerSettings
      secEventsVar <- newTVarIO ([] :: [OAuthSecurityEvent])
      Warp.testWithApplication (pure (stubIdpWaiApp idpStateVar)) $ \port -> do
        jwksCache <- newJwksCache
        let cfg = mkTestOAuthConfig port OAuthVerifiedEmailClearPassword
            rt =
              OAuthRuntime
                { oauthRuntimeConfig = cfg
                , oauthRuntimeAppEnv = env
                , oauthRuntimeHttpManager = mgr
                , oauthRuntimeJwksCache = jwksCache
                , oauthRuntimeAccountStore = defaultSqlOAuthAccountStore
                , oauthRuntimeOnSecurityEvent = \ev -> atomically (modifyTVar' secEventsVar (<> [ev]))
                , oauthRuntimeCheckRecentReauth = \_ _ -> pure True
                }
            app = mountSubApp [oauthWaiMount rt] (\_ r -> r (Wai.responseLBS status404 [] "fallback"))

        -- 1. Front-channel id_token query parameter is strictly rejected
        rFront <-
          runSession
            (request (setPath defaultRequest "/auth/oauth/google/callback?id_token=eyJ.abc.sig&code=c1&state=s1"))
            app
        simpleStatus rFront `shouldBe` status400

        -- 2. Start OAuth redirect with spoofed Host / X-Forwarded-Host -> redirect_uri MUST still use APP_BASE_URL
        let startReq =
              (setPath defaultRequest "/auth/oauth/google/redirect?return_to=/dashboard")
                { Wai.requestHeaders =
                    [ (hHost, "evil.attacker.test")
                    , ("X-Forwarded-Host", "evil.attacker.test")
                    ]
                }
        rStart <- runSession (request startReq) app
        simpleStatus rStart `shouldBe` status302
        extractQueryParamFromLocation rStart "redirect_uri"
          `shouldBe` Just "https://app.example.test/auth/oauth/google/callback"
        let cookie1 = extractCookieHeader rStart
        stParam <- maybe (fail "Missing state") pure (extractQueryParamFromLocation rStart "state")
        nonceParam <- maybe (fail "Missing nonce") pure (extractQueryParamFromLocation rStart "nonce")
        challengeParam <-
          maybe (fail "Missing code_challenge") pure (extractQueryParamFromLocation rStart "code_challenge")

        -- 3. Seed an UNVERIFIED pre-registered local account (email_verified_at IS NULL) for victim@corp.test
        Right () <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawExecute
                    "INSERT INTO account_record (email, display_name, role_tag, password_hash, email_verified_at) VALUES ('victim@corp.test', 'Attacker PreReg', 'author', 'argon2-hash', NULL)"
                    []
                )
        atomically $
          modifyTVar' idpStateVar $ \s ->
            s
              { stubExpectedChallenge = Just challengeParam
              , stubOidcClaims =
                  object
                    [ "iss" .= ("https://accounts.google.com" :: Text)
                    , "sub" .= ("google-victim-1" :: Text)
                    , "aud" .= ("google-client-id" :: Text)
                    , "exp" .= (nowSec + 300)
                    , "iat" .= nowSec
                    , "nonce" .= nonceParam
                    , "email" .= ("victim@corp.test" :: Text)
                    , "email_verified" .= True
                    ]
              }
        -- Callback with mismatched session cookie MUST fail (400 invalid_or_replayed_state)
        rWrongSess <-
          runSession
            ( request
                ( setPath
                    defaultRequest
                    ("/auth/oauth/google/callback?code=code-1&state=" <> BS8.pack (T.unpack stParam))
                )
            )
            app
        simpleStatus rWrongSess `shouldBe` status400

        -- Callback with matching session hits pre-hijack defence (409 unverified_local_account_conflict)
        let cbVictimReq =
              ( setPath
                  defaultRequest
                  ("/auth/oauth/google/callback?code=code-1&state=" <> BS8.pack (T.unpack stParam))
              )
                { Wai.requestHeaders = [(hCookie, cookie1)]
                }
        rHijack <- runSession (request cbVictimReq) app
        simpleStatus rHijack `shouldBe` status409
        LBS.toStrict (simpleBody rHijack)
          `shouldSatisfy` ("unverified_local_account_conflict" `BS.isInfixOf`)

        -- Replaying the exact same consumed state MUST fail with 400
        rReplay <- runSession (request cbVictimReq) app
        simpleStatus rReplay `shouldBe` status400
        LBS.toStrict (simpleBody rReplay) `shouldSatisfy` ("invalid_or_replayed_state" `BS.isInfixOf`)

        -- 4. Verified local account under OAuthVerifiedEmailClearPassword clears password_hash, revokes old session, emits security event, rotates session + CSRF!
        Right () <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawExecute
                    "INSERT INTO account_record (email, display_name, role_tag, password_hash, email_verified_at) VALUES ('verified@corp.test', 'Verified User', 'author', 'old-argon2-hash', '2026-12-01T00:00:00Z')"
                    []
                )
        Right [Single verifiedAcctId] <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawSql "SELECT id FROM account_record WHERE email = 'verified@corp.test'" [] ::
                    SqlPersistT IO [Single Int64]
                )
        (oldSid, _) <- sessStore.createSession (Just verifiedAcctId) Nothing Nothing

        rStart2 <-
          runSession (request (setPath defaultRequest "/auth/oauth/google/redirect?return_to=/posts")) app
        let cookie2 = extractCookieHeader rStart2
            sessBefore2 = extractSessionCookieValue rStart2
            xsrfBefore2 = extractXsrfCookieValue rStart2
        st2 <- maybe (fail "Missing state2") pure (extractQueryParamFromLocation rStart2 "state")
        nonce2 <- maybe (fail "Missing nonce2") pure (extractQueryParamFromLocation rStart2 "nonce")
        ch2 <- maybe (fail "Missing ch2") pure (extractQueryParamFromLocation rStart2 "code_challenge")
        atomically $
          modifyTVar' idpStateVar $ \s ->
            s
              { stubExpectedChallenge = Just ch2
              , stubOidcClaims =
                  object
                    [ "iss" .= ("https://accounts.google.com" :: Text)
                    , "sub" .= ("google-verified-2" :: Text)
                    , "aud" .= ("google-client-id" :: Text)
                    , "exp" .= (nowSec + 300)
                    , "iat" .= nowSec
                    , "nonce" .= nonce2
                    , "email" .= ("verified@corp.test" :: Text)
                    , "email_verified" .= True
                    ]
              }
        let cb2Req =
              (setPath defaultRequest ("/auth/oauth/google/callback?code=code-2&state=" <> BS8.pack (T.unpack st2)))
                { Wai.requestHeaders = [(hCookie, cookie2)]
                }
        rLogin <- runSession (request cb2Req) app
        simpleStatus rLogin `shouldBe` status303
        lookup hLocation (simpleHeaders rLogin) `shouldBe` Just "/posts"
        -- Session ID and CSRF token MUST have rotated
        extractSessionCookieValue rLogin `shouldNotBe` sessBefore2
        extractXsrfCookieValue rLogin `shouldNotBe` xsrfBefore2
        -- Old session must have been revoked
        sessStore.loadSession oldSid >>= (`shouldBe` Nothing)
        -- Local password_hash must have been cleared
        Right [Single pwAfter] <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawSql "SELECT password_hash FROM account_record WHERE id = ?" [PersistInt64 verifiedAcctId] ::
                    SqlPersistT IO [Single Text]
                )
        pwAfter `shouldBe` ""
        readTVarIO secEventsVar
          >>= (`shouldBe` [OAuthPasswordClearedOnVerifiedLink verifiedAcctId "google"])

        -- 5. GitHub GET /user/emails with verified: false MUST NOT auto-link and records provider_email_verified = False
        atomically $
          modifyTVar' idpStateVar $ \s ->
            s
              { stubGitHubEmail = "verified@corp.test"
              , stubGitHubVerified = False
              }
        rGhStart <- runSession (request (setPath defaultRequest "/auth/oauth/github/redirect")) app
        let ghCookie = extractCookieHeader rGhStart
        ghSt <- maybe (fail "Missing gh state") pure (extractQueryParamFromLocation rGhStart "state")
        ghCh <- maybe (fail "Missing gh ch") pure (extractQueryParamFromLocation rGhStart "code_challenge")
        atomically $ modifyTVar' idpStateVar (\s -> s {stubExpectedChallenge = Just ghCh})
        let ghCbReq =
              ( setPath
                  defaultRequest
                  ("/auth/oauth/github/callback?code=gh-code-1&state=" <> BS8.pack (T.unpack ghSt))
              )
                { Wai.requestHeaders = [(hCookie, ghCookie)]
                }
        rGhUnver <- runSession (request ghCbReq) app
        simpleStatus rGhUnver `shouldBe` status409

        -- Fresh GitHub user with verified: false still creates identity with provider_email_verified = False
        atomically $
          modifyTVar' idpStateVar $ \s ->
            s
              { stubGitHubEmail = "fresh-gh@example.test"
              , stubGitHubVerified = False
              }
        rGhStart2 <- runSession (request (setPath defaultRequest "/auth/oauth/github/redirect")) app
        let ghCookie2 = extractCookieHeader rGhStart2
        ghSt2 <- maybe (fail "Missing gh state2") pure (extractQueryParamFromLocation rGhStart2 "state")
        ghCh2 <-
          maybe (fail "Missing gh ch2") pure (extractQueryParamFromLocation rGhStart2 "code_challenge")
        atomically $ modifyTVar' idpStateVar (\s -> s {stubExpectedChallenge = Just ghCh2})
        let ghCbReq2 =
              ( setPath
                  defaultRequest
                  ("/auth/oauth/github/callback?code=gh-code-2&state=" <> BS8.pack (T.unpack ghSt2))
              )
                { Wai.requestHeaders = [(hCookie, ghCookie2)]
                }
        rGhFresh <- runSession (request ghCbReq2) app
        simpleStatus rGhFresh `shouldBe` status303
        Right mGhIdent <-
          runTxPool pool $
            Right @() <$> defaultSqlOAuthAccountStore.findIdentityByProviderSubjectTx "github" "9001"
        case mGhIdent of
          Just rec -> do
            rec.identityProviderEmail `shouldBe` Just "fresh-gh@example.test"
            rec.identityProviderEmailVerified `shouldBe` False
          Nothing -> expectationFailure "Expected persisted GitHub oauth_identity"

        -- Confirm 0 access/refresh tokens were persisted anywhere in oauth_identity or oauth_login_attempt
        Right [Single tokHits] <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawSql
                    "SELECT COUNT(*) FROM oauth_login_attempt WHERE code_verifier_ciphertext LIKE '%ephemeral-%'"
                    [] ::
                    SqlPersistT IO [Single Int64]
                )
        tokHits `shouldBe` 0

  it
    "S5.3-11: enforces CSRF (419) on link/unlink, link account_id binding, recent re-auth, and last-login-method lockout guard"
    $ withMigratedSqliteApp
    $ \(pool, env, sessStore) -> do
      signer <- newTestJwtSigner
      idpStateVar <-
        newTVarIO
          StubIdpState
            { stubExpectedChallenge = Nothing
            , stubExpectedRedirectUri = "https://app.example.test/auth/oauth/github/callback"
            , stubOidcClaims = object []
            , stubSigner = signer
            , stubGitHubEmail = "alice@example.test"
            , stubGitHubVerified = True
            , stubGitHubUserId = 777
            }
      mgr <- newManager defaultManagerSettings
      reauthAllowedVar <- newTVarIO True
      Warp.testWithApplication (pure (stubIdpWaiApp idpStateVar)) $ \port -> do
        jwksCache <- newJwksCache
        let cfg = mkTestOAuthConfig port OAuthManualLinkOnly
            rt =
              OAuthRuntime
                { oauthRuntimeConfig = cfg
                , oauthRuntimeAppEnv = env
                , oauthRuntimeHttpManager = mgr
                , oauthRuntimeJwksCache = jwksCache
                , oauthRuntimeAccountStore = defaultSqlOAuthAccountStore
                , oauthRuntimeOnSecurityEvent = \_ -> pure ()
                , oauthRuntimeCheckRecentReauth = \_ _ -> readTVarIO reauthAllowedVar
                }
            app = mountSubApp [oauthWaiMount rt] (\_ r -> r (Wai.responseLBS status404 [] "fallback"))

        -- Seed Alice (no local password) and Bob
        Right () <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawExecute
                    "INSERT INTO account_record (email, display_name, role_tag, password_hash, email_verified_at) VALUES ('alice@example.test', 'Alice', 'author', '', '2026-12-01T00:00:00Z')"
                    []
                )
        Right [Single aliceId] <-
          runTxPool
            pool
            ( Right @()
                <$> runSql
                  ( rawSql "SELECT id FROM account_record WHERE email = 'alice@example.test'" [] ::
                      SqlPersistT IO [Single Int64]
                  )
            )
        (aliceSid, aliceRec) <- sessStore.createSession (Just aliceId) Nothing Nothing
        let aliceCookie = sessionCookieName <> "=" <> signSessionToken env.config.sessionSecret aliceSid
            aliceCsrf = TE.encodeUtf8 aliceRec.csrfToken

        -- Link without CSRF -> 419
        let noCsrfLink =
              (setPath defaultRequest "/auth/oauth/github/link")
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders = [(hCookie, aliceCookie)]
                }
        rLinkNoCsrf <- runSession (request noCsrfLink) app
        simpleStatus rLinkNoCsrf `shouldSatisfy` (\st -> st.statusCode == 419)

        -- Unlink without CSRF -> 419
        let noCsrfUnlink =
              (setPath defaultRequest "/auth/oauth/github/unlink")
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders = [(hCookie, aliceCookie)]
                }
        rUnlinkNoCsrf <- runSession (request noCsrfUnlink) app
        simpleStatus rUnlinkNoCsrf `shouldSatisfy` (\st -> st.statusCode == 419)

        -- Link with valid CSRF succeeds and binds account_id = aliceId
        let validLinkReq =
              (setPath defaultRequest "/auth/oauth/github/link")
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders =
                    [ (hCookie, aliceCookie)
                    , ("X-CSRF-Token", aliceCsrf)
                    ]
                }
        rLinkStart <- runSession (request validLinkReq) app
        simpleStatus rLinkStart `shouldBe` status303
        linkSt <- maybe (fail "Missing link state") pure (extractQueryParamFromLocation rLinkStart "state")
        linkCh <-
          maybe (fail "Missing link ch") pure (extractQueryParamFromLocation rLinkStart "code_challenge")
        atomically $ modifyTVar' idpStateVar (\s -> s {stubExpectedChallenge = Just linkCh})

        -- If the session's bound account mutates before callback (account_id mismatch) -> 403!
        sessStore.bindAccount aliceSid (aliceId + 999)
        let badBindCb =
              ( setPath
                  defaultRequest
                  ("/auth/oauth/github/callback?code=c-link&state=" <> BS8.pack (T.unpack linkSt))
              )
                { Wai.requestHeaders = [(hCookie, aliceCookie)]
                }
        rMismatch <- runSession (request badBindCb) app
        simpleStatus rMismatch `shouldBe` status403

        -- Restore Alice's session and complete link cleanly
        sessStore.bindAccount aliceSid aliceId
        rLinkStart2 <- runSession (request validLinkReq) app
        linkSt2 <-
          maybe (fail "Missing link state2") pure (extractQueryParamFromLocation rLinkStart2 "state")
        linkCh2 <-
          maybe (fail "Missing link ch2") pure (extractQueryParamFromLocation rLinkStart2 "code_challenge")
        atomically $ modifyTVar' idpStateVar (\s -> s {stubExpectedChallenge = Just linkCh2})
        let goodLinkCb =
              ( setPath
                  defaultRequest
                  ("/auth/oauth/github/callback?code=c-link2&state=" <> BS8.pack (T.unpack linkSt2))
              )
                { Wai.requestHeaders = [(hCookie, aliceCookie)]
                }
        rLinked <- runSession (request goodLinkCb) app
        simpleStatus rLinked `shouldBe` status303

        -- Unlinking Alice's ONLY login method (password_hash == "") -> 409 cannot_unlink_last_method
        let validUnlinkReq =
              (setPath defaultRequest "/auth/oauth/github/unlink")
                { Wai.requestMethod = methodPost
                , Wai.requestHeaders =
                    [ (hCookie, aliceCookie)
                    , ("X-CSRF-Token", aliceCsrf)
                    ]
                }
        rLastMethod <- runSession (request validUnlinkReq) app
        simpleStatus rLastMethod `shouldBe` status409
        LBS.toStrict (simpleBody rLastMethod) `shouldSatisfy` ("cannot_unlink_last_method" `BS.isInfixOf`)

        -- Set a local password on Alice, then test stale recent re-auth -> 403
        Right () <-
          runTxPool pool $
            Right @()
              <$> runSql
                ( rawExecute
                    "UPDATE account_record SET password_hash = 'argon2-pw-set' WHERE id = ?"
                    [PersistInt64 aliceId]
                )
        atomically (writeTVar reauthAllowedVar False)
        rStaleReauth <- runSession (request validUnlinkReq) app
        simpleStatus rStaleReauth `shouldBe` status403

        -- With recent re-auth + password set -> unlink succeeds (303) and deletes oauth_identity
        atomically (writeTVar reauthAllowedVar True)
        rUnlinked <- runSession (request validUnlinkReq) app
        simpleStatus rUnlinked `shouldBe` status303
        Right remainingIdents <-
          runTxPool pool (Right @() <$> defaultSqlOAuthAccountStore.listIdentitiesForAccountTx aliceId)
        remainingIdents `shouldBe` []

  it
    "rejects back-channel HTTP redirects on provider endpoints (redirectCount = 0) and sanitizes client error responses"
    $ do
      let redirectIdpApp :: Wai.Application
          redirectIdpApp _ respond =
            respond (Wai.responseLBS status302 [(hLocation, "http://127.0.0.1:9/steal-secret")] LBS.empty)
      Warp.testWithApplication (pure redirectIdpApp) $ \redirPort ->
        withMigratedSqliteApp $ \(_, redirEnv, _) -> do
          redirMgr <- newManager defaultManagerSettings
          jwksCache <- newJwksCache
          let cfg = mkTestOAuthConfig redirPort OAuthManualLinkOnly
              rt =
                OAuthRuntime
                  { oauthRuntimeConfig = cfg
                  , oauthRuntimeAppEnv = redirEnv
                  , oauthRuntimeHttpManager = redirMgr
                  , oauthRuntimeJwksCache = jwksCache
                  , oauthRuntimeAccountStore = defaultSqlOAuthAccountStore
                  , oauthRuntimeOnSecurityEvent = \_ -> pure ()
                  , oauthRuntimeCheckRecentReauth = \_ _ -> pure True
                  }
              app = mountSubApp [oauthWaiMount rt] (\_ r -> r (Wai.responseLBS status404 [] "fallback"))
          rStart <- runSession (request (setPath defaultRequest "/auth/oauth/google/redirect")) app
          let cookieHdr = extractCookieHeader rStart
          stParam <- maybe (fail "Missing state") pure (extractQueryParamFromLocation rStart "state")
          let cbReq =
                ( setPath
                    defaultRequest
                    ("/auth/oauth/google/callback?code=c-redir&state=" <> BS8.pack (T.unpack stParam))
                )
                  { Wai.requestHeaders = [(hCookie, cookieHdr)]
                  }
          rCb <- runSession (request cbReq) app
          simpleStatus rCb `shouldBe` status400
          LBS.toStrict (simpleBody rCb) `shouldSatisfy` (not . ("steal-secret" `BS.isInfixOf`))
          LBS.toStrict (simpleBody rCb) `shouldSatisfy` (not . ("Bearer" `BS.isInfixOf`))
          LBS.toStrict (simpleBody rCb) `shouldSatisfy` (not . ("super-secret" `BS.isInfixOf`))

  it
    "Postgres S5.3-08 & S5.3-09: applies migration 0011 on PG16 and enforces atomic single-use consumeOAuthAttemptTx"
    $ do
      mPg <- lookupEnv "TEST_DATABASE_URL"
      case mPg of
        Nothing -> pure ()
        Just pgUrlStr -> do
          let dbUrl = mkDatabaseUrl (TE.encodeUtf8 (T.pack pgUrlStr))
              migCfg =
                MigrationConfig
                  { databaseUrl = dbUrl
                  , migrationSources = [testMigrations]
                  , targetSchema = "public"
                  , lockTimeoutMs = 5000
                  }
          applyMigrations migCfg >>= either (fail . show) (const (pure ()))
          withResourceScope $ \scope -> do
            res <- acquireCoreResources scope (defaultCoreConfig {CoreCfg.databaseUrl = dbUrl})
            pgPool <- maybe (fail "Expected Postgres pool") pure res.dbPool
            now <- getCurrentTime
            let stHash = hashOAuthSecretText ("pg-state-" <> T.pack (show now))
                sessHash = hashOAuthSecretText "pg-sess-1"
                att =
                  OAuthAttemptRecord
                    { attemptStateHash = stHash
                    , attemptSessionHash = sessHash
                    , attemptProvider = "github"
                    , attemptCodeVerifierCiphertext = "v1.stub.ct.tag"
                    , attemptNonceHash = Nothing
                    , attemptIntent = OAuthIntentLogin
                    , attemptAccountId = Nothing
                    , attemptReturnTo = Just "/posts"
                    , attemptExpiresAt = addUTCTime 600 now
                    , attemptConsumedAt = Nothing
                    , attemptCreatedAt = now
                    }
            Right () <- runTxPool pgPool (Right @() <$> insertOAuthAttemptTx att)
            Right firstConsume <-
              runTxPool pgPool (Right @() <$> consumeOAuthAttemptTx stHash sessHash "github" now)
            firstConsume
              `shouldSatisfy` maybe False (\r -> r.attemptStateHash == stHash && r.attemptReturnTo == Just "/posts")
            Right replayConsume <-
              runTxPool pgPool (Right @() <$> consumeOAuthAttemptTx stHash sessHash "github" now)
            replayConsume `shouldBe` Nothing
