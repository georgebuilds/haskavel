module Feature.SecurityMiddlewareSpec (spec) where

import Application (buildWaiApplicationWithSharedProps, mkStarterWaiApp, starterAppMounts)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (get, insert)
import Database.Persist.Sql (fromSqlKey)
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Config (CoreConfig (..), RateLimitConfig (..), ServerConfig (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Inertia (hXInertia)
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..))
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  actingAsPrincipal,
  assertNoSecretInResponse,
  buildMultipartBody,
  encodeUrlEncodedPairs,
  mkIpv4SockAddr,
  mkTestAppEnv,
  readCapturedLogs,
  testAuthorPrincipal,
  withCsrfHeader,
  withForwardedHeaders,
  withInertiaHeaders,
  withIsolatedTestDb,
  withMultipartContentType,
  withRemoteHost,
 )
import Haskavel.Web.Security (SecretAuditConfig (..), defaultSecretAuditConfig)
import Http.Controllers.Posts (defaultStarterViewRuntime)
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Models.Publishing (PostRecord (..))
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hOrigin,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status303,
  status500,
  statusCode,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

sendReq :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendReq app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = body
          }
    )
    app

spec :: Spec
spec = do
  describe "Feature.SecurityMiddlewareSpec (S-04, S-05, S-06, S-07, R-03)" $ do
    it
      "S-04 & S-07: emits default security headers, authenticated Cache-Control, and trusted-proxy Secure cookies"
      $ do
        (baseEnv, _) <- mkTestAppEnv
        let proxyEnv =
              baseEnv
                { config =
                    baseEnv.config
                      { server =
                          baseEnv.config.server
                            { trustProxyHeaders = True
                            , trustedProxyCidrs = ["10.0.0.0/8"]
                            }
                      }
                }
        (authedEnv, authCookie, _) <- actingAsPrincipal testAuthorPrincipal proxyEnv
        app <- mkStarterWaiApp authedEnv

        -- Trusted proxy HTTPS request sets Secure cookie + security headers + auth Cache-Control
        let trustedReq =
              withRemoteHost
                (mkIpv4SockAddr (10, 1, 2, 3) 443)
                ( (setPath defaultRequest "/posts")
                    { Wai.requestMethod = methodGet
                    , Wai.requestHeaders =
                        withForwardedHeaders
                          (Just "198.51.100.7")
                          (Just "https")
                          [(hCookie, authCookie)]
                    }
                )
        rTrusted <-
          runSession
            (srequest SRequest {simpleRequest = trustedReq, simpleRequestBody = ""})
            app
        simpleStatus rTrusted `shouldBe` status200
        lookup "X-Content-Type-Options" (simpleHeaders rTrusted) `shouldBe` Just "nosniff"
        lookup "X-Frame-Options" (simpleHeaders rTrusted) `shouldBe` Just "DENY"
        lookup "Referrer-Policy" (simpleHeaders rTrusted)
          `shouldBe` Just "strict-origin-when-cross-origin"
        lookup "Cache-Control" (simpleHeaders rTrusted) `shouldBe` Just "no-store, private"
        let setCookies = [v | (k, v) <- simpleHeaders rTrusted, k == "Set-Cookie"]
        length setCookies `shouldBe` 2
        all (BS.isInfixOf "Secure") setCookies `shouldBe` True

        -- Untrusted peer spoofing X-Forwarded-Proto: https does NOT gain Secure cookie or spoofed HTTPS
        let untrustedReq =
              withRemoteHost
                (mkIpv4SockAddr (203, 0, 113, 99) 12345)
                ( (setPath defaultRequest "/posts")
                    { Wai.requestMethod = methodGet
                    , Wai.requestHeaders =
                        withForwardedHeaders
                          (Just "127.0.0.1")
                          (Just "https")
                          [(hCookie, authCookie)]
                    }
                )
        rUntrusted <-
          runSession
            (srequest SRequest {simpleRequest = untrustedReq, simpleRequestBody = ""})
            app
        simpleStatus rUntrusted `shouldBe` status200
        let untrustedCookies = [v | (k, v) <- simpleHeaders rUntrusted, k == "Set-Cookie"]
        all (not . BS.isInfixOf "Secure") untrustedCookies `shouldBe` True

        -- Authenticated JSON API response receives Cache-Control: no-store, private
        rApiMe <- sendReq app methodGet "/api/auth/me" [(hCookie, authCookie)] ""
        simpleStatus rApiMe `shouldBe` status200
        lookup "Cache-Control" (simpleHeaders rApiMe) `shouldBe` Just "no-store, private"

    it
      "S-05 & S-06: rejects forged CSRF and cross-site Origin/Sec-Fetch-Site with 419 across Inertia, HTML, and multipart"
      $ do
        (baseEnv, handles) <- mkTestAppEnv
        (authedEnv, authCookie, authCsrf) <- actingAsPrincipal testAuthorPrincipal baseEnv
        app <- mkStarterWaiApp authedEnv

        -- Cross-site Origin on Inertia PUT with valid token -> 419
        rEvilOrigin <-
          sendReq
            app
            methodPut
            "/posts/9007199254740993"
            ( withCsrfHeader
                (TE.encodeUtf8 authCsrf)
                [ (hCookie, authCookie)
                , (hOrigin, "https://evil.example")
                , (hXInertia, "true")
                , (hContentType, "application/json")
                ]
            )
            "{}"
        statusCode (simpleStatus rEvilOrigin) `shouldBe` 419

        -- Sec-Fetch-Site: cross-site on HTML POST -> 419
        rCrossSiteHtml <-
          sendReq
            app
            methodPost
            "/html/posts"
            [ (hCookie, authCookie)
            , ("Sec-Fetch-Site", "cross-site")
            , (hContentType, "application/x-www-form-urlencoded")
            ]
            (encodeUrlEncodedPairs [("_token", authCsrf), ("title", "Evil"), ("wordBudget", "500")])
        statusCode (simpleStatus rCrossSiteHtml) `shouldBe` 419

        -- Multipart upload with invalid _token -> 419
        let boundary = "----StarterBoundary123"
            badMp =
              buildMultipartBody
                boundary
                [("_token", Nothing, "forged"), ("file", Just "a.txt", "hello")]
        rBadMp <-
          sendReq
            app
            methodPost
            "/posts/9007199254740993/attachments"
            (withMultipartContentType boundary [(hCookie, authCookie)])
            badMp
        statusCode (simpleStatus rBadMp) `shouldBe` 419

        logs <- readCapturedLogs handles.capturingLogger
        any (\e -> e.logLevel == LogWarn && e.logMessage == "http.security.csrf_rejected") logs
          `shouldBe` True

        -- Valid same-origin URL-encoded HTML form submission passes and redirects 303
        rValidHtml <-
          sendReq
            app
            methodPost
            "/html/posts"
            [ (hCookie, authCookie)
            , (hOrigin, "http://127.0.0.1:3000")
            , (hContentType, "application/x-www-form-urlencoded")
            ]
            ( encodeUrlEncodedPairs
                [ ("_token", authCsrf)
                , ("title", "Same Origin Valid Post")
                , ("wordBudget", "800")
                , ("body", "Safe body")
                ]
            )
        simpleStatus rValidHtml `shouldBe` status303

    it
      "R-03: live Inertia HTML/JSON and API responses leak zero secrets and canary extraSharedProps triggers HTTP 500 in Test mode"
      $ do
        (baseEnv, handles) <- mkTestAppEnv
        (authedEnv, authCookie, _) <- actingAsPrincipal testAuthorPrincipal baseEnv
        cleanApp <- mkStarterWaiApp authedEnv
        let auditCfg = defaultSecretAuditConfig authedEnv.config

        rHtml <- sendReq cleanApp methodGet "/posts" [(hCookie, authCookie)] ""
        simpleStatus rHtml `shouldBe` status200
        assertNoSecretInResponse auditCfg rHtml

        rJson <-
          sendReq cleanApp methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, authCookie)]) ""
        simpleStatus rJson `shouldBe` status200
        assertNoSecretInResponse auditCfg rJson

        rApi <- sendReq cleanApp methodGet "/api/posts/9007199254740993" [(hCookie, authCookie)] ""
        simpleStatus rApi `shouldBe` status200
        assertNoSecretInResponse auditCfg rApi

        -- Injecting a canary secret into extraSharedProps triggers HTTP 500 in Test mode and logs only the JSON path
        let leakyAppExtra _ =
              pure
                ( KM.singleton
                    "debugDbUrl"
                    (String "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test")
                )
        leakyApp <-
          buildWaiApplicationWithSharedProps
            authedEnv
            defaultStarterViewRuntime
            leakyAppExtra
            []
            starterAppMounts
        rLeak <-
          sendReq leakyApp methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, authCookie)]) ""
        simpleStatus rLeak `shouldBe` status500
        logs <- readCapturedLogs handles.capturingLogger
        any (\e -> e.logLevel == LogError && e.logMessage == "http.security.secret_leak_blocked") logs
          `shouldBe` True
        -- Ensure the leaked secret value itself is NOT in the 500 response body
        assertNoSecretInResponse auditCfg rLeak

  describe "Feature.SecurityMiddlewareSpec Postgres (S-05, R-03)" $ do
    it
      "S-05 & R-03: rejects forged CSRF with zero PostgreSQL writes and leaks zero password hashes or session secrets"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        now <- tenv.appEnv.clock.nowUtc
        hashRes <- tenv.appEnv.passwordHasher.hashPassword "correct-horse-battery-staple"
        pwdHash <- either (fail . show) pure hashRes
        (acctKey, acctRec, postKey) <- runAppM tenv.appEnv . transaction_ $ do
          let rec =
                AccountRecord
                  { accountRecordEmail = "sec-pg@example.test"
                  , accountRecordDisplayName = "Security Author"
                  , accountRecordRoleTag = "author"
                  , accountRecordPasswordHash = pwdHash
                  , accountRecordEmailVerifiedAt = Just now
                  , accountRecordUpdatedAt = now
                  , accountRecordCreatedAt = now
                  }
          ak <- runSql (insert rec)
          pk <-
            runSql . insert $
              PostRecord
                { postRecordAuthorId = ak
                , postRecordSlug = "sec-pg-post"
                , postRecordTitle = "Unchanged PG Title"
                , postRecordSubtitle = Nothing
                , postRecordEditorId = Nothing
                , postRecordBody = "Body"
                , postRecordStatusTag = "Draft"
                , postRecordScheduledFor = Nothing
                , postRecordPublishedAt = Nothing
                , postRecordReviewerId = Nothing
                , postRecordEmbargoDate = Nothing
                , postRecordWordBudget = 1000
                , postRecordVersion = 1
                , postRecordUpdatedAt = now
                }
          pure (ak, rec, pk)
        (authedEnv, authCookie, authCsrf) <-
          actingAsPrincipal (accountRecordToPrincipal acctKey acctRec Nothing) tenv.appEnv
        app <- mkStarterWaiApp authedEnv
        let postPath = TE.encodeUtf8 ("/posts/" <> T.pack (show (fromSqlKey postKey)))

        -- Forged cross-site PUT with matching CSRF -> 419 and zero PG writes
        rForged <-
          sendReq
            app
            methodPut
            postPath
            ( withCsrfHeader
                (TE.encodeUtf8 authCsrf)
                [ (hCookie, authCookie)
                , (hOrigin, "https://attacker.example")
                , (hXInertia, "true")
                , (hContentType, "application/json")
                ]
            )
            ( encode $
                object
                  [ "slug" .= ("sec-pg-post" :: Text)
                  , "title" .= ("Forged PG Overwrite" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("1000" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        statusCode (simpleStatus rForged) `shouldBe` 419
        mAfter <- runAppM tenv.appEnv (transaction_ (runSql (get postKey)))
        fmap postRecordTitle mAfter `shouldBe` Just "Unchanged PG Title"

        -- Live Inertia response leaks zero secrets or Argon2id hashes
        rLive <- sendReq app methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, authCookie)]) ""
        simpleStatus rLive `shouldBe` status200
        let baseAudit = defaultSecretAuditConfig authedEnv.config
            auditWithHash =
              baseAudit {canarySecretValues = baseAudit.canarySecretValues <> ["$argon2id$v=19$"]}
        assertNoSecretInResponse auditWithHash rLive

        -- L-01: 429 rate-limited response carries core security headers
        let tightEnv =
              authedEnv
                { config =
                    authedEnv.config
                      { rateLimit = authedEnv.config.rateLimit {webMaxRequests = 1}
                      }
                }
        tightApp <- mkStarterWaiApp tightEnv
        _ <- sendReq tightApp methodGet "/posts" [(hCookie, authCookie)] ""
        r429 <- sendReq tightApp methodGet "/posts" [(hCookie, authCookie)] ""
        statusCode (simpleStatus r429) `shouldBe` 429
        lookup "X-Content-Type-Options" (simpleHeaders r429) `shouldBe` Just "nosniff"
        lookup "X-Frame-Options" (simpleHeaders r429) `shouldBe` Just "DENY"
        lookup "Referrer-Policy" (simpleHeaders r429) `shouldBe` Just "strict-origin-when-cross-origin"
