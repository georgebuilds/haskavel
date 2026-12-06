{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}

module Feature.DriverWiringSpec (spec) where

import Application (
  acquireStarterWorkerAppEnvWithSource,
  starterExtensions,
  starterRegistry,
  withOAuthDriverEnabled,
  withRedisDriverEnabled,
  withS3DriverEnabled,
  withSmtpDriverEnabled,
 )
import Config (
  StarterConfig (..),
  StorageConfig (..),
  StorageDriverMode (..),
  decodeStarterConfig,
 )
import Data.List (isInfixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
 )
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Extension (Extension (..), registryExtensions)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

#if defined(WITH_S3_DRIVER) || defined(WITH_SMTP_DRIVER) || defined(WITH_REDIS_DRIVER)
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (transaction)
import Haskavel.Test (TestDbEnv (..), defaultSqliteTestConfig, withSqliteTestDb)
import System.Environment (lookupEnv)
import Test.Hspec (runIO)
#endif

#if defined(WITH_S3_DRIVER) || defined(WITH_SMTP_DRIVER)
import Haskavel.Config.Secret (mkSecret)
import Network.HTTP.Types (status200)
#endif

#if defined(WITH_S3_DRIVER) || defined(WITH_REDIS_DRIVER)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist (insert)
import Database.Persist.Sql (fromSqlKey)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Data (runSql)
import Models.Accounts (AccountRecord (..))
#endif

#ifdef WITH_REDIS_DRIVER
import Application (deleteAccountAndRevokeSessions)
import Haskavel.Config (AppEnvMode (Test))
import Haskavel.Driver.Redis (
  RedisConfig (..),
  acquireRedisConn,
  parseRedisConfigForMode,
  redisSessionStore,
 )
import Haskavel.Web.Session (SessionStore (..), defaultSessionConfig)
import Test.Hspec (shouldReturn)
#endif

#ifdef WITH_S3_DRIVER
import Application (mkStarterWaiApp)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text.Encoding qualified as TE
import Database.Persist (Entity (..))
import Domain.Posts (PostId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Core.App qualified as CoreApp
import Haskavel.Driver.S3 (
  S3Config (..),
  buildConnectInfo,
  newS3Storage,
  normalizeEndpointForSsl,
 )
import Haskavel.Inertia (hXInertia)
import Haskavel.Services (Storage (..), mkObjectKey)
import Haskavel.Test (actingAsPrincipal, withCsrfHeader)
import Http.Requests.Attachment (AttachmentId (..))
import Models.Accounts (accountRecordToPrincipal)
import Models.Attachments (PostAttachmentRecord (..), listAttachmentsForPost)
import Models.Publishing (PostRecord (..))
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodDelete,
  methodGet,
  methodPost,
  status303,
  status404,
 )
import Network.Minio (bucketExists, makeBucket, mkMinioConn, runMinioWith)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)
#endif

#ifdef WITH_SMTP_DRIVER
import Application (starterJobRegistry)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.Foldable (toList)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Driver.Smtp (SmtpConfig (..), SmtpTlsMode (..), newSmtpMailer)
import Haskavel.Jobs (
  JobEnvelope (..),
  JobStatus (..),
  WorkerOptions (..),
  WorkerRunSummary (..),
  defaultBackoffPolicy,
  mkWorkerId,
  runWorkerOnce,
 )
import Haskavel.Mail (
  enqueueMailableTx,
  mkMailAddress,
  mkMailRenderContext,
  relayQueuedMailOnce,
 )
import Haskavel.Test (fetchJobEnvelope, withIsolatedTestDb)
import Mail.Welcome (WelcomeMail (..))
import Network.HTTP.Client (
  defaultManagerSettings,
  httpLbs,
  newManager,
  parseRequest,
  responseBody,
  responseStatus,
 )
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (AI_PASSIVE),
  SocketOption (ReuseAddr),
  SocketType (Stream),
  bind,
  close,
  defaultHints,
  getAddrInfo,
  openSocket,
  setSocketOption,
  socketPort,
 )
import Text.Read (readMaybe)
#endif

baseTestEnv :: [(Text, Text)]
baseTestEnv =
  [ ("APP_ENV", "test")
  , ("DATABASE_URL", "sqlite::memory:")
  , ("SESSION_SECRET", "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
  ]

#if defined(WITH_S3_DRIVER) || defined(WITH_REDIS_DRIVER)
sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 7200)
#endif

#ifdef WITH_S3_DRIVER
validPng :: ByteString
validPng =
  BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00, 0x00, 0x00, 0x0D]
    <> "haskavel-s3-live-attachment-payload"

buildMpBody ::
  ByteString -> [(ByteString, Maybe (ByteString, ByteString), ByteString)] -> LazyByteString
buildMpBody boundary parts =
  LBS.fromStrict $
    BS.concat (map renderPart parts) <> "--" <> boundary <> "--\r\n"
  where
    renderPart (name, mFile, content) =
      "--"
        <> boundary
        <> "\r\n"
        <> case mFile of
          Nothing ->
            "Content-Disposition: form-data; name=\"" <> name <> "\"\r\n\r\n" <> content <> "\r\n"
          Just (fname, mime) ->
            "Content-Disposition: form-data; name=\""
              <> name
              <> "\"; filename=\""
              <> fname
              <> "\"\r\nContent-Type: "
              <> mime
              <> "\r\n\r\n"
              <> content
              <> "\r\n"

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

seedAuthorAndPost :: AppEnv -> IO (Principal, PostId)
seedAuthorAndPost env = do
  res <- runAppM env . transaction $ do
    let acct =
          AccountRecord
            { accountRecordEmail = "driver-author@example.test"
            , accountRecordDisplayName = "Driver Author"
            , accountRecordRoleTag = "author"
            , accountRecordPasswordHash = emptyPasswordHash
            , accountRecordEmailVerifiedAt = Just sampleTime
            , accountRecordCreatedAt = sampleTime
            , accountRecordUpdatedAt = sampleTime
            }
    acctKey <- runSql (insert acct)
    postKey <-
      runSql $
        insert
          PostRecord
            { postRecordAuthorId = acctKey
            , postRecordSlug = "driver-s3-live-post"
            , postRecordTitle = "Driver S3 Live Post"
            , postRecordSubtitle = Just "S3 streaming check"
            , postRecordEditorId = Nothing
            , postRecordBody = "Body copy for live S3 attachment verification."
            , postRecordStatusTag = "Draft"
            , postRecordScheduledFor = Nothing
            , postRecordPublishedAt = Nothing
            , postRecordReviewerId = Nothing
            , postRecordEmbargoDate = Nothing
            , postRecordWordBudget = 1000
            , postRecordVersion = 1
            , postRecordUpdatedAt = sampleTime
            }
    pure (Right @Text (accountRecordToPrincipal acctKey acct Nothing, PostId (fromSqlKey postKey)))
  either (fail . T.unpack) pure res
#endif

#ifdef WITH_SMTP_DRIVER
findClosedLocalPort :: IO Int
findClosedLocalPort = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (addrAddress addr)
        fromIntegral <$> socketPort sock
#endif

spec :: Spec
spec = do
  describe "Feature.DriverWiringSpec (DRV-U03..DRV-U05)" $ do
    it "DRV-U05: rejects invalid STORAGE_DRIVER value with InvalidEnvValue" $ do
      let src = configSourceFromList (baseTestEnv <> [("STORAGE_DRIVER", "gcs")])
      case decodeStarterConfig starterExtensions src of
        Right cfg -> expectationFailure ("Expected InvalidEnvValue, got: " <> show cfg.storage)
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("STORAGE_DRIVER", InvalidEnvValue) `elem`)

    it
      "DRV-U03 / DRV-U04: enforces fail-fast guard on default build and clean local/capture boot on drivers build"
      $ do
        if not withS3DriverEnabled
          && not withSmtpDriverEnabled
          && not withRedisDriverEnabled
          && not withOAuthDriverEnabled
          then do
            let srcAll =
                  configSourceFromList
                    ( baseTestEnv
                        <> [ ("STORAGE_DRIVER", "s3")
                           , ("MAIL_DRIVER", "smtp")
                           , ("CACHE_DRIVER", "redis")
                           , ("SESSION_DRIVER", "redis")
                           , ("RATE_LIMIT_DRIVER", "redis")
                           , ("OAUTH_ENABLED", "true")
                           ]
                    )
            case decodeStarterConfig starterExtensions srcAll of
              Right _ -> expectationFailure "Expected ExtensionConfigError on default build"
              Left errs -> do
                let pairs = [(e.errKey, e.errKind) | e <- errs]
                pairs `shouldSatisfy` (("STORAGE_DRIVER", ExtensionConfigError) `elem`)
                pairs `shouldSatisfy` (("MAIL_DRIVER", ExtensionConfigError) `elem`)
                pairs `shouldSatisfy` (("CACHE_DRIVER", ExtensionConfigError) `elem`)
                pairs `shouldSatisfy` (("SESSION_DRIVER", ExtensionConfigError) `elem`)
                pairs `shouldSatisfy` (("RATE_LIMIT_DRIVER", ExtensionConfigError) `elem`)
                pairs `shouldSatisfy` (("OAUTH_ENABLED", ExtensionConfigError) `elem`)
                all (\e -> "cabal.project.drivers" `T.isInfixOf` e.errMessage) errs `shouldBe` True

            mExe <- findExecutable "application"
            case mExe of
              Nothing -> expectationFailure "Unable to locate 'application' executable"
              Just exe -> do
                let cp =
                      (proc exe [])
                        { env =
                            Just
                              [ ("APP_ENV", "development")
                              , ("STORAGE_DRIVER", "s3")
                              , ("MAIL_DRIVER", "smtp")
                              , ("CACHE_DRIVER", "redis")
                              , ("SESSION_DRIVER", "redis")
                              , ("RATE_LIMIT_DRIVER", "redis")
                              , ("OAUTH_ENABLED", "true")
                              ]
                        }
                (rc, _out, errOut) <- readCreateProcessWithExitCode cp ""
                rc `shouldBe` ExitFailure 2
                errOut `shouldSatisfy` ("ExtensionConfigError" `isInfixOf`)
                errOut `shouldSatisfy` ("cabal.project.drivers" `isInfixOf`)
                errOut `shouldSatisfy` ("+with-redis" `isInfixOf`)
                errOut `shouldSatisfy` ("+with-oauth" `isInfixOf`)
          else do
            case starterRegistry of
              Left errs -> expectationFailure (show errs)
              Right reg ->
                map (.extName) (registryExtensions reg)
                  `shouldBe` ["driver-s3", "driver-smtp", "driver-redis", "oauth"]

            let localCaptureSrc =
                  configSourceFromList
                    (baseTestEnv <> [("STORAGE_DRIVER", "local"), ("MAIL_DRIVER", "capture")])
            case decodeStarterConfig starterExtensions localCaptureSrc of
              Left errs ->
                expectationFailure
                  ("Expected drivers build to boot on local/capture without S3_*/SMTP_* vars, got: " <> show errs)
              Right cfg -> do
                cfg.storage.storageDriver `shouldBe` StorageDriverLocal
                withResourceScope $ \scope -> do
                  _env <- acquireStarterWorkerAppEnvWithSource scope localCaptureSrc cfg
                  pure ()

            let localLogSrc =
                  configSourceFromList
                    (baseTestEnv <> [("STORAGE_DRIVER", "local"), ("MAIL_DRIVER", "log")])
            case decodeStarterConfig starterExtensions localLogSrc of
              Left errs ->
                expectationFailure
                  ("Expected drivers build to boot on local/log without S3_*/SMTP_* vars, got: " <> show errs)
              Right cfg ->
                cfg.storage.storageDriver `shouldBe` StorageDriverLocal

#ifdef WITH_S3_DRIVER
  mS3Endpoint <- runIO (lookupEnv "S3_TEST_ENDPOINT")
  case mS3Endpoint of
    Nothing -> pure ()
    Just endpoint -> describe "Feature.DriverWiringSpec live MinIO attachment flow (S3-I05)" $ do
      it "S3-I05: uploads, streams authorized download, and deletes starter attachment via newS3Storage with S3_KEY_PREFIX" $ do
        region <- maybe "us-east-1" T.pack <$> lookupEnv "S3_TEST_REGION"
        bucket <- maybe "haskavel-test" T.pack <$> lookupEnv "S3_TEST_BUCKET"
        accessKey <- maybe "minioadmin" T.pack <$> lookupEnv "S3_TEST_ACCESS_KEY"
        secretKey <- maybe "minioadmin" T.pack <$> lookupEnv "S3_TEST_SECRET_KEY"
        let epTxt = T.pack endpoint
            useSsl = "https://" `T.isPrefixOf` T.toLower epTxt
            s3Cfg =
              S3Config
                { s3Endpoint = normalizeEndpointForSsl useSsl epTxt
                , s3Region = region
                , s3Bucket = bucket
                , s3AccessKey = mkSecret accessKey
                , s3SecretKey = mkSecret secretKey
                , s3UseSsl = useSsl
                , s3PathStyle = True
                , s3KeyPrefix = Just "starter-s3-i05"
                }
        mgr <- newTlsManager
        conn <- mkMinioConn (buildConnectInfo s3Cfg) mgr
        existsRes <- runMinioWith conn (bucketExists s3Cfg.s3Bucket)
        case existsRes of
          Left err -> fail ("MinIO bucketExists failed: " <> show err)
          Right True -> pure ()
          Right False -> do
            mkRes <- runMinioWith conn (makeBucket s3Cfg.s3Bucket (Just s3Cfg.s3Region))
            either (fail . show) pure mkRes

        sqliteCfg <- defaultSqliteTestConfig
        withSqliteTestDb sqliteCfg $ \tenv ->
          withResourceScope $ \scope -> do
            s3Storage <- newS3Storage scope s3Cfg
            let setEnvStorage :: AppEnv -> Storage -> AppEnv
                setEnvStorage e s = e {CoreApp.storage = s}
                s3Env = setEnvStorage tenv.appEnv s3Storage
            (authorPrincipal, postId) <- seedAuthorAndPost s3Env
            (env1, authorCookie, authorCsrf) <- actingAsPrincipal authorPrincipal s3Env
            app <- mkStarterWaiApp env1

            let boundary = "----S3I05Boundary"
            rUp <-
              sendReq
                app
                methodPost
                ("/posts/" <> BS8.pack (show postId.unPostId) <> "/attachments")
                ( withCsrfHeader
                    (TE.encodeUtf8 authorCsrf)
                    [ (hCookie, authorCookie)
                    , (hXInertia, "true")
                    , (hContentType, "multipart/form-data; boundary=" <> boundary)
                    ]
                )
                (buildMpBody boundary [("attachment", Just ("s3-diagram.png", "image/png"), validPng)])
            simpleStatus rUp `shouldBe` status303

            attRows <-
              either (fail . T.unpack) pure
                =<< runAppM env1 (transaction (Right @Text <$> listAttachmentsForPost postId))
            (attKey, attRec) <-
              case attRows of
                [Entity k r] -> pure (k, r)
                other -> fail ("Expected 1 attachment row, got: " <> show (length other))
            objKey <- either (fail . show) pure (mkObjectKey attRec.postAttachmentRecordObjectKey)
            s3Storage.storageExists objKey >>= (`shouldBe` Right True)

            let attId = AttachmentId (fromSqlKey attKey)
                dlUrl = webLinks.posts.attachmentsDownload postId attId
            rDl <- sendReq app methodGet (TE.encodeUtf8 dlUrl) [(hCookie, authorCookie)] ""
            simpleStatus rDl `shouldBe` status200
            LBS.toStrict (simpleBody rDl) `shouldBe` validPng

            let delUrl = webLinks.posts.attachmentsDestroy postId attId
            rDel <-
              sendReq
                app
                methodDelete
                (TE.encodeUtf8 delUrl)
                (withCsrfHeader (TE.encodeUtf8 authorCsrf) [(hCookie, authorCookie), (hXInertia, "true")])
                ""
            simpleStatus rDel `shouldBe` status303
            s3Storage.storageExists objKey >>= (`shouldBe` Right False)
            rDlAfter <- sendReq app methodGet (TE.encodeUtf8 dlUrl) [(hCookie, authorCookie)] ""
            simpleStatus rDlAfter `shouldBe` status404
#endif

#ifdef WITH_SMTP_DRIVER
  mSmtpHost <- runIO (lookupEnv "SMTP_TEST_HOST")
  mMailpitApi <- runIO (lookupEnv "MAILPIT_API_URL")
  case (mSmtpHost, mMailpitApi) of
    (Just smtpHostStr, Just mailpitApiUrl) -> do
      smtpPort <- runIO $ do
        mP <- lookupEnv "SMTP_TEST_PORT"
        pure (maybe 1025 id (mP >>= readMaybe))
      let liveSmtpCfg =
            SmtpConfig
              { smtpHost = T.pack smtpHostStr
              , smtpPort = smtpPort
              , smtpUsername = Nothing
              , smtpPassword = Nothing
              , smtpTlsMode = SmtpPlainDevOnly
              , smtpTimeoutSeconds = 10
              , smtpHeloDomain = "localhost"
              , smtpDefaultFrom = "noreply@example.test"
              }
          assertWelcomeInMailpit :: Text -> Text -> IO ()
          assertWelcomeInMailpit expectedIdem expectedRecipient = do
            mgr <- newManager defaultManagerSettings
            reqList <- parseRequest (mailpitApiUrl <> "/api/v1/messages")
            respList <- httpLbs reqList mgr
            responseStatus respList `shouldBe` status200
            msgId <-
              case eitherDecode @Value (responseBody respList) of
                Left err -> fail ("Failed to decode Mailpit list: " <> err)
                Right (Object root)
                  | Just (Array arr) <- KM.lookup "messages" root -> do
                      let matches =
                            [ mid
                            | Object item <- toList arr
                            , Just (Array toArr) <- [KM.lookup "To" item]
                            , any
                                (\case Object o -> KM.lookup "Address" o == Just (String expectedRecipient); _ -> False)
                                (toList toArr)
                            , Just (String mid) <- [KM.lookup "ID" item]
                            ]
                      case matches of
                        (firstId : _) -> pure firstId
                        [] -> fail ("Expected Mailpit message for " <> T.unpack expectedRecipient)
                Right other -> fail ("Unexpected Mailpit list response: " <> show other)
            reqDetail <- parseRequest (mailpitApiUrl <> "/api/v1/message/" <> T.unpack msgId)
            respDetail <- httpLbs reqDetail mgr
            responseStatus respDetail `shouldBe` status200
            case eitherDecode @Value (responseBody respDetail) of
              Left err -> fail err
              Right (Object detail) -> do
                case KM.lookup "HTML" detail of
                  Just (String htmlTxt) -> htmlTxt `shouldSatisfy` T.isInfixOf "Welcome"
                  other -> expectationFailure ("Expected HTML body, got: " <> show other)
                case KM.lookup "Text" detail of
                  Just (String txtBody) -> txtBody `shouldSatisfy` T.isInfixOf "Welcome"
                  other -> expectationFailure ("Expected Text body, got: " <> show other)
              Right other -> fail (show other)
            reqHdrs <- parseRequest (mailpitApiUrl <> "/api/v1/message/" <> T.unpack msgId <> "/headers")
            respHdrs <- httpLbs reqHdrs mgr
            responseStatus respHdrs `shouldBe` status200
            case eitherDecode @Value (responseBody respHdrs) of
              Left err -> fail err
              Right (Object hdrObj) ->
                KM.lookup "X-Idempotency-Key" hdrObj `shouldBe` Just (Array (pure (String expectedIdem)))
              Right other -> fail (show other)

      describe "Feature.DriverWiringSpec live Mailpit relay (SQLite SMTP-I02)" $ do
        it "SMTP-I02 (SQLite): enqueues WelcomeMail via enqueueMailableTx and delivers through newSmtpMailer into Mailpit" $ do
          sqliteCfg <- defaultSqliteTestConfig
          withSqliteTestDb sqliteCfg $ \tenv ->
            withResourceScope $ \scope -> do
              smtpMailer <- newSmtpMailer scope tenv.appEnv.config.appEnv tenv.appEnv.logger liveSmtpCfg
              let envSmtp = tenv.appEnv {mailer = smtpMailer}
              renderCtx <- either (fail . show) pure (mkMailRenderContext envSmtp.config)
              recipient <- either (fail . show) pure (mkMailAddress "welcome-sqlite@example.test")
              let welcome = WelcomeMail recipient "SQLite Reader" 7001
              enqRes <- runAppM envSmtp (transaction (enqueueMailableTx renderCtx welcome))
              _ <- either (fail . show) pure enqRes
              relayed <- runAppM envSmtp relayQueuedMailOnce
              relayed `shouldSatisfy` \case Right (Just _) -> True; _ -> False
              assertWelcomeInMailpit "auth.welcome:7001" "welcome-sqlite@example.test"

      describe "Feature.DriverWiringSpec Postgres mail.send worker + Mailpit (SMTP-I02, SMTP-I03)" $ do
        it "SMTP-I02 & SMTP-I03 (Postgres): mail.send worker delivers WelcomeMail into Mailpit and retries on SMTP outage with redacted last_error" $
          withIsolatedTestDb 2 $ \tenv ->
            withResourceScope $ \scope -> do
              smtpMailer <- newSmtpMailer scope tenv.appEnv.config.appEnv tenv.appEnv.logger liveSmtpCfg
              let envSmtp = tenv.appEnv {mailer = smtpMailer}
              renderCtx <- either (fail . show) pure (mkMailRenderContext envSmtp.config)
              recipient <- either (fail . show) pure (mkMailAddress "welcome-pg-worker@example.test")
              let welcome = WelcomeMail recipient "Postgres Worker Reader" 7002
              enqRes <- runAppM envSmtp (transaction (enqueueMailableTx renderCtx welcome))
              jobId <- either (fail . show) pure enqRes
              wid <- mkWorkerId
              let wOpts =
                    WorkerOptions
                      { woWorkerId = wid
                      , woQueues = ["mail"]
                      , woConcurrency = 1
                      , woPollIntervalMs = 50
                      , woLeaseSeconds = 30
                      , woHeartbeatSeconds = 10
                      , woDrainTimeout = 5
                      , woBackoffPolicy = defaultBackoffPolicy
                      }
              summary <- runWorkerOnce envSmtp starterJobRegistry wOpts
              summary.wrsSucceeded `shouldBe` 1
              mEnv <- fetchJobEnvelope tenv.dbPool jobId
              fmap (.jobEnvStatus) mEnv `shouldBe` Just JobCompleted
              assertWelcomeInMailpit "auth.welcome:7002" "welcome-pg-worker@example.test"

              closedPort <- findClosedLocalPort
              let secretPass = "NEVER-LEAK-WORKER-SMTP-SECRET-88" :: Text
                  downCfg =
                    liveSmtpCfg
                      { smtpPort = closedPort
                      , smtpUsername = Just "worker-relay"
                      , smtpPassword = Just (mkSecret secretPass)
                      , smtpTimeoutSeconds = 3
                      }
              downMailer <- newSmtpMailer scope tenv.appEnv.config.appEnv tenv.appEnv.logger downCfg
              let envDown = tenv.appEnv {mailer = downMailer}
              recipient2 <- either (fail . show) pure (mkMailAddress "retry-pg-worker@example.test")
              let welcome2 = WelcomeMail recipient2 "Retry Reader" 7003
              enqRes2 <- runAppM envDown (transaction (enqueueMailableTx renderCtx welcome2))
              jobId2 <- either (fail . show) pure enqRes2
              summary2 <- runWorkerOnce envDown starterJobRegistry wOpts
              summary2.wrsRetried `shouldBe` 1
              mEnv2 <- fetchJobEnvelope tenv.dbPool jobId2
              case mEnv2 of
                Nothing -> expectationFailure "Expected retried job envelope"
                Just envRow -> do
                  envRow.jobEnvStatus `shouldBe` JobRetry
                  case envRow.jobEnvLastError of
                    Nothing -> expectationFailure "Expected populated last_error on retried job"
                    Just errVal -> do
                      let rendered = show errVal
                      unless (not (T.unpack secretPass `isInfixOf` rendered)) $
                        expectationFailure "SMTP password leaked into job_queue.last_error"
    _ -> pure ()
#endif

#ifdef WITH_REDIS_DRIVER
  mValkeyUrl <- runIO (lookupEnv "VALKEY_URL")
  case mValkeyUrl of
    Nothing -> pure ()
    Just rawValkeyUrl -> describe "Feature.DriverWiringSpec live Valkey account deletion revocation (S5.2-09)" $ do
      it "S5.2-09: deleting an account revokes all of its active Redis sessions immediately" $ do
        let redisSrc =
              configSourceFromList
                [ ("REDIS_URL", T.pack rawValkeyUrl)
                , ("REDIS_KEY_PREFIX", "starter_acct_del:")
                ]
        redisCfg <- either (fail . show) pure (parseRedisConfigForMode Test redisSrc)
        sqliteCfg <- defaultSqliteTestConfig
        withSqliteTestDb sqliteCfg $ \tenv ->
          withResourceScope $ \scope -> do
            conn <- acquireRedisConn scope redisCfg
            let rSess = redisSessionStore conn redisCfg.redisKeyPrefix tenv.appEnv.clock defaultSessionConfig
                setEnvSessionStore :: AppEnv -> SessionStore -> AppEnv
                setEnvSessionStore e s = e {sessionStore = s}
                envWithRedis = setEnvSessionStore tenv.appEnv rSess
            acctKey <-
              either (fail . T.unpack) pure
                =<< runAppM
                  envWithRedis
                  ( transaction $
                      Right @Text
                        <$> runSql
                          ( insert
                              AccountRecord
                                { accountRecordEmail = "redis-delete-account@example.test"
                                , accountRecordDisplayName = "Redis Delete Account"
                                , accountRecordRoleTag = "author"
                                , accountRecordPasswordHash = emptyPasswordHash
                                , accountRecordEmailVerifiedAt = Just sampleTime
                                , accountRecordCreatedAt = sampleTime
                                , accountRecordUpdatedAt = sampleTime
                                }
                          )
                  )
            let acctInt = fromSqlKey acctKey
            (sid1, _) <- rSess.createSession (Just acctInt) Nothing Nothing
            (sid2, _) <- rSess.createSession (Just acctInt) Nothing Nothing
            rSess.loadSession sid1 >>= (`shouldSatisfy` (/= Nothing))
            rSess.loadSession sid2 >>= (`shouldSatisfy` (/= Nothing))
            delRes <- deleteAccountAndRevokeSessions envWithRedis acctKey
            delRes `shouldBe` Right 2
            rSess.loadSession sid1 `shouldReturn` Nothing
            rSess.loadSession sid2 `shouldReturn` Nothing
#endif
