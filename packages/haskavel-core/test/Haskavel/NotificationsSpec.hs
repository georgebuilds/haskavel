module Haskavel.NotificationsSpec (spec) where

import Control.Concurrent.STM (atomically, isEmptyTBQueue, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (try)
import Data.Aeson (object, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Pool (destroyAllResources)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist.Sql (Single (..), rawExecute, rawSql)
import Haskavel.Auth.Password (Argon2Params (..), newPasswordHasher, productionArgon2Params)
import Haskavel.Auth.Throttle (ThrottleConfig (..), inMemoryLoginThrottle)
import Haskavel.Broadcast (
  BroadcastMessage (..),
  ChannelType (..),
  broadcastTx,
  closeBroadcastBroker,
  mkChannel,
  newInMemoryBroadcastBroker,
  subscribeBrokerChannel,
 )
import Haskavel.Cache (newLocalMemoryCache)
import Haskavel.Config (CoreConfig (..), defaultCoreConfig)
import Haskavel.Config.Secret (mkDatabaseUrl)
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  mkLazyRequestContext,
  runAppM,
  runWebM,
  sessionConfigFromCore,
 )
import Haskavel.Core.Lifecycle (newShutdownHandle)
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationSource (..),
  applyMigrations,
 )
import Haskavel.Data.Sqlite (createConfiguredSqlitePool, defaultSqliteBusyTimeoutMs)
import Haskavel.Data.Tx (TxM, runSql, runTxPool, withSavepoint)
import Haskavel.Mail (relayQueuedMailOnce)
import Haskavel.Notifications (
  NotificationChannel (..),
  NotificationDispatchResult (..),
  NotificationError (..),
  NotificationRecord (..),
  NotificationSpec (..),
  countUnreadNotificationsTx,
  enqueueNotificationTx,
  listNotificationsForRecipientTx,
  markNotificationReadOr404,
  markNotificationReadTx,
  notificationMailIdempotencyKey,
  pruneReadNotificationsTx,
 )
import Haskavel.Observability (MetricsSink (..), noopTracer)
import Haskavel.RateLimit (newLocalMemoryRateLimiter)
import Haskavel.Services (
  MailMessage (..),
  Mailer (..),
  localDiskStorage,
  noopLogger,
  systemClock,
 )
import Haskavel.Web.Session (newInMemorySessionStore)
import Network.Wai.Test (defaultRequest)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

findSqliteMigrationsDir :: IO FilePath
findSqliteMigrationsDir = do
  let candidates =
        [ "starter/database/migrations"
        , "../starter/database/migrations"
        , "../../starter/database/migrations"
        ]
  go candidates
  where
    go [] = fail "Could not locate starter/database/migrations"
    go (p : ps) = do
      ok <- doesDirectoryExist p
      if ok then pure p else go ps

withMigratedSqlitePool :: ((FilePath, AppEnv, IO [MailMessage]) -> IO a) -> IO a
withMigratedSqlitePool action =
  withSystemTempDirectory "haskavel-notif-sqlite" $ \tmpDir -> do
    migDir <- findSqliteMigrationsDir
    let dbFile = tmpDir </> "notif.sqlite"
        dbUrlTxt = "sqlite://" <> T.pack dbFile
        dbUrl = mkDatabaseUrl (TE.encodeUtf8 dbUrlTxt)
        migCfg =
          MigrationConfig
            { databaseUrl = dbUrl
            , migrationSources = [MigrationDirectory migDir]
            , targetSchema = "main"
            , lockTimeoutMs = 5000
            }
    applyMigrations migCfg >>= either (fail . show) (const (pure ()))
    pool <- createConfiguredSqlitePool dbUrl defaultCoreConfig.pool defaultSqliteBusyTimeoutMs
    sentMailVar <- newTVarIO ([] :: [MailMessage])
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
            { config = defaultCoreConfig
            , dbPool = Just pool
            , clock = systemClock
            , logger = noopLogger
            , mailer =
                Mailer
                  { sendMail = \msg -> atomically (modifyTVar' sentMailVar (<> [msg]))
                  }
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
    res <- action (dbFile, env, readTVarIO sentMailVar)
    destroyAllResources pool
    pure res

spec :: Spec
spec = describe
  "Haskavel.Notifications (S5.3-07 SQLite parity, TxM rollback/commit, idempotent mail, 404 IDOR, pruning)"
  $ do
    it
      "rolls back DB row, mail job, broadcast job, and savepoint post-commit hooks cleanly on TxM failure"
      $ withMigratedSqlitePool
      $ \(_, env, _) -> do
        pool <- maybe (fail "missing pool") pure env.dbPool
        -- Seed two accounts
        _ <-
          runTxPool pool $ do
            runSql
              ( rawExecute
                  "INSERT INTO account_record (id, email, display_name) VALUES (1, 'alice@example.test', 'Alice'), (2, 'bob@example.test', 'Bob')"
                  []
              )
            pure (Right () :: Either () ())
        privChan <- either (fail . T.unpack) pure (mkChannel PrivateChannel "accounts.1")
        broker <- newInMemoryBroadcastBroker
        (subQ, unsub) <- subscribeBrokerChannel broker (Set.singleton privChan) Nothing 16

        let spec1 =
              NotificationSpec
                { specRecipientId = 1
                , specType = "post.commented"
                , specVersion = 1
                , specPayload = object ["postId" .= (99 :: Int)]
                , specChannels = [NotifyDatabase, NotifyMail, NotifyBroadcast privChan]
                , specMailMessage =
                    Just
                      MailMessage
                        { mailTo = ["alice@example.test"]
                        , mailFrom = Just "noreply@haskavel.local"
                        , mailSubject = "New comment"
                        , mailHtmlBody = "<p>New comment</p>"
                        , mailTextBody = "New comment"
                        , mailIdempotencyKey = Nothing
                        }
                , specBroadcastEvent = "notification.created"
                , specExcludeSocketId = Nothing
                , specCorrelationId = Just "corr-rollback"
                }

        -- Rolled-back TxM must leave 0 notifications, 0 jobs, and 0 broadcasts
        rbRes <-
          runTxPool pool $ do
            _ <- enqueueNotificationTx spec1
            broadcastTx
              broker
              BroadcastMessage
                { broadcastChannel = privChan
                , broadcastEvent = "should.not.fire"
                , broadcastProps = Nothing
                , broadcastPayload = Nothing
                , broadcastExcludeSocketId = Nothing
                }
            pure (Left "abort" :: Either String ())
        rbRes `shouldBe` Left "abort"

        -- Savepoint rollback inside committed TxM also discards post-commit broadcast hook
        _ <-
          runTxPool pool $ do
            _ <-
              withSavepoint "sp_abort_bc" $ do
                broadcastTx
                  broker
                  BroadcastMessage
                    { broadcastChannel = privChan
                    , broadcastEvent = "sp.aborted"
                    , broadcastProps = Nothing
                    , broadcastPayload = Nothing
                    , broadcastExcludeSocketId = Nothing
                    }
                pure (Left () :: Either () ())
            pure (Right () :: Either () ())

        atomically (isEmptyTBQueue subQ) >>= (`shouldBe` True)
        Right notifsAfterRb <-
          runTxPool
            pool
            (Right <$> listNotificationsForRecipientTx 1 20 :: TxM (Either () [NotificationRecord]))
        notifsAfterRb `shouldBe` []
        Right jobCntAfterRb <-
          runTxPool pool $ do
            rows <- runSql (rawSql "SELECT count(*) FROM job_queue" []) :: TxM [Single Int]
            pure (Right (case rows of [Single n] -> n; _ -> -1) :: Either () Int)
        jobCntAfterRb `shouldBe` 0
        unsub
        closeBroadcastBroker broker

    it
      "commits DB notification + idempotent notif:<id>:mail + broadcast job, returns 404 on cross-user mark-read, and prunes old read rows"
      $ withMigratedSqlitePool
      $ \(_, env, readSentMail) -> do
        pool <- maybe (fail "missing pool") pure env.dbPool
        _ <-
          runTxPool pool $ do
            runSql
              ( rawExecute
                  "INSERT INTO account_record (id, email, display_name) VALUES (1, 'alice@example.test', 'Alice'), (2, 'bob@example.test', 'Bob')"
                  []
              )
            pure (Right () :: Either () ())
        privChan <- either (fail . T.unpack) pure (mkChannel PrivateChannel "accounts.1")
        let spec1 =
              NotificationSpec
                { specRecipientId = 1
                , specType = "post.published"
                , specVersion = 1
                , specPayload = object ["slug" .= ("hello-world" :: T.Text)]
                , specChannels = [NotifyDatabase, NotifyMail, NotifyBroadcast privChan]
                , specMailMessage =
                    Just
                      MailMessage
                        { mailTo = ["alice@example.test"]
                        , mailFrom = Just "noreply@haskavel.local"
                        , mailSubject = "Post published"
                        , mailHtmlBody = "<p>Published</p>"
                        , mailTextBody = "Published"
                        , mailIdempotencyKey = Nothing
                        }
                , specBroadcastEvent = "notification.created"
                , specExcludeSocketId = Nothing
                , specCorrelationId = Just "corr-commit"
                }
        committed <- runTxPool pool (enqueueNotificationTx spec1)
        dispatch <- either (fail . show) pure committed
        rec <- maybe (fail "Expected persisted notification record") pure dispatch.dispatchRecord
        rec.notifVersion `shouldBe` 1
        rec.notifRecipientId `shouldBe` 1
        dispatch.dispatchMailJobId `shouldSatisfy` maybe False (const True)
        length dispatch.dispatchBroadcastJobIds `shouldBe` 1

        -- Relay queued mail and verify deterministic notif:<id>:mail idempotency key
        relayRes <- runAppM env relayQueuedMailOnce
        relayRes `shouldSatisfy` either (const False) (maybe False (const True))
        sent <- readSentMail
        length sent `shouldBe` 1
        case sent of
          [m] -> m.mailIdempotencyKey `shouldBe` Just (notificationMailIdempotencyKey rec.notifId)
          other -> expectationFailure ("Expected 1 sent email, got: " <> show other)

        -- Cross-user mark-read (Bob attempting Alice's notification) returns False and 404 NotFoundError (never 403)
        let tRead = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 3600)
        Right bobUpdated <-
          runTxPool pool (Right <$> markNotificationReadTx rec.notifId 2 tRead :: TxM (Either () Bool))
        bobUpdated `shouldBe` False

        reqCtx <- mkLazyRequestContext env defaultRequest
        errRef <- newIORef (Nothing :: Maybe AppHttpError)
        tryRes <- try @AppHttpError (runWebM env reqCtx (markNotificationReadOr404 rec.notifId 2 tRead))
        case tryRes of
          Left e -> writeIORef errRef (Just e)
          Right () -> expectationFailure "Expected 404 NotFoundError for cross-user mark-read"
        readIORef errRef `shouldReturn` Just (NotFoundError "Notification not found.")

        -- Owner mark-read succeeds and unread count drops from 1 to 0
        Right unreadBefore <-
          runTxPool pool (Right <$> countUnreadNotificationsTx 1 :: TxM (Either () Int64))
        unreadBefore `shouldBe` 1
        Right aliceUpdated <-
          runTxPool pool (Right <$> markNotificationReadTx rec.notifId 1 tRead :: TxM (Either () Bool))
        aliceUpdated `shouldBe` True
        Right unreadAfter <-
          runTxPool pool (Right <$> countUnreadNotificationsTx 1 :: TxM (Either () Int64))
        unreadAfter `shouldBe` 0

        -- Pruning before read_at deletes 0 rows; pruning after read_at deletes 1 row
        Right prunedBefore <-
          runTxPool
            pool
            (Right <$> pruneReadNotificationsTx (addUTCTime (-60) tRead) :: TxM (Either () Int64))
        prunedBefore `shouldBe` 0
        Right prunedAfter <-
          runTxPool pool (Right <$> pruneReadNotificationsTx (addUTCTime 60 tRead) :: TxM (Either () Int64))
        prunedAfter `shouldBe` 1
        Right remaining <-
          runTxPool
            pool
            (Right <$> listNotificationsForRecipientTx 1 20 :: TxM (Either () [NotificationRecord]))
        remaining `shouldBe` []

        -- Invalid NotifyMail (missing specMailMessage) or invalid mail address inside a committed outer TxM
        -- must return Left without leaving orphaned notification_record rows
        Right (invalidMissingMail, invalidBadAddress) <-
          runTxPool pool $ do
            r1 <-
              enqueueNotificationTx
                NotificationSpec
                  { specRecipientId = 1
                  , specType = "invalid.missing_mail"
                  , specVersion = 1
                  , specPayload = object []
                  , specChannels = [NotifyDatabase, NotifyMail]
                  , specMailMessage = Nothing
                  , specBroadcastEvent = "notification.created"
                  , specExcludeSocketId = Nothing
                  , specCorrelationId = Nothing
                  }
            r2 <-
              enqueueNotificationTx
                NotificationSpec
                  { specRecipientId = 1
                  , specType = "invalid.bad_mail"
                  , specVersion = 1
                  , specPayload = object []
                  , specChannels = [NotifyDatabase, NotifyMail]
                  , specMailMessage =
                      Just
                        MailMessage
                          { mailTo = []
                          , mailFrom = Just "noreply@haskavel.local"
                          , mailSubject = "Broken"
                          , mailHtmlBody = "<p>Broken</p>"
                          , mailTextBody = "Broken"
                          , mailIdempotencyKey = Nothing
                          }
                  , specBroadcastEvent = "notification.created"
                  , specExcludeSocketId = Nothing
                  , specCorrelationId = Nothing
                  }
            pure
              ( Right (r1, r2) ::
                  Either
                    ()
                    ( Either NotificationError NotificationDispatchResult
                    , Either NotificationError NotificationDispatchResult
                    )
              )
        invalidMissingMail `shouldSatisfy` either (const True) (const False)
        invalidBadAddress `shouldSatisfy` either (const True) (const False)
        Right afterInvalidRows <-
          runTxPool
            pool
            (Right <$> listNotificationsForRecipientTx 1 20 :: TxM (Either () [NotificationRecord]))
        afterInvalidRows `shouldBe` []

        -- [NotifyMail]-only without NotifyDatabase must enqueue mail without persisting a phantom unread DB inbox row
        Right mailOnlyRes <-
          runTxPool pool $
            enqueueNotificationTx
              NotificationSpec
                { specRecipientId = 1
                , specType = "mail.only"
                , specVersion = 1
                , specPayload = object []
                , specChannels = [NotifyMail]
                , specMailMessage =
                    Just
                      MailMessage
                        { mailTo = ["alice@example.test"]
                        , mailFrom = Just "noreply@haskavel.local"
                        , mailSubject = "Mail only"
                        , mailHtmlBody = "<p>Mail only</p>"
                        , mailTextBody = "Mail only"
                        , mailIdempotencyKey = Just "custom-mail-only-key"
                        }
                , specBroadcastEvent = "notification.created"
                , specExcludeSocketId = Nothing
                , specCorrelationId = Nothing
                }
        mailOnlyRes.dispatchRecord `shouldBe` Nothing
        mailOnlyRes.dispatchMailJobId `shouldSatisfy` maybe False (const True)
        Right mailOnlyUnread <-
          runTxPool pool (Right <$> countUnreadNotificationsTx 1 :: TxM (Either () Int64))
        mailOnlyUnread `shouldBe` 0
  where
    shouldReturn action expected = action >>= (`shouldBe` expected)
