module Feature.BroadcastNotificationsSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (
  atomically,
  flushTBQueue,
  isEmptyTBQueue,
  modifyTVar',
  newTVarIO,
  readTVarIO,
 )
import Control.Exception (bracket, try)
import Control.Monad (void)
import Data.Aeson (Value (..), object, (.=))
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Broadcast (
  BroadcastError (..),
  BroadcastMessage (..),
  ChannelType (..),
  broadcastTx,
  mkChannel,
  newPgNotifyBroadcastBroker,
  pgNotifyListenerPid,
  publishBroadcast,
  subscribeBrokerChannel,
  subscribeBrokerResync,
 )
import Haskavel.Config (CoreConfig (..))
import Haskavel.Config.Secret (exposeDatabaseUrl, mkDatabaseUrl)
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  mkLazyRequestContext,
  runAppM,
  runWebM,
 )
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Data.Tx (TxM, runTxPool, withTxPgConn)
import Haskavel.Jobs (
  WorkerOptions (..),
  emptyJobRegistry,
  registerJob,
  runWorkerOnce,
  workerOptionsFromConfig,
 )
import Haskavel.Mail (relayQueuedMailOnce)
import Haskavel.Notifications (
  NotificationChannel (..),
  NotificationDispatchResult (..),
  NotificationRecord (..),
  NotificationSpec (..),
  countUnreadNotificationsTx,
  enqueueNotificationTx,
  listNotificationsForRecipientTx,
  markNotificationReadOr404,
  markNotificationReadTx,
  notificationBroadcastJobDefinition,
  notificationMailIdempotencyKey,
  pruneReadNotificationsTx,
 )
import Haskavel.Services (MailMessage (..), noopLogger)
import Haskavel.Test (
  CapturingBroadcastBroker (..),
  TestDbEnv (..),
  TestHandles (..),
  assertBroadcastCount,
  assertBroadcastOnChannel,
  assertNotificationChannels,
  assertNotificationCount,
  assertNotificationSentTo,
  defaultTestDbConfig,
  newCapturingBroadcastBroker,
  newCapturingNotificationSpy,
  readCapturedMail,
  recordCapturedNotification,
  withIsolatedDbTest,
 )
import Network.Wai.Test (defaultRequest)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

waitUntil :: Int -> Int -> IO Bool -> IO Bool
waitUntil 0 _ _ = pure False
waitUntil n delayUs predicate = do
  ok <- predicate
  if ok
    then pure True
    else threadDelay delayUs >> waitUntil (n - 1) delayUs predicate

spec :: Spec
spec = describe "Postgres Feature.BroadcastNotificationsSpec (S5.3-06, S5.3-07)" $ do
  it "validates CapturingBroadcastBroker and CapturingNotificationSpy test helpers" $ do
    capBroker <- newCapturingBroadcastBroker
    pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
    spy <- newCapturingNotificationSpy
    let spec1 =
          NotificationSpec
            { specRecipientId = 7
            , specType = "digest.ready"
            , specVersion = 1
            , specPayload = object ["count" .= (2 :: Int)]
            , specChannels = [NotifyDatabase, NotifyBroadcast pub]
            , specMailMessage = Nothing
            , specBroadcastEvent = "digest.ready"
            , specExcludeSocketId = Nothing
            , specCorrelationId = Nothing
            }
    recordCapturedNotification spy spec1
    assertNotificationCount 1 spy
    capturedSpec <- assertNotificationSentTo 7 "digest.ready" spy
    assertNotificationChannels [NotifyDatabase, NotifyBroadcast pub] capturedSpec

    publishBroadcast
      capBroker.capturingBroker
      BroadcastMessage
        { broadcastChannel = pub
        , broadcastEvent = "digest.ready"
        , broadcastProps = Nothing
        , broadcastPayload = Just (String "ready")
        , broadcastExcludeSocketId = Nothing
        }
    assertBroadcastCount 1 capBroker
    _ <- assertBroadcastOnChannel pub "digest.ready" capBroker
    pure ()

  it
    "S5.3-06: rejects PgBouncer transaction pooling hints, delivers atomic PG16 NOTIFY on commit, and reconnects + resyncs with 0 lost post-reconnect events after backend kill"
    $ do
      cfg <- defaultTestDbConfig
      withIsolatedDbTest cfg $ \dbEnv -> do
        let pool = dbEnv.dbPool
            rawUrl = exposeDatabaseUrl dbEnv.scopedUrl
            sep = if "?" `T.isInfixOf` TE.decodeUtf8Lenient rawUrl then "&" else "?"
            pgbUrl = mkDatabaseUrl (rawUrl <> TE.encodeUtf8 (sep <> "pgbouncer=true"))
        withResourceScope $ \badScope -> do
          res <- try @BroadcastError (newPgNotifyBroadcastBroker badScope pgbUrl noopLogger)
          case res of
            Left (BroadcastPgBouncerUnsupported _) -> pure ()
            Left otherErr -> expectationFailure ("Expected BroadcastPgBouncerUnsupported, got: " <> show otherErr)
            Right _ -> expectationFailure "Expected BroadcastPgBouncerUnsupported, but connection succeeded"

        withResourceScope $ \scope -> do
          broker <- newPgNotifyBroadcastBroker scope dbEnv.scopedUrl noopLogger
          ch <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
          (evQ, unsub) <- subscribeBrokerChannel broker (Set.singleton ch) Nothing 32
          resyncCountVar <- newTVarIO (0 :: Int)
          unsubResync <- subscribeBrokerResync broker (atomically (modifyTVar' resyncCountVar (+ 1)))

          -- Rolled-back TxM must deliver 0 NOTIFY messages
          rb <-
            runTxPool pool $ do
              broadcastTx
                broker
                BroadcastMessage
                  { broadcastChannel = ch
                  , broadcastEvent = "rolled.back"
                  , broadcastProps = Nothing
                  , broadcastPayload = Nothing
                  , broadcastExcludeSocketId = Nothing
                  }
              pure (Left "rollback" :: Either String ())
          rb `shouldBe` Left "rollback"
          threadDelay 100_000
          atomically (isEmptyTBQueue evQ) >>= (`shouldBe` True)

          -- Committed TxM delivers NOTIFY cleanly
          cm <-
            runTxPool pool $ do
              broadcastTx
                broker
                BroadcastMessage
                  { broadcastChannel = ch
                  , broadcastEvent = "committed.before.kill"
                  , broadcastProps = Nothing
                  , broadcastPayload = Just (String "ok")
                  , broadcastExcludeSocketId = Nothing
                  }
              pure (Right () :: Either () ())
          cm `shouldBe` Right ()
          gotBefore <- waitUntil 40 50_000 (not <$> atomically (isEmptyTBQueue evQ))
          gotBefore `shouldBe` True
          _ <- atomically (flushTBQueue evQ)

          -- Kill the dedicated listener backend via pg_terminate_backend and verify reconnect + resync + 0 lost post-reconnect events
          pidBefore <- pgNotifyListenerPid broker >>= maybe (fail "Missing initial listener pid") pure
          bracket (PG.connectPostgreSQL (exposeDatabaseUrl dbEnv.scopedUrl)) PG.close $ \adminConn ->
            void
              ( PG.query
                  adminConn
                  "SELECT pg_terminate_backend(?)"
                  (Only pidBefore) ::
                  IO [Only Bool]
              )

          reconnected <-
            waitUntil 80 50_000 $ do
              mPid <- pgNotifyListenerPid broker
              cnt <- readTVarIO resyncCountVar
              pure (cnt >= 1 && mPid /= Nothing && mPid /= Just pidBefore)
          reconnected `shouldBe` True
          _ <- atomically (flushTBQueue evQ)

          -- Post-reconnect broadcast arrives with 0 lost events
          cmAfter <-
            runTxPool pool $ do
              broadcastTx
                broker
                BroadcastMessage
                  { broadcastChannel = ch
                  , broadcastEvent = "committed.after.reconnect"
                  , broadcastProps = Nothing
                  , broadcastPayload = Just (String "recovered")
                  , broadcastExcludeSocketId = Nothing
                  }
              pure (Right () :: Either () ())
          cmAfter `shouldBe` Right ()
          gotAfter <-
            waitUntil 40 50_000 $ do
              emptyQ <- atomically (isEmptyTBQueue evQ)
              if emptyQ
                then pure False
                else do
                  evs <- atomically (flushTBQueue evQ)
                  pure (any (\e -> T.isInfixOf "committed.after.reconnect" (T.pack (show e))) evs)
          gotAfter `shouldBe` True
          unsubResync
          unsub

  it
    "S5.3-07: atomic PostgreSQL 16 TxM notifications fan out to DB, idempotent mail, and broadcast worker, enforcing 404 IDOR and pruning"
    $ do
      cfg <- defaultTestDbConfig
      withIsolatedDbTest cfg $ \dbEnv -> do
        let pool = dbEnv.dbPool
            env = dbEnv.appEnv
            fakes = dbEnv.testHandles
        _ <-
          runTxPool pool $ do
            _ <-
              withTxPgConn $ \conn ->
                PG.execute_
                  conn
                  "INSERT INTO account_record (id, email, display_name) VALUES (1, 'alice@example.test', 'Alice'), (2, 'bob@example.test', 'Bob')"
            pure (Right () :: Either () ())

        capBroker <- newCapturingBroadcastBroker
        privChan <- either (fail . T.unpack) pure (mkChannel PrivateChannel "accounts.1")
        let notifSpec =
              NotificationSpec
                { specRecipientId = 1
                , specType = "post.published"
                , specVersion = 1
                , specPayload = object ["postId" .= (55 :: Int)]
                , specChannels = [NotifyDatabase, NotifyMail, NotifyBroadcast privChan]
                , specMailMessage =
                    Just
                      MailMessage
                        { mailTo = ["alice@example.test"]
                        , mailFrom = Just "noreply@haskavel.local"
                        , mailSubject = "PG Notification"
                        , mailHtmlBody = "<p>Published</p>"
                        , mailTextBody = "Published"
                        , mailIdempotencyKey = Nothing
                        }
                , specBroadcastEvent = "notification.created"
                , specExcludeSocketId = Nothing
                , specCorrelationId = Just "pg-notif-corr"
                }

        -- Rolled-back TxM leaves 0 rows
        _ <- runTxPool pool (enqueueNotificationTx notifSpec >> pure (Left () :: Either () ()))
        Right emptyList <-
          runTxPool
            pool
            (Right <$> listNotificationsForRecipientTx 1 10 :: TxM (Either () [NotificationRecord]))
        emptyList `shouldBe` []

        -- Committed TxM persists DB row + enqueues mail + broadcast jobs
        dispatch <- runTxPool pool (enqueueNotificationTx notifSpec) >>= either (fail . show) pure
        rec <- maybe (fail "Missing DB notification") pure dispatch.dispatchRecord
        rec.notifVersion `shouldBe` 1

        -- Relay mail job and verify deterministic notif:<id>:mail key
        _ <- runAppM env relayQueuedMailOnce
        sentMails <- readCapturedMail fakes.capturingMailer
        length sentMails `shouldBe` 1
        case sentMails of
          [m] -> m.mailIdempotencyKey `shouldBe` Just (notificationMailIdempotencyKey rec.notifId)
          other -> expectationFailure ("Expected 1 sent email, got: " <> show other)

        -- Run broadcast worker once and verify CapturingBroadcastBroker received the event
        reg <-
          either
            (fail . show)
            pure
            (registerJob (notificationBroadcastJobDefinition capBroker.capturingBroker) emptyJobRegistry)
        baseOpts <- workerOptionsFromConfig env.config.queue
        let wOpts = baseOpts {woQueues = ["default"]}
        _ <- runWorkerOnce env reg wOpts
        assertBroadcastCount 1 capBroker
        _ <- assertBroadcastOnChannel privChan "notification.created" capBroker

        -- Cross-user mark-read (Bob on Alice's notification) throws 404 NotFoundError
        let tRead = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 7200)
        reqCtx <- mkLazyRequestContext env defaultRequest
        res404 <- try @AppHttpError (runWebM env reqCtx (markNotificationReadOr404 rec.notifId 2 tRead))
        res404 `shouldBe` Left (NotFoundError "Notification not found.")

        -- Owner mark-read + retention pruning
        Right okMark <-
          runTxPool pool (Right <$> markNotificationReadTx rec.notifId 1 tRead :: TxM (Either () Bool))
        okMark `shouldBe` True
        Right unreadNow <- runTxPool pool (Right <$> countUnreadNotificationsTx 1 :: TxM (Either () Int64))
        unreadNow `shouldBe` 0
        Right pruned <-
          runTxPool pool (Right <$> pruneReadNotificationsTx (addUTCTime 60 tRead) :: TxM (Either () Int64))
        pruned `shouldBe` 1
