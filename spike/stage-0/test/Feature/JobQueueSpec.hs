module Feature.JobQueueSpec (spec) where

import Application.Monad (AppM, CapturedMail (..), runAppM, runSql, transaction)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, mapConcurrently_, wait)
import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (throwIO)
import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.=))
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Int (Int64)
import Data.List (nub)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Database.Persist.Sql (Single (..), SqlPersistT, rawSql)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Posts (PostId (..), PublishError (..), UserId (..), publishPost)
import Framework.Data.Tx (withTxPgConn)
import Framework.Jobs
  ( EnqueueResult (..)
  , FailedJobRecord (..)
  , IsJob (..)
  , JobOutcome (..)
  , WorkerConfig (..)
  , defaultWorkerConfig
  , enqueue
  , listFailedJobs
  , registerJob
  , runWorkerOnce
  , runWorkerWithShutdown
  )
import Jobs.NotifyPostPublished
  ( NotifyPostPublished (..)
  , handleNotifyPostPublished
  , mkPostPublishedIdempotencyKey
  , publishPostAndEnqueue
  )
import Models.Publishing (loadDomainPost, persistPublishedState)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import TestSupport.Postgres (TestDbEnv (..), seedAccountAndDraftPost, withAdminConn, withIsolatedTestDb)

newtype PoisonJob = PoisonJob { tag :: Text }
  deriving stock (Eq, Show)

instance ToJSON PoisonJob where
  toJSON j = object ["jobType" .= ("test.poison" :: Text), "tag" .= j.tag]

instance FromJSON PoisonJob where
  parseJSON = withObject "PoisonJob" $ \o -> PoisonJob <$> o .: "tag"

instance IsJob PoisonJob where
  jobTypeName _ = "test.poison"
  currentPayloadVersion _ = 1
  jobIdempotencyKey _ = Nothing
  jobMaxAttempts _ = 3

newtype SlowJob = SlowJob { label :: Text }
  deriving stock (Eq, Show)

instance ToJSON SlowJob where
  toJSON j = object ["jobType" .= ("test.slow" :: Text), "label" .= j.label]

instance FromJSON SlowJob where
  parseJSON = withObject "SlowJob" $ \o -> SlowJob <$> o .: "label"

instance IsJob SlowJob where
  jobTypeName _ = "test.slow"
  currentPayloadVersion _ = 1
  jobIdempotencyKey _ = Nothing

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil 0 _ = pure False
waitUntil retries checkFn = do
  ok <- checkFn
  if ok
    then pure True
    else threadDelay 25_000 >> waitUntil (retries - 1) checkFn

spec :: Spec
spec =
  describe "Feature.JobQueue" $ do
    it "Q-01: atomic TxM enqueue shares exact backend pid with business write and rolls back cleanly" $
      withIsolatedTestDb 1 $ \tenv -> do
        (_, _, pid, uid) <- seedAccountAndDraftPost tenv
        now <- getCurrentTime
        res <- runAppM tenv.appEnv . transaction $ do
          persistPidRows <- runSql (rawSql "SELECT pg_backend_pid()" [] :: SqlPersistT IO [Single Int])
          mDom <- runSql (loadDomainPost pid)
          case (persistPidRows, mDom) of
            ([Single persistPid], Just dom) ->
              case publishPost uid now dom of
                Left err -> pure (Left err :: Either PublishError (Int, Int, EnqueueResult))
                Right updated -> do
                  runSql (persistPublishedState updated)
                  enqRes <-
                    enqueue
                      NotifyPostPublished
                        { postId = pid
                        , recipientUserId = uid
                        , publishedByUserId = uid
                        , publishedAt = now
                        , payloadVersion = 2
                        , idempotencyKey = mkPostPublishedIdempotencyKey pid
                        , notifyChannel = Just "email"
                        }
                  rawPidRows <- withTxPgConn (\conn -> PG.query_ conn "SELECT pg_backend_pid()" :: IO [Only Int])
                  case (enqRes, rawPidRows) of
                    (Right ok, [Only rawPid]) -> pure (Right (persistPid, rawPid, ok))
                    _                         -> pure (Left EmptyBodyCannotPublish)
            _ -> pure (Left EmptyBodyCannotPublish)
        case res of
          Right (pidA, pidB, Enqueued _) -> pidA `shouldBe` pidB
          other -> expectationFailure ("Expected matching PIDs, got " <> show other)

        -- Rollback proof: a rolled-back enqueue leaves 0 new rows in job_queue
        rbRes <- runAppM tenv.appEnv . transaction $ do
          _ <-
            enqueue
              NotifyPostPublished
                { postId = PostId 999
                , recipientUserId = uid
                , publishedByUserId = uid
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = "post.published:999"
                , notifyChannel = Just "email"
                }
          pure (Left ("rollback" :: Text) :: Either Text ())
        rbRes `shouldBe` Left "rollback"
        withAdminConn tenv $ \conn -> do
          [Only cnt] <-
            PG.query conn "SELECT count(*) FROM job_queue WHERE idempotency_key = ?" (Only ("post.published:999" :: Text))
              :: IO [Only Int64]
          cnt `shouldBe` 0

    it "Q-02: 8 concurrent workers drain 40 jobs via SKIP LOCKED with 0 duplicate claims" $
      withIsolatedTestDb 10 $ \tenv -> do
        now <- getCurrentTime
        let totalJobs = 40 :: Int
        enqAll <- runAppM tenv.appEnv . transaction $ do
          forM_ [1 .. totalJobs] $ \idx -> do
            let pid = PostId (fromIntegral idx)
            void . enqueue $
              NotifyPostPublished
                { postId = pid
                , recipientUserId = UserId 1
                , publishedByUserId = UserId 1
                , publishedAt = now
                , payloadVersion = 2
                , idempotencyKey = "race-job:" <> T.pack (show idx)
                , notifyChannel = Just "email"
                }
          pure (Right () :: Either Text ())
        enqAll `shouldBe` Right ()

        claimsVar <- newTVarIO ([] :: [(Int64, Text)])
        let recordHandler :: Text -> NotifyPostPublished -> AppM JobOutcome
            recordHandler workerTag job = liftIO $ do
              threadDelay 5_000
              atomically $ modifyTVar' claimsVar (\xs -> (job.postId.unPostId, workerTag) : xs)
              pure JobSucceeded
            workerLoop workerIdx = do
              let wTag = "race-worker-" <> T.pack (show workerIdx)
                  wCfg = defaultWorkerConfig { workerId = wTag, maxConcurrency = 1, pollIntervalMs = 20 }
                  reg = registerJob (recordHandler wTag) mempty
                  go = do
                    worked <- runWorkerOnce tenv.appEnv wCfg reg
                    if worked
                      then go
                      else do
                        done <- length <$> readTVarIO claimsVar
                        if done >= totalJobs
                          then pure ()
                          else threadDelay 10_000 >> do
                            -- Double check DB pending count so workers terminate cleanly
                            pending <- withAdminConn tenv $ \conn -> do
                              [Only n] <-
                                PG.query_ conn "SELECT count(*) FROM job_queue WHERE status IN ('queued', 'retry', 'locked')"
                                  :: IO [Only Int64]
                              pure n
                            if pending == 0 then pure () else go
              go

        mapConcurrently_ workerLoop [1 .. 8 :: Int]

        claims <- readTVarIO claimsVar
        length claims `shouldBe` totalJobs
        let claimedPostIds = map fst claims
        Set.size (Set.fromList claimedPostIds) `shouldBe` totalJobs
        length (nub claimedPostIds) `shouldBe` totalJobs

        withAdminConn tenv $ \conn -> do
          [Only completedCnt] <-
            PG.query_ conn "SELECT count(*) FROM job_queue WHERE status = 'completed'" :: IO [Only Int64]
          completedCnt `shouldBe` fromIntegral totalJobs

    it "Q-03a: heartbeat extends lease_expires_at so second worker does not steal a slow job" $
      withIsolatedTestDb 4 $ \tenv -> do
        void . runAppM tenv.appEnv . transaction $ do
          _ <- enqueue (SlowJob "heartbeat-probe")
          pure (Right () :: Either Text ())

        startedGate <- newEmptyMVar
        execCountVar <- newTVarIO (0 :: Int)
        let slowHandler :: SlowJob -> AppM JobOutcome
            slowHandler _ = liftIO $ do
              atomically (modifyTVar' execCountVar (+ 1))
              void (tryPutMVar startedGate ())
              threadDelay 1_500_000
              pure JobSucceeded
            reg = registerJob slowHandler mempty
            wCfg1 =
              defaultWorkerConfig
                { workerId = "hb-worker-1"
                , maxConcurrency = 1
                , leaseSeconds = 1.0
                , heartbeatSeconds = 0.3
                , pollIntervalMs = 25
                }
            wCfg2 =
              defaultWorkerConfig
                { workerId = "hb-worker-2"
                , maxConcurrency = 1
                , leaseSeconds = 1.0
                , heartbeatSeconds = 0.3
                , pollIntervalMs = 50
                }
        stop2 <- newEmptyMVar
        w1 <- async (runWorkerOnce tenv.appEnv wCfg1 reg)
        takeMVar startedGate
        initialLease <- withAdminConn tenv $ \conn -> do
          [Only lease0] <- PG.query_ conn "SELECT lease_expires_at FROM job_queue LIMIT 1" :: IO [Only (Maybe UTCTime)]
          pure lease0
        w2 <- async (runWorkerWithShutdown tenv.appEnv wCfg2 reg stop2)
        threadDelay 700_000
        renewedLease <- withAdminConn tenv $ \conn -> do
          [Only lease1] <- PG.query_ conn "SELECT lease_expires_at FROM job_queue LIMIT 1" :: IO [Only (Maybe UTCTime)]
          pure lease1
        worked1 <- wait w1
        void (tryPutMVar stop2 ())
        wait w2
        worked1 `shouldBe` True
        case (initialLease, renewedLease) of
          (Just t0, Just t1) -> t1 `shouldSatisfy` (> t0)
          other -> expectationFailure ("Expected lease timestamps to extend, got " <> show other)
        execCount <- readTVarIO execCountVar
        execCount `shouldBe` 1
        withAdminConn tenv $ \conn -> do
          [(st, att)] <- PG.query_ conn "SELECT status, attempts FROM job_queue LIMIT 1" :: IO [(Text, Int)]
          st `shouldBe` "completed"
          att `shouldBe` 1

    it "Q-04: backs off exponentially and quarantines poison job into status = 'failed' with JSONB last_error" $
      withIsolatedTestDb 2 $ \tenv -> do
        void . runAppM tenv.appEnv . transaction $ do
          _ <- enqueue (PoisonJob "bad-smtp")
          pure (Right () :: Either Text ())

        let poisonHandler :: PoisonJob -> AppM JobOutcome
            poisonHandler _ = liftIO (throwIO (userError "transient SMTP timeout"))
            reg = registerJob poisonHandler mempty
            wCfg =
              defaultWorkerConfig
                { workerId = "poison-worker"
                , maxConcurrency = 1
                , baseBackoffSeconds = 0.2
                , pollIntervalMs = 20
                }

        -- Attempt 1 -> status = 'retry', run_at ~ +0.2s
        t1 <- getCurrentTime
        w1 <- runWorkerOnce tenv.appEnv wCfg reg
        w1 `shouldBe` True
        (st1, att1, runAt1) <- withAdminConn tenv $ \conn -> do
          [row] <- PG.query_ conn "SELECT status, attempts, run_at FROM job_queue LIMIT 1" :: IO [(Text, Int, UTCTime)]
          pure row
        st1 `shouldBe` "retry"
        att1 `shouldBe` 1
        let delay1 = realToFrac (diffUTCTime runAt1 t1) :: Double
        delay1 `shouldSatisfy` (\d -> d >= 0.15 && d <= 1.0)

        -- Attempt 2 after delay1 -> status = 'retry', run_at ~ +0.4s (> delay1)
        threadDelay 260_000
        t2 <- getCurrentTime
        w2 <- runWorkerOnce tenv.appEnv wCfg reg
        w2 `shouldBe` True
        (st2, att2, runAt2) <- withAdminConn tenv $ \conn -> do
          [row] <- PG.query_ conn "SELECT status, attempts, run_at FROM job_queue LIMIT 1" :: IO [(Text, Int, UTCTime)]
          pure row
        st2 `shouldBe` "retry"
        att2 `shouldBe` 2
        let delay2 = realToFrac (diffUTCTime runAt2 t2) :: Double
        delay2 `shouldSatisfy` (\d -> d >= 0.35 && d > delay1)

        -- Attempt 3 after delay2 -> status = 'failed', failed_at populated, last_error JSONB populated
        threadDelay 460_000
        w3 <- runWorkerOnce tenv.appEnv wCfg reg
        w3 `shouldBe` True
        (st3, att3, mFailedAt, mLastErr) <- withAdminConn tenv $ \conn -> do
          [row] <-
            PG.query_ conn "SELECT status, attempts, failed_at, last_error FROM job_queue LIMIT 1"
              :: IO [(Text, Int, Maybe UTCTime, Maybe Value)]
          pure row
        st3 `shouldBe` "failed"
        att3 `shouldBe` 3
        mFailedAt `shouldSatisfy` (/= Nothing)
        mLastErr `shouldSatisfy` (/= Nothing)

        -- Subsequent polls skip poisoned job permanently, and listFailedJobs surfaces it
        w4 <- runWorkerOnce tenv.appEnv wCfg reg
        w4 `shouldBe` False
        failedRows <- listFailedJobs tenv.dbPool
        length failedRows `shouldBe` 1
        case failedRows of
          [f] -> do
            f.jobType `shouldBe` "test.poison"
            f.attempts `shouldBe` 3
          _ -> expectationFailure "Expected exactly 1 failed job record"

    it "Q-05: decodes v1 and v2 NotifyPostPublished payloads and deduplicates post-commit Mail.PostPublished capture" $
      withIsolatedTestDb 2 $ \tenv -> do
        (_, _, pid, uid) <- seedAccountAndDraftPost tenv
        pubRes <- runAppM tenv.appEnv (publishPostAndEnqueue uid pid)
        case pubRes of
          Right _  -> pure ()
          Left err -> expectationFailure ("publishPostAndEnqueue failed: " <> show err)

        now <- getCurrentTime
        -- Insert a raw v1 JSONB fixture omitting notifyChannel (using a distinct idempotency_key so both rows execute,
        -- plus a replay row carrying the exact same mailIdempotencyKey to verify mailSink deduplication).
        withAdminConn tenv $ \conn -> do
          let v1Payload =
                object
                  [ "jobType" .= ("posts.notify_published" :: Text)
                  , "postId" .= pid.unPostId
                  , "recipientUserId" .= uid.unUserId
                  , "publishedByUserId" .= uid.unUserId
                  , "publishedAt" .= now
                  , "payloadVersion" .= (1 :: Int)
                  , "idempotencyKey" .= ("post.published:v1-fixture:" <> T.pack (show pid.unPostId))
                  ]
              replayPayload =
                object
                  [ "jobType" .= ("posts.notify_published" :: Text)
                  , "postId" .= pid.unPostId
                  , "recipientUserId" .= uid.unUserId
                  , "publishedByUserId" .= uid.unUserId
                  , "publishedAt" .= now
                  , "payloadVersion" .= (2 :: Int)
                  , "idempotencyKey" .= mkPostPublishedIdempotencyKey pid
                  , "notifyChannel" .= ("email" :: Text)
                  ]
          void $
            PG.execute
              conn
              "INSERT INTO job_queue (payload) VALUES (?)"
              (Only v1Payload)
          -- Insert replay with NULL column idempotency_key (trigger copies only if NULL; use distinct column key
          -- while payload carries the original mailIdempotencyKey to simulate at-least-once delivery replay)
          void $
            PG.execute
              conn
              "INSERT INTO job_queue (job_type, payload_version, payload, idempotency_key) VALUES ('posts.notify_published', 2, ?, ?)"
              (replayPayload, "replay-wrapper:" <> mkPostPublishedIdempotencyKey pid)

        let reg = registerJob handleNotifyPostPublished mempty
            wCfg = defaultWorkerConfig { workerId = "mail-worker", maxConcurrency = 1 }
            drainAll = do
              worked <- runWorkerOnce tenv.appEnv wCfg reg
              if worked then drainAll else pure ()
        drainAll

        -- All 3 job rows completed (trigger synced v1 metadata too)
        withAdminConn tenv $ \conn -> do
          [Only completedCnt] <- PG.query_ conn "SELECT count(*) FROM job_queue WHERE status = 'completed'" :: IO [Only Int64]
          completedCnt `shouldBe` 3

        -- mailSink holds 2 deduplicated emails: original v2 key + distinct v1 fixture key (replay deduplicated!)
        captured <- readTVarIO tenv.mailSink
        length captured `shouldBe` 2
        let keys = map (.mailIdempotencyKey) captured
        keys `shouldSatisfy` elem (mkPostPublishedIdempotencyKey pid)
        keys `shouldSatisfy` elem ("post.published:v1-fixture:" <> T.pack (show pid.unPostId))
        forM_ captured $ \m -> do
          m.mailTo `shouldBe` "editor@example.test"
          m.mailSubject `shouldBe` "Published: Stage 0 Atomic Publishing"
          LBS8.unpack m.mailHtmlBody `shouldSatisfy` ("Stage 0 Atomic Publishing" `T.isInfixOf`) . T.pack
          m.mailTextBody `shouldSatisfy` ("Stage 0 Atomic Publishing" `T.isInfixOf`)

    it "Q-06: graceful shutdown drains in-flight job to completed and leaves remaining jobs queued" $
      withIsolatedTestDb 3 $ \tenv -> do
        void . runAppM tenv.appEnv . transaction $ do
          forM_ ["job-1", "job-2", "job-3" :: Text] $ \lbl ->
            void (enqueue (SlowJob lbl))
          pure (Right () :: Either Text ())

        enteredJob1 <- newEmptyMVar
        let drainHandler :: SlowJob -> AppM JobOutcome
            drainHandler _ = liftIO $ do
              void (tryPutMVar enteredJob1 ())
              threadDelay 400_000
              pure JobSucceeded
            reg = registerJob drainHandler mempty
            wCfg =
              defaultWorkerConfig
                { workerId = "drain-worker"
                , maxConcurrency = 1
                , pollIntervalMs = 20
                , drainTimeoutSeconds = 5.0
                }
        stopFlag <- newEmptyMVar
        workerThread <- async (runWorkerWithShutdown tenv.appEnv wCfg reg stopFlag)
        takeMVar enteredJob1
        -- Confirm Job #1 is locked before signaling stop
        lockedOk <- waitUntil 40 $ withAdminConn tenv $ \conn -> do
          [Only n] <- PG.query_ conn "SELECT count(*) FROM job_queue WHERE status = 'locked'" :: IO [Only Int64]
          pure (n == 1)
        lockedOk `shouldBe` True
        void (tryPutMVar stopFlag ())
        wait workerThread
        cancel workerThread

        withAdminConn tenv $ \conn -> do
          rows <- PG.query_ conn "SELECT status, attempts FROM job_queue ORDER BY id ASC" :: IO [(Text, Int)]
          rows `shouldBe` [("completed", 1), ("queued", 0), ("queued", 0)]
