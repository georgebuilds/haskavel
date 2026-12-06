module Feature.QueueWorkerSpec (spec) where

import Application (starterJobRegistry)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, concurrently, forConcurrently, wait)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM_, replicateM_, void)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), object, withObject, (.:), (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Pool (withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist (insert)
import Database.Persist.Sql (fromSqlKey, rawExecute)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Posts (PostId (..))
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Tx (runSql, runTxPool)
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), resolveTxBackendHandle)
import Haskavel.Jobs (
  BackoffPolicy (..),
  ClaimedJob (..),
  EnqueueOptions (..),
  JobDefinition (..),
  JobEnvelope (..),
  JobError (..),
  JobId (..),
  JobStatus (..),
  ReclaimSummary (..),
  WorkerOptions (..),
  WorkerRunSummary (..),
  claimNextJobPg,
  completeJobPg,
  defaultEnqueueOptions,
  emptyJobRegistry,
  enqueueJobTx,
  enqueueRawJobTx,
  mkWorkerId,
  parseJobIdInt64,
  reclaimExpiredLeasesPg,
  registerJob,
  renewJobLeasePg,
  runWorkerOnce,
 )
import Haskavel.Services (LogEntry (..))
import Haskavel.Test (
  SqliteTestConfig (..),
  SqliteTestTarget (..),
  TestDbConfig (..),
  TestDbEnv (..),
  TestHandles (..),
  assertFailedJobCount,
  assertJobCorrelationId,
  assertJobCount,
  assertJobEnqueued,
  assertJobStatus,
  assertMailCount,
  assertMailSentTo,
  defaultSqliteTestConfig,
  defaultTestDbConfig,
  expireJobLeaseForTest,
  fetchJobEnvelope,
  readCapturedLogs,
  runWorkerOnceForTest,
  withIsolatedDbTest,
  withSqliteTestDb,
 )
import Jobs.NotifyPostPublished (
  NotifyPostPublishedPayload (..),
  notifyPostPublishedJob,
  notifyPostPublishedJobType,
 )
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (PostRecord (..), PostRecordId)
import Support.MigrationHarness (
  CliResult (..),
  jsonArray,
  jsonAt,
  jsonInt,
  jsonText,
  runProcessCapture,
  stdoutJson,
 )
import System.Directory (doesFileExist, findExecutable, getCurrentDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (sigKILL, sigTERM, signalProcess)
import System.Process (
  CreateProcess (..),
  StdStream (..),
  createProcess,
  getPid,
  proc,
  waitForProcess,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

waitForFile :: FilePath -> Int -> IO Bool
waitForFile fp maxWaitMs = go 0
  where
    stepMs = 25
    go elapsed
      | elapsed >= maxWaitMs = pure False
      | otherwise = do
          exists <- doesFileExist fp
          if exists
            then pure True
            else do
              threadDelay (stepMs * 1000)
              go (elapsed + stepMs)

findStarterCli :: IO FilePath
findStarterCli = do
  mBin <- findExecutable "starter-cli"
  case mBin of
    Just p -> pure p
    Nothing -> fail "starter-cli executable not found on PATH"

s3DriverTestEnv :: [(String, String)]
s3DriverTestEnv =
  [ ("S3_ENDPOINT", "http://127.0.0.1:9000")
  , ("S3_REGION", "us-east-1")
  , ("S3_BUCKET", "haskavel-dev")
  , ("S3_ACCESS_KEY_ID", "minioadmin")
  , ("S3_SECRET_ACCESS_KEY", "minioadmin")
  ]

runStarterCliWithEnv :: [(String, String)] -> [String] -> IO CliResult
runStarterCliWithEnv overrides args = do
  bin <- findStarterCli
  here <- getCurrentDirectory
  runProcessCapture bin args (overrides <> s3DriverTestEnv) (Just here)

dbUrlEnvFor :: TestDbEnv -> [(String, String)]
dbUrlEnvFor tenv =
  [ ("APP_ENV", "test")
  , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl tenv.appEnv.config.databaseUrl)))
  ]
    <> s3DriverTestEnv

seedAuthorAndPost ::
  TestDbEnv ->
  Text ->
  Text ->
  Text ->
  Maybe UTCTime ->
  IO (AccountRecordId, PostRecordId)
seedAuthorAndPost tenv email slug statusTag mPubAt = do
  let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 100)
  res <- runTxPool tenv.dbPool $ do
    acctKey <-
      runSql $
        insert
          AccountRecord
            { accountRecordEmail = email
            , accountRecordDisplayName = "Queue Author"
            , accountRecordRoleTag = "author"
            , accountRecordPasswordHash = emptyPasswordHash
            , accountRecordEmailVerifiedAt = Just t0
            , accountRecordUpdatedAt = t0
            , accountRecordCreatedAt = t0
            }
    postKey <-
      runSql $
        insert
          PostRecord
            { postRecordAuthorId = acctKey
            , postRecordSlug = slug
            , postRecordTitle = "Durable Queue Announcement"
            , postRecordSubtitle = Just "PostgreSQL 16 SKIP LOCKED"
            , postRecordEditorId = Nothing
            , postRecordBody = "Body copy for queue notification test."
            , postRecordStatusTag = statusTag
            , postRecordScheduledFor = Nothing
            , postRecordPublishedAt = mPubAt
            , postRecordReviewerId = fmap (const acctKey) mPubAt
            , postRecordEmbargoDate = Nothing
            , postRecordWordBudget = 1200
            , postRecordVersion = 1
            , postRecordUpdatedAt = t0
            }
    pure (Right (acctKey, postKey) :: Either Text (AccountRecordId, PostRecordId))
  either (fail . T.unpack) pure res

spec :: Spec
spec = do
  describe "Feature.QueueWorkerSpec (SQLite & CLI JQ-14, JQ-16)" $ do
    it "JQ-14: SQLite starter-cli queue:work fails closed with dialect guard error and exit 1" $ do
      baseCfg <- defaultSqliteTestConfig
      let fileCfg = baseCfg {sqliteTarget = SqliteTempFile}
      withSqliteTestDb fileCfg $ \tenv -> do
        -- Enqueue succeeds on SQLite and Haskavel.Test.Jobs helpers inspect the row cleanly
        enqRes <-
          runTxPool tenv.dbPool $
            enqueueJobTx
              notifyPostPublishedJob
              (defaultEnqueueOptions {enqCorrelationId = Just "req_sqlite_jq14"})
              (NotifyPostPublishedPayload (PostId 1) 1 "email")
        jid <- either (fail . show) pure enqRes
        assertJobEnqueued tenv.dbPool "default" notifyPostPublishedJobType
        assertJobCount tenv.dbPool (Just "default") 1
        assertJobStatus tenv.dbPool jid JobQueued
        assertJobCorrelationId tenv.dbPool jid "req_sqlite_jq14"

        let envOverrides =
              [ ("APP_ENV", "test")
              , ("DB_CONNECTION", "sqlite")
              , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl tenv.appEnv.config.databaseUrl)))
              ]
        res <- runStarterCliWithEnv envOverrides ["queue:work", "--once", "--json"]
        res.exitCode `shouldBe` ExitFailure 1
        val <- stdoutJson res
        jsonInt ["schemaVersion"] val `shouldBe` Just 1
        jsonText ["error"] val `shouldBe` Just "PostgresOnlyOperationInSqlite"

    it "JQ-16: starter-cli list --json exposes queue:work, queue:failed, and queue:retry" $ do
      res <- runStarterCliWithEnv [("APP_ENV", "test")] ["list", "--json"]
      res.exitCode `shouldBe` ExitSuccess
      val <- stdoutJson res
      jsonInt ["schemaVersion"] val `shouldBe` Just 1
      let names = [n | entry <- jsonArray ["commands"] val, Just n <- [jsonText ["name"] entry]]
      forM_ ["queue:work", "queue:failed", "queue:retry"] $ \cmdName ->
        names `shouldSatisfy` (cmdName `elem`)

  describe "Postgres Feature.QueueWorkerSpec (JQ-04..JQ-13, JQ-15)" $ do
    it
      "JQ-04 & JQ-05: commits domain + job atomically, rolls back on Left/exception, and deduplicates idempotency_key"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 200)
          -- 1. Rollback on Left leaves 0 accounts and 0 jobs
          rbLeft <- runTxPool tenv.dbPool $ do
            _ <-
              runSql $
                insert
                  AccountRecord
                    { accountRecordEmail = "rollback-left@example.test"
                    , accountRecordDisplayName = "RB Left"
                    , accountRecordRoleTag = "author"
                    , accountRecordPasswordHash = emptyPasswordHash
                    , accountRecordEmailVerifiedAt = Just t0
                    , accountRecordUpdatedAt = t0
                    , accountRecordCreatedAt = t0
                    }
            _ <-
              enqueueJobTx
                notifyPostPublishedJob
                (defaultEnqueueOptions {enqCorrelationId = Just "req_rb_left"})
                (NotifyPostPublishedPayload (PostId 1) 1 "email")
            pure (Left ("rollback" :: Text) :: Either Text ())
          rbLeft `shouldBe` Left "rollback"
          assertJobCount tenv.dbPool Nothing 0

          -- 2. Rollback on exception leaves 0 jobs
          rbEx <- try @SomeException $ runTxPool tenv.dbPool $ do
            _ <-
              enqueueJobTx
                notifyPostPublishedJob
                (defaultEnqueueOptions {enqCorrelationId = Just "req_rb_ex"})
                (NotifyPostPublishedPayload (PostId 2) 1 "email")
            runSql (rawExecute "SELECT 1 / 0" [])
            pure (Right () :: Either Text ())
          rbEx `shouldSatisfy` isLeft
          assertJobCount tenv.dbPool Nothing 0

          -- 3. Commit persists correlation_id and timeout_seconds, and deduplicates idempotency_key
          let opts =
                defaultEnqueueOptions
                  { enqIdempotencyKey = Just "pg-idem-jq05"
                  , enqCorrelationId = Just "req_pg_jq04"
                  , enqTimeoutSeconds = Just 42
                  }
          r1 <-
            runTxPool
              tenv.dbPool
              (enqueueJobTx notifyPostPublishedJob opts (NotifyPostPublishedPayload (PostId 7) 1 "email"))
          r2 <-
            runTxPool
              tenv.dbPool
              (enqueueJobTx notifyPostPublishedJob opts (NotifyPostPublishedPayload (PostId 7) 1 "email"))
          j1 <- either (fail . show) pure r1
          j2 <- either (fail . show) pure r2
          j2 `shouldBe` j1
          assertJobCount tenv.dbPool (Just "default") 1
          assertJobCorrelationId tenv.dbPool j1 "req_pg_jq04"
          mEnv <- fetchJobEnvelope tenv.dbPool j1
          fmap (.jobEnvTimeoutSeconds) mEnv `shouldBe` Just 42

    it "JQ-06: executes 40 queued jobs strictly once across 4 concurrent SKIP LOCKED workers" $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 10}
      withIsolatedDbTest cfg $ \tenv -> do
        executedVar <- newTVarIO ([] :: [Int64])
        let countJobDef :: JobDefinition Int64
            countJobDef =
              JobDefinition
                { jobTypeName = "test.concurrent_counter"
                , jobPayloadVersion = 1
                , jobDefaultQueue = "default"
                , jobDefaultMaxAttempts = 3
                , jobDefaultTimeout = 30
                , jobEncodePayload = \n -> object ["item" .= n]
                , jobDecodePayload = \ver val ->
                    if ver /= 1
                      then Left (JobUnsupportedPayloadVersion "test.concurrent_counter" ver [1])
                      else
                        either (Left . JobDecodeError 1 . T.pack) Right (parseEither (withObject "Item" (.: "item")) val)
                , jobHandler = \_ n -> liftIO $ do
                    threadDelay 10000
                    atomically (modifyTVar' executedVar (n :))
                }
        reg <- either (fail . show) pure (registerJob countJobDef emptyJobRegistry)
        forM_ ([1 .. 40] :: [Int64]) $ \n -> do
          res <- runTxPool tenv.dbPool (enqueueJobTx countJobDef defaultEnqueueOptions n)
          void (either (fail . show) pure res)
        summaries <- forConcurrently ([1 .. 4] :: [Int]) $ \_ -> do
          wid <- mkWorkerId
          let opts =
                WorkerOptions
                  { woQueues = ["default"]
                  , woConcurrency = 2
                  , woPollIntervalMs = 50
                  , woLeaseSeconds = 30
                  , woHeartbeatSeconds = 5
                  , woDrainTimeout = 5
                  , woBackoffPolicy = BackoffPolicy 1 5 0.0
                  , woWorkerId = wid
                  }
          runWorkerOnce tenv.appEnv reg opts
        sum (map (.wrsSucceeded) summaries) `shouldBe` 40
        executed <- readTVarIO executedVar
        sort executed `shouldBe` [1 .. 40]
        completedCnt <- countJobsByStatusSafe tenv JobCompleted
        completedCnt `shouldBe` 40

    it "JQ-07 & JQ-08: reclaims expired lease with fencing, and quarantines exhausted expired leases" $ do
      cfg <- defaultTestDbConfig
      withIsolatedDbTest cfg $ \tenv -> do
        -- JQ-07: Claim as Worker A, expire lease, reclaim as Worker B, verify Worker A is fenced out
        let noopJob :: JobDefinition Int64
            noopJob =
              JobDefinition
                { jobTypeName = "test.lease_takeover"
                , jobPayloadVersion = 1
                , jobDefaultQueue = "default"
                , jobDefaultMaxAttempts = 3
                , jobDefaultTimeout = 30
                , jobEncodePayload = \n -> object ["n" .= n]
                , jobDecodePayload = \ver val ->
                    if ver /= 1
                      then Left (JobUnsupportedPayloadVersion "test.lease_takeover" ver [1])
                      else either (Left . JobDecodeError 1 . T.pack) Right (parseEither (withObject "N" (.: "n")) val)
                , jobHandler = \_ _ -> pure ()
                }
        reg <- either (fail . show) pure (registerJob noopJob emptyJobRegistry)
        jid <-
          runTxPool tenv.dbPool (enqueueJobTx noopJob (defaultEnqueueOptions {enqMaxAttempts = Just 3}) 1)
            >>= either (fail . show) pure
        mClaimedA <- claimNextJobPg tenv.dbPool ["default"] "worker-a" 60
        claimedA <- maybe (fail "Expected Worker A to claim job") pure mClaimedA
        claimedA.cjId `shouldBe` jid
        claimedA.cjAttempts `shouldBe` 1

        expireJobLeaseForTest tenv.dbPool jid
        summaryB <- runWorkerOnceForTest tenv.appEnv reg ["default"]
        summaryB.wrsSucceeded `shouldBe` 1

        mEnv <- fetchJobEnvelope tenv.dbPool jid
        fmap (.jobEnvStatus) mEnv `shouldBe` Just JobCompleted
        fmap (.jobEnvAttempts) mEnv `shouldBe` Just 2

        renewJobLeasePg tenv.dbPool jid "worker-a" 60 >>= (`shouldBe` False)
        completeJobPg tenv.dbPool jid "worker-a" >>= (`shouldBe` False)

        -- JQ-08: Expired locked row with attempts == max_attempts quarantines to failed without extra execution
        jidExhausted <-
          runTxPool tenv.dbPool (enqueueJobTx noopJob (defaultEnqueueOptions {enqMaxAttempts = Just 1}) 2)
            >>= either (fail . show) pure
        mClaimedEx <- claimNextJobPg tenv.dbPool ["default"] "worker-dead" 60
        isJust mClaimedEx `shouldBe` True
        expireJobLeaseForTest tenv.dbPool jidExhausted
        reclaimRes <- reclaimExpiredLeasesPg tenv.dbPool ["default"]
        reclaimRes.rsQuarantinedExpiredCount `shouldBe` 1
        reclaimRes.rsQuarantinedJobIds `shouldBe` [jidExhausted]
        assertJobStatus tenv.dbPool jidExhausted JobFailed
        mFailEnv <- fetchJobEnvelope tenv.dbPool jidExhausted
        case mFailEnv >>= (.jobEnvLastError) of
          Just (Object obj) -> KM.lookup "kind" obj `shouldBe` Just (String "lease_expired_exhausted")
          other -> expectationFailure ("Expected lease_expired_exhausted last_error, got: " <> show other)
        claimNextJobPg tenv.dbPool ["default"] "worker-c" 60 >>= (`shouldBe` Nothing)

    it "JQ-09: recovers a mid-job SIGKILL subprocess crash after lease expiry with 0 lost jobs" $ do
      cfg <- defaultTestDbConfig
      withIsolatedDbTest cfg $ \tenv ->
        withSystemTempDirectory "lh-jq09-sigkill" $ \tmpDir -> do
          let readyPath = tmpDir </> "job.ready"
              payload =
                object
                  [ "attempt1SleepMs" .= (6000 :: Int)
                  , "readyFile" .= readyPath
                  , "sleepMs" .= (20 :: Int)
                  ]
          jid <-
            runTxPool
              tenv.dbPool
              ( enqueueRawJobTx
                  "default"
                  "test.sleep_drill"
                  1
                  payload
                  (defaultEnqueueOptions {enqMaxAttempts = Just 3})
                  3
                  30
              )
              >>= either (fail . show) pure
          bin <- findStarterCli
          here <- getCurrentDirectory
          baseEnv <- getEnvironment
          let overrides = dbUrlEnvFor tenv
              dropped = ["HASKAVEL_ENV_FILE"] <> map fst overrides
              childEnv = overrides <> [kv | kv@(k, _) <- baseEnv, k `notElem` dropped]
          (_, mOut, mErr, ph) <-
            createProcess
              ( proc
                  bin
                  [ "queue:work"
                  , "--queue"
                  , "default"
                  , "--concurrency"
                  , "1"
                  , "--lease-seconds"
                  , "2"
                  , "--poll-ms"
                  , "50"
                  ]
              )
                { env = Just childEnv
                , cwd = Just here
                , std_in = NoStream
                , std_out = CreatePipe
                , std_err = CreatePipe
                }
          ready <- waitForFile readyPath 10000
          ready `shouldBe` True
          mPid <- getPid ph
          pid <- maybe (fail "Expected child PID for SIGKILL") pure mPid
          signalProcess sigKILL pid
          _ <- waitForProcess ph
          forM_ mOut BS.hGetContents
          forM_ mErr BS.hGetContents

          -- Row remains locked after abrupt SIGKILL
          mLocked <- fetchJobEnvelope tenv.dbPool jid
          fmap (.jobEnvStatus) mLocked `shouldBe` Just JobLocked
          fmap (.jobEnvAttempts) mLocked `shouldBe` Just 1

          -- Wait past the 2s lease expiry, then run surviving worker
          threadDelay 2400000
          survivor <-
            runStarterCliWithEnv
              (dbUrlEnvFor tenv)
              ["queue:work", "--queue", "default", "--once", "--json"]
          survivor.exitCode `shouldBe` ExitSuccess
          val <- stdoutJson survivor
          jsonInt ["succeeded"] val `shouldBe` Just 1

          mDone <- fetchJobEnvelope tenv.dbPool jid
          fmap (.jobEnvStatus) mDone `shouldBe` Just JobCompleted
          fmap (.jobEnvAttempts) mDone `shouldBe` Just 2

    it "JQ-10: renews lease via heartbeat for a 3.5s job under 2s lease without peer takeover" $ do
      baseCfg <- defaultTestDbConfig
      let cfg = baseCfg {maxConnections = 8}
      withIsolatedDbTest cfg $ \tenv -> do
        runsVar <- newTVarIO (0 :: Int)
        let longJob :: JobDefinition Int64
            longJob =
              JobDefinition
                { jobTypeName = "test.long_heartbeat"
                , jobPayloadVersion = 1
                , jobDefaultQueue = "default"
                , jobDefaultMaxAttempts = 3
                , jobDefaultTimeout = 20
                , jobEncodePayload = \n -> object ["n" .= n]
                , jobDecodePayload = \ver val ->
                    if ver /= 1
                      then Left (JobUnsupportedPayloadVersion "test.long_heartbeat" ver [1])
                      else either (Left . JobDecodeError 1 . T.pack) Right (parseEither (withObject "N" (.: "n")) val)
                , jobHandler = \_ _ -> liftIO $ do
                    atomically (modifyTVar' runsVar (+ 1))
                    threadDelay 3500000
                }
        reg <- either (fail . show) pure (registerJob longJob emptyJobRegistry)
        jid <-
          runTxPool tenv.dbPool (enqueueJobTx longJob defaultEnqueueOptions 1)
            >>= either (fail . show) pure
        wid1 <- mkWorkerId
        let opts1 =
              WorkerOptions
                { woQueues = ["default"]
                , woConcurrency = 1
                , woPollIntervalMs = 50
                , woLeaseSeconds = 2
                , woHeartbeatSeconds = 0.5
                , woDrainTimeout = 5
                , woBackoffPolicy = BackoffPolicy 1 5 0.0
                , woWorkerId = wid1
                }
        -- Run Worker 1 while a peer poller continuously tries to steal and observes lease_expires_at advancing
        w1Async <- async (runWorkerOnce tenv.appEnv reg opts1)
        threadDelay 300000
        lease0 <- fmap (.jobEnvLeaseExpiresAt) <$> fetchJobEnvelope tenv.dbPool jid
        peerStolenVar <- newTVarIO False
        peerAsync <- async $
          replicateM_ 12 $ do
            mStolen <- claimNextJobPg tenv.dbPool ["default"] "peer-stealer" 10
            case mStolen of
              Just _ -> atomically (modifyTVar' peerStolenVar (const True))
              Nothing -> pure ()
            threadDelay 250000
        threadDelay 1200000
        lease1 <- fmap (.jobEnvLeaseExpiresAt) <$> fetchJobEnvelope tenv.dbPool jid
        summary1 <- wait w1Async
        wait peerAsync
        cancel peerAsync

        case (lease0, lease1) of
          (Just (Just tA), Just (Just tB)) -> tB `shouldSatisfy` (> tA)
          other -> expectationFailure ("Expected monotonic lease_expires_at, got: " <> show other)
        readTVarIO peerStolenVar >>= (`shouldBe` False)
        readTVarIO runsVar >>= (`shouldBe` 1)
        summary1.wrsSucceeded `shouldBe` 1
        mDone <- fetchJobEnvelope tenv.dbPool jid
        fmap (.jobEnvStatus) mDone `shouldBe` Just JobCompleted
        fmap (.jobEnvAttempts) mDone `shouldBe` Just 1

    it
      "JQ-11: quarantines exhausted transient failures and recovers via CLI queue:failed and queue:retry"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          shouldFailVar <- newTVarIO True
          let flakyJob :: JobDefinition Int64
              flakyJob =
                JobDefinition
                  { jobTypeName = "test.flaky_job"
                  , jobPayloadVersion = 1
                  , jobDefaultQueue = "default"
                  , jobDefaultMaxAttempts = 2
                  , jobDefaultTimeout = 30
                  , jobEncodePayload = \n -> object ["n" .= n]
                  , jobDecodePayload = \ver val ->
                      if ver /= 1
                        then Left (JobUnsupportedPayloadVersion "test.flaky_job" ver [1])
                        else either (Left . JobDecodeError 1 . T.pack) Right (parseEither (withObject "N" (.: "n")) val)
                  , jobHandler = \_ _ -> do
                      failing <- liftIO (readTVarIO shouldFailVar)
                      when failing (liftIO (throwIO (JobTransientError "downstream 503")))
                  }
          reg <- either (fail . show) pure (registerJob flakyJob emptyJobRegistry)
          jid1 <-
            runTxPool
              tenv.dbPool
              ( enqueueJobTx
                  flakyJob
                  (defaultEnqueueOptions {enqMaxAttempts = Just 2, enqCorrelationId = Just "req_poison_1"})
                  1
              )
              >>= either (fail . show) pure

          -- Attempt 1 fails transiently -> status = retry
          s1 <- runWorkerOnceForTest tenv.appEnv reg ["default"]
          s1.wrsRetried `shouldBe` 1
          assertJobStatus tenv.dbPool jid1 JobRetry

          -- Make retry due immediately and run attempt 2 -> quarantined to failed
          makeJobDueNow tenv jid1
          s2 <- runWorkerOnceForTest tenv.appEnv reg ["default"]
          s2.wrsFailed `shouldBe` 1
          assertJobStatus tenv.dbPool jid1 JobFailed
          assertFailedJobCount tenv.dbPool (Just "default") 1

          -- CLI queue:failed --json lists the quarantined job with lastError JSONB
          failedRes <-
            runStarterCliWithEnv (dbUrlEnvFor tenv) ["queue:failed", "--queue", "default", "--json"]
          failedRes.exitCode `shouldBe` ExitSuccess
          failedJson <- stdoutJson failedRes
          jsonInt ["schemaVersion"] failedJson `shouldBe` Just 1
          case jsonArray ["failedJobs"] failedJson of
            [failedEntry] -> do
              jsonText ["id"] failedEntry `shouldBe` Just jid1.unJobId
              jsonText ["lastError", "kind"] failedEntry `shouldBe` Just "transient"
            other -> expectationFailure ("Expected exactly 1 failed job, got: " <> show other)

          -- Missing job ID returns exit 1 with JobNotFound
          missRes <- runStarterCliWithEnv (dbUrlEnvFor tenv) ["queue:retry", "999999", "--json"]
          missRes.exitCode `shouldBe` ExitFailure 1
          missJson <- stdoutJson missRes
          jsonText ["error"] missJson `shouldBe` Just "JobNotFound"

          -- CLI queue:retry <id> --json resets status='queued' and attempts=0
          retryRes <- runStarterCliWithEnv (dbUrlEnvFor tenv) ["queue:retry", T.unpack jid1.unJobId, "--json"]
          retryRes.exitCode `shouldBe` ExitSuccess
          retryJson <- stdoutJson retryRes
          jsonInt ["retriedCount"] retryJson `shouldBe` Just 1
          jsonArray ["jobIds"] retryJson `shouldBe` [String jid1.unJobId]

          -- Fix downstream condition and run worker -> completes with attempts == 1
          atomically (modifyTVar' shouldFailVar (const False))
          s3 <- runWorkerOnceForTest tenv.appEnv reg ["default"]
          s3.wrsSucceeded `shouldBe` 1
          mRecovered <- fetchJobEnvelope tenv.dbPool jid1
          fmap (.jobEnvStatus) mRecovered `shouldBe` Just JobCompleted
          fmap (.jobEnvAttempts) mRecovered `shouldBe` Just 1

          -- Verify queue:retry --all re-queues multiple failed jobs
          atomically (modifyTVar' shouldFailVar (const True))
          jidA <-
            runTxPool tenv.dbPool (enqueueJobTx flakyJob (defaultEnqueueOptions {enqMaxAttempts = Just 1}) 10)
              >>= either (fail . show) pure
          jidB <-
            runTxPool tenv.dbPool (enqueueJobTx flakyJob (defaultEnqueueOptions {enqMaxAttempts = Just 1}) 11)
              >>= either (fail . show) pure
          void (runWorkerOnceForTest tenv.appEnv reg ["default"])
          assertFailedJobCount tenv.dbPool Nothing 2
          retryAllRes <- runStarterCliWithEnv (dbUrlEnvFor tenv) ["queue:retry", "--all", "--json"]
          retryAllRes.exitCode `shouldBe` ExitSuccess
          retryAllJson <- stdoutJson retryAllRes
          jsonInt ["retriedCount"] retryAllJson `shouldBe` Just 2
          assertJobStatus tenv.dbPool jidA JobQueued
          assertJobStatus tenv.dbPool jidB JobQueued

    it
      "JQ-12: upcasts v1 NotifyPostPublished to v2 while quarantining v99 and malformed payloads in 1 attempt"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          let pubAt = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 300)
          (acctKey, postKey) <-
            seedAuthorAndPost tenv "v1-author@example.test" "v1-upcast-post" "Published" (Just pubAt)
          let v1Payload =
                object
                  [ "postId" .= fromSqlKey postKey
                  , "recipientAccountId" .= fromSqlKey acctKey
                  ]
          jidV1 <-
            runTxPool
              tenv.dbPool
              (enqueueRawJobTx "default" notifyPostPublishedJobType 1 v1Payload defaultEnqueueOptions 5 60)
              >>= either (fail . show) pure
          jidV99 <-
            runTxPool
              tenv.dbPool
              (enqueueRawJobTx "default" notifyPostPublishedJobType 99 v1Payload defaultEnqueueOptions 5 60)
              >>= either (fail . show) pure
          jidBad <-
            runTxPool
              tenv.dbPool
              ( enqueueRawJobTx
                  "default"
                  notifyPostPublishedJobType
                  2
                  (object ["unexpected" .= True])
                  defaultEnqueueOptions
                  5
                  60
              )
              >>= either (fail . show) pure

          summary <- runWorkerOnceForTest tenv.appEnv starterJobRegistry ["default", "mail"]
          summary.wrsFailed `shouldBe` 2
          -- v1 upcast succeeded AND chained mail.send succeeded
          summary.wrsSucceeded `shouldBe` 2
          assertJobStatus tenv.dbPool jidV1 JobCompleted
          assertMailCount 1 tenv.testHandles.capturingMailer

          -- Both v99 and malformed JSON quarantined in 1 attempt with zero retries
          forM_ [jidV99, jidBad] $ \badId -> do
            mEnv <- fetchJobEnvelope tenv.dbPool badId
            fmap (.jobEnvStatus) mEnv `shouldBe` Just JobFailed
            fmap (.jobEnvAttempts) mEnv `shouldBe` Just 1

    it
      "JQ-13: chains NotifyPostPublished -> mail.send outside TxM with correlation_id -> job_id logs and skips unpublished/deleted posts"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv -> do
          let pubAt = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 400)
          (acctKey, pubPostKey) <-
            seedAuthorAndPost tenv "pub-reader@example.test" "jq13-published" "Published" (Just pubAt)
          (_, draftPostKey) <-
            seedAuthorAndPost tenv "draft-reader@example.test" "jq13-draft" "Draft" Nothing

          jidPub <-
            runTxPool tenv.dbPool $
              enqueueJobTx
                notifyPostPublishedJob
                (defaultEnqueueOptions {enqCorrelationId = Just "req_corr_jq13"})
                (NotifyPostPublishedPayload (PostId (fromSqlKey pubPostKey)) (fromSqlKey acctKey) "email")
          jidPub' <- either (fail . show) pure jidPub

          jidDraft <-
            runTxPool tenv.dbPool $
              enqueueJobTx
                notifyPostPublishedJob
                (defaultEnqueueOptions {enqCorrelationId = Just "req_corr_draft"})
                (NotifyPostPublishedPayload (PostId (fromSqlKey draftPostKey)) (fromSqlKey acctKey) "email")
          jidDraft' <- either (fail . show) pure jidDraft

          jidDeleted <-
            runTxPool tenv.dbPool $
              enqueueJobTx
                notifyPostPublishedJob
                (defaultEnqueueOptions {enqCorrelationId = Just "req_corr_deleted"})
                (NotifyPostPublishedPayload (PostId 987654) (fromSqlKey acctKey) "email")
          jidDeleted' <- either (fail . show) pure jidDeleted

          summary <- runWorkerOnceForTest tenv.appEnv starterJobRegistry ["default", "mail"]
          -- 3 NotifyPostPublished jobs + 1 chained mail.send job = 4 succeeded
          summary.wrsSucceeded `shouldBe` 4
          summary.wrsFailed `shouldBe` 0
          assertJobStatus tenv.dbPool jidPub' JobCompleted
          assertJobStatus tenv.dbPool jidDraft' JobCompleted
          assertJobStatus tenv.dbPool jidDeleted' JobCompleted

          -- Exactly 1 email delivered (only for the Published post; Draft & deleted skipped cleanly)
          assertMailCount 1 tenv.testHandles.capturingMailer
          void (assertMailSentTo "pub-reader@example.test" tenv.testHandles.capturingMailer)

          -- Verify correlation_id -> job_id log entries for BOTH NotifyPostPublished and chained mail.send
          logs <- readCapturedLogs tenv.testHandles.capturingLogger
          let corrLogs = filter (\e -> e.logRequestId == Just "req_corr_jq13") logs
              jobTypesLogged =
                [ jt
                | e <- corrLogs
                , e.logMessage == "job.completed"
                , Just (String jt) <- [Map.lookup "jobType" e.logFields]
                ]
              jobIdsLogged =
                [ jidTxt
                | e <- corrLogs
                , e.logMessage == "job.completed"
                , Just (String jidTxt) <- [Map.lookup "jobId" e.logFields]
                ]
          jobTypesLogged `shouldSatisfy` (notifyPostPublishedJobType `elem`)
          jobTypesLogged `shouldSatisfy` ("mail.send" `elem`)
          length jobIdsLogged `shouldBe` 2
          let skipReasons =
                [ r
                | e <- logs
                , e.logMessage == "job.notify_post_published.skipped"
                , Just (String r) <- [Map.lookup "reason" e.logFields]
                ]
          skipReasons `shouldSatisfy` ("post_not_published" `elem`)
          skipReasons `shouldSatisfy` ("post_deleted" `elem`)

    it
      "JQ-15: finishes active job on SIGTERM, leaves pending job unclaimed, and exits 0 with drainedCleanly=true"
      $ do
        cfg <- defaultTestDbConfig
        withIsolatedDbTest cfg $ \tenv ->
          withSystemTempDirectory "lh-jq15-sigterm" $ \tmpDir -> do
            let ready1 = tmpDir </> "job1.ready"
                p1 = object ["readyFile" .= ready1, "sleepMs" .= (800 :: Int)]
                p2 = object ["readyFile" .= Null, "sleepMs" .= (800 :: Int)]
            jid1 <-
              runTxPool tenv.dbPool (enqueueRawJobTx "default" "test.sleep_drill" 1 p1 defaultEnqueueOptions 3 30)
                >>= either (fail . show) pure
            jid2 <-
              runTxPool tenv.dbPool (enqueueRawJobTx "default" "test.sleep_drill" 1 p2 defaultEnqueueOptions 3 30)
                >>= either (fail . show) pure

            bin <- findStarterCli
            here <- getCurrentDirectory
            baseEnv <- getEnvironment
            let overrides = dbUrlEnvFor tenv
                dropped = ["HASKAVEL_ENV_FILE"] <> map fst overrides
                childEnv = overrides <> [kv | kv@(k, _) <- baseEnv, k `notElem` dropped]
            (_, mOut, mErr, ph) <-
              createProcess
                ( proc
                    bin
                    [ "queue:work"
                    , "--queue"
                    , "default"
                    , "--concurrency"
                    , "1"
                    , "--drain-seconds"
                    , "5"
                    , "--poll-ms"
                    , "50"
                    , "--json"
                    ]
                )
                  { env = Just childEnv
                  , cwd = Just here
                  , std_in = NoStream
                  , std_out = CreatePipe
                  , std_err = CreatePipe
                  }
            (outPipe, errPipe) <-
              case (mOut, mErr) of
                (Just o, Just e) -> pure (o, e)
                _ -> fail "Missing child stdout/stderr pipes"
            drainReader <- async (concurrently (BS.hGetContents outPipe) (BS.hGetContents errPipe))
            ready <- waitForFile ready1 10000
            ready `shouldBe` True
            mPid <- getPid ph
            pid <- maybe (fail "Expected child PID for SIGTERM") pure mPid
            signalProcess sigTERM pid
            rc <- waitForProcess ph
            (outBytes, errBytes) <- wait drainReader

            rc `shouldBe` ExitSuccess
            val <- stdoutJson (CliResult rc outBytes errBytes)
            jsonInt ["schemaVersion"] val `shouldBe` Just 1
            jsonAt ["drainedCleanly"] val `shouldBe` Just (Bool True)
            jsonInt ["processed"] val `shouldBe` Just 1
            jsonInt ["succeeded"] val `shouldBe` Just 1
            assertJobStatus tenv.dbPool jid1 JobCompleted
            assertJobStatus tenv.dbPool jid2 JobQueued
  where
    isLeft (Left _) = True
    isLeft (Right _) = False

    when True act = act
    when False _ = pure ()

    countJobsByStatusSafe tenv st =
      withResource tenv.dbPool $ \backend -> do
        handle <- resolveTxBackendHandle backend
        case handle of
          TxPostgres conn -> do
            let stTxt :: Text
                stTxt = case st of
                  JobQueued -> "queued"
                  JobRetry -> "retry"
                  JobLocked -> "locked"
                  JobCompleted -> "completed"
                  JobFailed -> "failed"
            [Only n] <-
              PG.query conn "SELECT count(*)::int FROM job_queue WHERE status = ?" (Only stTxt) :: IO [Only Int]
            pure n
          TxSqlite -> fail "Expected PostgreSQL pool"

    makeJobDueNow tenv jid = do
      rowId <- either throwIO pure (parseJobIdInt64 jid)
      withResource tenv.dbPool $ \backend -> do
        handle <- resolveTxBackendHandle backend
        case handle of
          TxPostgres conn ->
            void
              ( PG.execute
                  conn
                  "UPDATE job_queue SET run_at = now() - interval '1 second' WHERE id = ?"
                  (Only rowId)
              )
          TxSqlite -> fail "Expected PostgreSQL pool"
