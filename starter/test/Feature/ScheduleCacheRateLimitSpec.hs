module Feature.ScheduleCacheRateLimitSpec (spec) where

import Application (mkStarterWaiApp)
import Control.Concurrent (
  newEmptyMVar,
  putMVar,
  takeMVar,
  threadDelay,
 )
import Control.Concurrent.Async (async, concurrently, forConcurrently, wait)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Pool (destroyAllResources, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist.Postgresql (Single (..), SqlPersistT, createPostgresqlPool, rawSql)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Auth.Throttle (LoginThrottle (..))
import Haskavel.Cache (
  CacheBackendScope (..),
  CacheKey,
  CacheStore (..),
  mkCacheKey,
  postgresCacheStore,
 )
import Haskavel.Config (
  CoreConfig (..),
  RateLimitConfig (..),
 )
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Core.App (AppEnv (..), rememberCached, runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Data.Tx (extractSimpleConn)
import Haskavel.Jobs (JobEnvelope (..), JobId (..))
import Haskavel.RateLimit (
  RateLimitDecision (..),
  RateLimitRule (..),
  RateLimiter (..),
  postgresRateLimiter,
 )
import Haskavel.Schedule (
  CronExpr,
  OverlapPolicy (..),
  ScheduleExecutionMode (..),
  ScheduleRunOutcome (..),
  ScheduleRunStatus (..),
  ScheduleTickSummary (..),
  ScheduledTask (..),
  emptyScheduleRegistry,
  parseCronExpr,
  registerScheduledTask,
  runDueTasksOnce,
  schedulerLeadershipLockClassId,
  schedulerOverlapLockClassId,
 )
import Haskavel.Test (
  SqliteTestConfig (..),
  SqliteTestTarget (..),
  TestDbConfig (..),
  TestDbEnv (..),
  TestHandles (..),
  advanceFakeClock,
  assertJobCount,
  defaultSqliteTestConfig,
  defaultTestDbConfig,
  fakeClockCapability,
  fetchJobEnvelope,
  setFakeClockTime,
  withIsolatedDbTest,
  withSqliteTestDb,
 )
import Haskavel.Web.Session (SessionStore (..))
import Network.HTTP.Types (status200, status429)
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import Schedule.Tasks (dailyDigestJobType, starterScheduleRegistry)
import Support.MigrationHarness (
  CliResult (..),
  jsonArray,
  jsonAt,
  jsonInt,
  jsonText,
  runHaskavelDelegated,
  runProcessCapture,
  stdoutJson,
 )
import System.Directory (findExecutable, getCurrentDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Posix.Signals (sigTERM, signalProcess)
import System.Process (
  CreateProcess (..),
  StdStream (..),
  createProcess,
  getPid,
  proc,
  waitForProcess,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mustCron :: Text -> IO CronExpr
mustCron raw =
  case parseCronExpr raw of
    Right c -> pure c
    Left err -> fail ("Invalid test cron " <> T.unpack raw <> ": " <> show err)

mustKey :: Text -> IO CacheKey
mustKey raw =
  case mkCacheKey raw of
    Right k -> pure k
    Left err -> fail ("Invalid test cache key " <> T.unpack raw <> ": " <> show err)

mkUtc :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
mkUtc y m d hh mm ss =
  UTCTime (fromGregorian y m d) (secondsToDiffTime (fromIntegral (hh * 3600 + mm * 60 + ss)))

s3DriverTestEnv :: [(String, String)]
s3DriverTestEnv =
  [ ("S3_ENDPOINT", "http://127.0.0.1:9000")
  , ("S3_REGION", "us-east-1")
  , ("S3_BUCKET", "haskavel-dev")
  , ("S3_ACCESS_KEY_ID", "minioadmin")
  , ("S3_SECRET_ACCESS_KEY", "minioadmin")
  ]

findStarterCli :: IO FilePath
findStarterCli = do
  mBin <- findExecutable "starter-cli"
  case mBin of
    Just p -> pure p
    Nothing -> fail "starter-cli executable not found on PATH"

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

spec :: Spec
spec = do
  describe
    "Feature.ScheduleCacheRateLimitSpec (SQLite, Middleware & CLI SC-05, RL-03..RL-04, CL-01..CL-04)"
    $ do
      it
        "SC-05 & CL-01..CL-03 (SQLite): fails closed on distributed schedule commands, supports --local in Test, rejects --local in Production, and runs cache/rate-limit on SQLite"
        $ do
          baseCfg <- defaultSqliteTestConfig
          let fileCfg = baseCfg {sqliteTarget = SqliteTempFile}
          withSqliteTestDb fileCfg $ \tenv -> do
            -- Companion 0009 cache & rate-limit tables work cleanly on SQLite in dev/test
            let clk = fakeClockCapability tenv.testHandles.fakeClock
                sqlCache = postgresCacheStore tenv.dbPool clk
                sqlRl = postgresRateLimiter tenv.dbPool clk
            k <- mustKey "sqlite:cache:probe"
            sqlCache.cachePut k (object ["ok" .= True]) 30
            sqlCache.cacheGet k >>= (`shouldBe` Just (object ["ok" .= True]))
            advanceFakeClock tenv.testHandles.fakeClock 31
            sqlCache.cacheGet k >>= (`shouldBe` Nothing)
            sqlCache.cachePruneExpired >>= (`shouldBe` 1)

            let rlRule =
                  RateLimitRule
                    { ruleName = "sqlite-api"
                    , ruleMaxRequests = 2
                    , ruleWindowSeconds = 60
                    , ruleMatcher = const True
                    , ruleKeyExtractor = const (pure "ip:127.0.0.1")
                    }
            sqlRl.checkAndIncrementRateLimit rlRule "ip:127.0.0.1" >>= (`shouldBe` RateLimitAllowed 1 60)
            sqlRl.checkAndIncrementRateLimit rlRule "ip:127.0.0.1" >>= (`shouldBe` RateLimitAllowed 0 60)
            sqlRl.checkAndIncrementRateLimit rlRule "ip:127.0.0.1" >>= (`shouldBe` RateLimitExceeded 60)

            let sqliteEnv =
                  [ ("APP_ENV", "test")
                  , ("DB_CONNECTION", "sqlite")
                  , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl tenv.appEnv.config.databaseUrl)))
                  ]
            -- CL-01: schedule:list --json lists all 4 starter tasks
            listRes <- runStarterCliWithEnv sqliteEnv ["schedule:list", "--json"]
            listRes.exitCode `shouldBe` ExitSuccess
            listJson <- stdoutJson listRes
            jsonInt ["schemaVersion"] listJson `shouldBe` Just 1
            let taskNames = [n | item <- jsonArray ["tasks"] listJson, Just n <- [jsonText ["name"] item]]
            taskNames
              `shouldBe` [ "maintenance.prune-expired-sessions"
                         , "maintenance.prune-login-attempts"
                         , "maintenance.prune-cache-and-rate-limits"
                         , "publishing.digest-dispatch"
                         ]

            -- SC-05: distributed schedule:run fails closed on SQLite with exit 1
            distRun <- runStarterCliWithEnv sqliteEnv ["schedule:run", "--json"]
            distRun.exitCode `shouldBe` ExitFailure 1
            distJson <- stdoutJson distRun
            jsonInt ["schemaVersion"] distJson `shouldBe` Just 1
            jsonText ["error"] distJson `shouldBe` Just "ScheduleSqliteDistributedUnsupported"

            -- SC-05: schedule:work fails closed on SQLite with exit 1
            workRes <- runStarterCliWithEnv sqliteEnv ["schedule:work", "--json"]
            workRes.exitCode `shouldBe` ExitFailure 1
            workJson <- stdoutJson workRes
            jsonText ["error"] workJson `shouldBe` Just "ScheduleSqliteDistributedUnsupported"

            -- SC-05 & CL-02: schedule:run --local --json succeeds in Test on SQLite
            localRun <- runStarterCliWithEnv sqliteEnv ["schedule:run", "--local", "--json"]
            localRun.exitCode `shouldBe` ExitSuccess
            localJson <- stdoutJson localRun
            jsonInt ["schemaVersion"] localJson `shouldBe` Just 1
            jsonText ["mode"] localJson `shouldBe` Just "local_dev_only"
            jsonAt ["acquiredLeadership"] localJson `shouldBe` Just (Bool True)

            -- SC-05: schedule:run --local fails in Production with exit 2
            let prodSqliteEnv =
                  [ ("APP_ENV", "production")
                  , ("APP_BASE_URL", "https://prod.example.com")
                  , ("DB_CONNECTION", "sqlite")
                  , ("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl tenv.appEnv.config.databaseUrl)))
                  , ("ALLOW_SQLITE_PRODUCTION", "true")
                  , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
                  , ("MAIL_FROM_ADDRESS", "noreply@prod.example.com")
                  ]
            prodLocal <- runStarterCliWithEnv prodSqliteEnv ["schedule:run", "--local", "--json"]
            prodLocal.exitCode `shouldBe` ExitFailure 2
            prodLocalJson <- stdoutJson prodLocal
            jsonText ["error"] prodLocalJson `shouldBe` Just "ScheduleLocalForbiddenInProduction"

            -- CF-03: Production with ALLOW_LOCAL_STATE_IN_PRODUCTION=true & CACHE_DRIVER=memory emits LogWarn on stderr
            let prodWarnEnv =
                  ("CACHE_DRIVER", "memory")
                    : ("ALLOW_LOCAL_STATE_IN_PRODUCTION", "true")
                    : prodSqliteEnv
            warnPrune <- runStarterCliWithEnv prodWarnEnv ["cache:prune", "--json"]
            warnPrune.exitCode `shouldBe` ExitSuccess
            warnPruneJson <- stdoutJson warnPrune
            jsonText ["backendScope"] warnPruneJson `shouldBe` Just "local_process_only"
            warnPrune.stderrBytes `shouldSatisfy` ("ALLOW_LOCAL_STATE_IN_PRODUCTION" `BS.isInfixOf`)

            -- CL-03: cache:prune --json on SQLite with CACHE_DRIVER=postgres returns shared_postgres
            pruneRes <-
              runStarterCliWithEnv (("CACHE_DRIVER", "postgres") : sqliteEnv) ["cache:prune", "--json"]
            pruneRes.exitCode `shouldBe` ExitSuccess
            pruneJson <- stdoutJson pruneRes
            jsonInt ["schemaVersion"] pruneJson `shouldBe` Just 1
            jsonText ["backendScope"] pruneJson `shouldBe` Just "shared_postgres"

      it
        "RL-03 & RL-04 (starter WAI): rate limits /api/health with 429 + Retry-After while /healthz bypasses throttling"
        $ do
          baseCfg <- defaultSqliteTestConfig
          withSqliteTestDb baseCfg $ \tenv -> do
            let tightRlCfg =
                  tenv.appEnv.config.rateLimit
                    { apiMaxRequests = 2
                    , apiWindowSeconds = 60
                    , webMaxRequests = 2
                    , webWindowSeconds = 60
                    }
                env' =
                  tenv.appEnv
                    { config = tenv.appEnv.config {rateLimit = tightRlCfg}
                    }
            app <- mkStarterWaiApp env'
            let apiReq = setPath defaultRequest "/api/health"
                healthzReq = setPath defaultRequest "/healthz"
            (a1, a2, a3, hz) <-
              runSession
                ((,,,) <$> request apiReq <*> request apiReq <*> request apiReq <*> request healthzReq)
                app
            simpleStatus a1 `shouldBe` status200
            lookup "X-RateLimit-Limit" (simpleHeaders a1) `shouldBe` Just "2"
            lookup "X-RateLimit-Remaining" (simpleHeaders a1) `shouldBe` Just "1"
            simpleStatus a2 `shouldBe` status200
            lookup "X-RateLimit-Remaining" (simpleHeaders a2) `shouldBe` Just "0"
            simpleStatus a3 `shouldBe` status429
            lookup "Retry-After" (simpleHeaders a3) `shouldBe` Just "60"
            simpleStatus hz `shouldBe` status200

  describe
    "Postgres Feature.ScheduleCacheRateLimitSpec (SC-01..SC-06, CA-03, CA-05, RL-01..RL-06, CL-01..CL-04)"
    $ do
      it "SC-01: competing scheduler runners racing the same due tick execute the task strictly once" $ do
        baseCfg <- defaultTestDbConfig
        let cfg = baseCfg {maxConnections = 10}
        withIsolatedDbTest cfg $ \tenv -> do
          setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 9 0 12)
          execCountVar <- newTVarIO (0 :: Int)
          everyMin <- mustCron "* * * * *"
          let task =
                ScheduledTask
                  { taskName = "drill.competing-leader"
                  , taskDescription = "Competes for leadership lock 1819436653"
                  , taskCron = everyMin
                  , taskOverlapPolicy = SkipIfRunning
                  , taskLeaseSeconds = 60
                  , taskAction = \_ -> liftIO $ do
                      threadDelay 150_000
                      atomically (modifyTVar' execCountVar (+ 1))
                  }
          reg <- either (fail . show) pure (registerScheduledTask task emptyScheduleRegistry)
          (s1, s2) <-
            concurrently
              (runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg)
              (runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg)
          readTVarIO execCountVar >>= (`shouldBe` 1)
          -- At least one acquired leadership; if second started after first finished, (task_name, scheduled_for) deduplicated it
          (s1.tickAcquiredLeadership || s2.tickAcquiredLeadership) `shouldBe` True
          let allOutcomes = s1.tickOutcomes <> s2.tickOutcomes
              succeeded = [o | o <- allOutcomes, o.outcomeStatus == RunSucceeded]
          length succeeded `shouldBe` 1
          rows <-
            withResource tenv.dbPool $ \backend -> do
              conn <- extractSimpleConn backend
              PG.query
                conn
                "SELECT status FROM scheduled_task_run WHERE task_name = ?"
                (Only ("drill.competing-leader" :: Text)) ::
                IO [Only Text]
          rows `shouldBe` [Only "succeeded"]

      it
        "SC-02: SkipIfRunning returns RunSkippedOverlap while active, and AllowOverlap uses running_concurrent"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 10}
          withIsolatedDbTest cfg $ \tenv -> do
            setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 10 0 0)
            enteredVar <- newEmptyMVar
            releaseVar <- newEmptyMVar
            runsVar <- newTVarIO (0 :: Int)
            everyMin <- mustCron "* * * * *"
            let slowTask =
                  ScheduledTask
                    { taskName = "drill.no-overlap"
                    , taskDescription = "Blocked on MVar barrier to prove overlap lock 1819436654"
                    , taskCron = everyMin
                    , taskOverlapPolicy = SkipIfRunning
                    , taskLeaseSeconds = 120
                    , taskAction = \_ -> liftIO $ do
                        atomically (modifyTVar' runsVar (+ 1))
                        putMVar enteredVar ()
                        takeMVar releaseVar
                    }
            reg <- either (fail . show) pure (registerScheduledTask slowTask emptyScheduleRegistry)

            -- Hold overlap lock 1819436654 directly on a second connection while an active row exists,
            -- then run a new tick 1 minute later so tick leadership 1819436653 is free while task overlap is active.
            holderAsync <- async $
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                [Only locked] <-
                  PG.query
                    conn
                    "SELECT pg_try_advisory_lock(?::int4, hashtext(?::text))"
                    (schedulerOverlapLockClassId, "drill.no-overlap" :: Text) ::
                    IO [Only Bool]
                locked `shouldBe` True
                void $
                  PG.execute
                    conn
                    "INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
                    \VALUES (?, ?, 'running', 'node-a', 'sched_active_1', ?, ?)"
                    ( "drill.no-overlap" :: Text
                    , mkUtc 2026 12 5 10 0 0
                    , mkUtc 2026 12 5 10 0 0
                    , mkUtc 2026 12 5 10 2 0
                    )
                putMVar enteredVar ()
                takeMVar releaseVar
                void $
                  PG.execute
                    conn
                    "UPDATE scheduled_task_run SET status = 'succeeded', finished_at = ? WHERE correlation_id = 'sched_active_1'"
                    (Only (mkUtc 2026 12 5 10 1 30))
                _ <-
                  PG.query
                    conn
                    "SELECT pg_advisory_unlock(?::int4, hashtext(?::text))"
                    (schedulerOverlapLockClassId, "drill.no-overlap" :: Text) ::
                    IO [Only Bool]
                pure ()

            takeMVar enteredVar
            -- Advance 1 minute (still inside 120s lease) and evaluate next tick -> must return RunSkippedOverlap
            advanceFakeClock tenv.testHandles.fakeClock 60
            tick2 <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg
            tick2.tickAcquiredLeadership `shouldBe` True
            map (.outcomeStatus) tick2.tickOutcomes `shouldBe` [RunSkippedOverlap]
            readTVarIO runsVar >>= (`shouldBe` 0)

            -- Release active task and advance 1 more minute -> task runs cleanly now
            putMVar releaseVar ()
            wait holderAsync

            -- Also verify AllowOverlap uses status='running_concurrent' and allows overlapping minute ticks
            concurrentRunsVar <- newTVarIO (0 :: Int)
            let concurrentTask =
                  ScheduledTask
                    { taskName = "drill.allow-overlap"
                    , taskDescription = "Allows concurrent runs on distinct minutes"
                    , taskCron = everyMin
                    , taskOverlapPolicy = AllowOverlap
                    , taskLeaseSeconds = 60
                    , taskAction = \_ -> liftIO (atomically (modifyTVar' concurrentRunsVar (+ 1)))
                    }
            regConc <- either (fail . show) pure (registerScheduledTask concurrentTask emptyScheduleRegistry)
            advanceFakeClock tenv.testHandles.fakeClock 60
            -- Seed an in-flight running_concurrent row from the prior minute
            withResource tenv.dbPool $ \backend -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
                  \VALUES (?, ?, 'running_concurrent', 'node-a', 'sched_conc_prev', ?, ?)"
                  ( "drill.allow-overlap" :: Text
                  , mkUtc 2026 12 5 10 1 0
                  , mkUtc 2026 12 5 10 1 0
                  , mkUtc 2026 12 5 10 5 0
                  )
            tickConc <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres regConc
            map (.outcomeStatus) tickConc.tickOutcomes `shouldBe` [RunSucceeded]
            readTVarIO concurrentRunsVar >>= (`shouldBe` 1)

      it
        "SC-03: expired running lease transitions to timed_out and frees idx_scheduled_task_run_active for takeover"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 8}
          withIsolatedDbTest cfg $ \tenv -> do
            let tCrash = mkUtc 2026 12 5 11 0 0
                tLeaseExp = mkUtc 2026 12 5 11 1 0
                tTakeover = mkUtc 2026 12 5 11 2 0
            setFakeClockTime tenv.testHandles.fakeClock tTakeover
            -- Seed orphaned running row from simulated crashed container
            withResource tenv.dbPool $ \backend -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "INSERT INTO scheduled_task_run (task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
                  \VALUES (?, ?, 'running', 'crashed-node:99', 'sched_crashed_1', ?, ?)"
                  ("drill.lease-takeover" :: Text, tCrash, tCrash, tLeaseExp)
            ranVar <- newTVarIO False
            everyMin <- mustCron "* * * * *"
            let task =
                  ScheduledTask
                    { taskName = "drill.lease-takeover"
                    , taskDescription = "Takes over after crashed node lease expiry"
                    , taskCron = everyMin
                    , taskOverlapPolicy = SkipIfRunning
                    , taskLeaseSeconds = 60
                    , taskAction = \_ -> liftIO (atomically (modifyTVar' ranVar (const True)))
                    }
            reg <- either (fail . show) pure (registerScheduledTask task emptyScheduleRegistry)
            summary <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg
            summary.tickAcquiredLeadership `shouldBe` True
            map (.outcomeStatus) summary.tickOutcomes `shouldBe` [RunSucceeded]
            readTVarIO ranVar >>= (`shouldBe` True)
            statuses <-
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                PG.query
                  conn
                  "SELECT correlation_id, status FROM scheduled_task_run WHERE task_name = ? ORDER BY scheduled_for ASC"
                  (Only ("drill.lease-takeover" :: Text)) ::
                  IO [(Text, Text)]
            case statuses of
              [("sched_crashed_1", "timed_out"), (_, "succeeded")] -> pure ()
              other -> expectationFailure ("Expected [timed_out, succeeded], got: " <> show other)

      it
        "SC-04: starter tasks enqueue publishing.daily_digest with correlation_id & idempotency_key and prune expired rows"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 8}
          withIsolatedDbTest cfg $ \tenv -> do
            let clk = fakeClockCapability tenv.testHandles.fakeClock
                pgCache = postgresCacheStore tenv.dbPool clk
                pgRl = postgresRateLimiter tenv.dbPool clk
                envPg = tenv.appEnv {cache = pgCache, rateLimiter = pgRl}
            -- Seed expired session, old login attempt, expired cache entry, and expired rate-limit bucket at t0
            let tSeed = mkUtc 2026 11 20 8 0 0
                tDue = mkUtc 2026 12 5 9 0 0 -- 09:00 UTC matches */15, 0 *, */10, and 0 9 * * *!
            setFakeClockTime tenv.testHandles.fakeClock tSeed
            void (envPg.sessionStore.createSession Nothing (Just "127.0.0.1") (Just "test-ua"))
            envPg.loginThrottle.recordLoginAttempt "old@example.test" (Just "127.0.0.1") False
            kOld <- mustKey "expired:seed:key"
            pgCache.cachePut kOld (toJSON ("stale" :: Text)) 30
            let rlRule =
                  RateLimitRule
                    { ruleName = "api"
                    , ruleMaxRequests = 10
                    , ruleWindowSeconds = 60
                    , ruleMatcher = const True
                    , ruleKeyExtractor = const (pure "ip:192.0.2.1")
                    }
            void (pgRl.checkAndIncrementRateLimit rlRule "ip:192.0.2.1")

            -- Advance to 2026-12-05T09:00:00Z where all 4 starter tasks are due simultaneously
            setFakeClockTime tenv.testHandles.fakeClock tDue
            summary <- runDueTasksOnce envPg ScheduleDistributedPostgres starterScheduleRegistry
            summary.tickAcquiredLeadership `shouldBe` True
            length summary.tickOutcomes `shouldBe` 4
            all (\o -> o.outcomeStatus == RunSucceeded) summary.tickOutcomes `shouldBe` True

            -- Verify publishing.digest-dispatch enqueued 1 durable job with propagated correlation_id and idempotency_key
            assertJobCount tenv.dbPool (Just "default") 1
            let digestCorr =
                  [ o.outcomeCorrelationId
                  | o <- summary.tickOutcomes
                  , o.outcomeTaskName == "publishing.digest-dispatch"
                  ]
            expectedCorr <-
              case digestCorr of
                [cid] -> pure cid
                other -> fail ("Expected 1 digest outcome correlation ID, got: " <> show other)
            jobRows <-
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                PG.query
                  conn
                  "SELECT id, job_type, correlation_id, idempotency_key FROM job_queue"
                  () ::
                  IO [(Int64, Text, Maybe Text, Maybe Text)]
            case jobRows of
              [(jidInt, jType, mCorr, mIdem)] -> do
                jType `shouldBe` dailyDigestJobType
                mCorr `shouldBe` Just expectedCorr
                mIdem `shouldBe` Just "sched:publishing.digest-dispatch:2026-12-05T09:00:00Z"
                mEnv <- fetchJobEnvelope tenv.dbPool (JobId (T.pack (show jidInt)))
                fmap (.jobEnvCorrelationId) mEnv `shouldBe` Just (Just expectedCorr)
              other -> expectationFailure ("Expected 1 digest job_queue row, got: " <> show other)

            -- Verify maintenance tasks pruned all 4 expired tables cleanly
            counts <-
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                [Only sCnt] <- PG.query_ conn "SELECT count(*)::int FROM auth_session" :: IO [Only Int]
                [Only lCnt] <- PG.query_ conn "SELECT count(*)::int FROM login_attempt" :: IO [Only Int]
                [Only cCnt] <- PG.query_ conn "SELECT count(*)::int FROM app_cache_entry" :: IO [Only Int]
                [Only rCnt] <- PG.query_ conn "SELECT count(*)::int FROM rate_limit_bucket" :: IO [Only Int]
                pure (sCnt, lCnt, cCnt, rCnt)
            counts `shouldBe` (0, 0, 0, 0)

      it
        "H-04: runs distributed SkipIfRunning DB-querying task on a maxConnections = 2 pool without self-deadlock"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 2}
          withIsolatedDbTest cfg $ \tenv -> do
            setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 14 0 0)
            everyMin <- mustCron "* * * * *"
            queriedVar <- newTVarIO (0 :: Int)
            let dbTask =
                  ScheduledTask
                    { taskName = "drill.pool2-no-deadlock"
                    , taskDescription = "Checks out a DB connection inside SkipIfRunning on a 2-conn pool"
                    , taskCron = everyMin
                    , taskOverlapPolicy = SkipIfRunning
                    , taskLeaseSeconds = 30
                    , taskAction = \_ -> do
                        cnt <-
                          transaction_ . runSql $
                            (rawSql "SELECT 1" [] :: SqlPersistT IO [Single Int])
                        liftIO (atomically (modifyTVar' queriedVar (+ length cnt)))
                    }
            reg <- either (fail . show) pure (registerScheduledTask dbTask emptyScheduleRegistry)
            summary <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg
            summary.tickAcquiredLeadership `shouldBe` True
            map (.outcomeStatus) summary.tickOutcomes `shouldBe` [RunSucceeded]
            readTVarIO queriedVar >>= (`shouldBe` 1)

      it
        "M-07: computes fresh lease_expires_at from startedAt and does not hold leadership lock across AllowOverlap"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 6}
          withIsolatedDbTest cfg $ \tenv -> do
            setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 15 0 0)
            everyMin <- mustCron "* * * * *"
            -- Part 1: Task 1 advances clock by 70s; Task 2 (lease=60s) must still have lease_expires_at > started_at
            let t1 =
                  ScheduledTask
                    { taskName = "drill.a-slow-first"
                    , taskDescription = "Advances clock 70s"
                    , taskCron = everyMin
                    , taskOverlapPolicy = SkipIfRunning
                    , taskLeaseSeconds = 120
                    , taskAction = \_ -> liftIO (advanceFakeClock tenv.testHandles.fakeClock 70)
                    }
                t2 =
                  ScheduledTask
                    { taskName = "drill.b-second-fresh-lease"
                    , taskDescription = "Must get fresh lease_expires_at after t1"
                    , taskCron = everyMin
                    , taskOverlapPolicy = SkipIfRunning
                    , taskLeaseSeconds = 60
                    , taskAction = \_ -> pure ()
                    }
            reg1 <- either (fail . show) pure (registerScheduledTask t1 emptyScheduleRegistry)
            reg2 <- either (fail . show) pure (registerScheduledTask t2 reg1)
            sumFresh <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres reg2
            map (.outcomeStatus) sumFresh.tickOutcomes `shouldBe` [RunSucceeded, RunSucceeded]
            leaseCheckRows <-
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                PG.query
                  conn
                  "SELECT lease_expires_at > started_at FROM scheduled_task_run WHERE task_name = ?"
                  (Only ("drill.b-second-fresh-lease" :: Text)) ::
                  IO [Only Bool]
            leaseCheckRows `shouldBe` [Only True]

            -- Part 2: AllowOverlap task blocked on MVar releases leadership lock so next minute tick runs concurrently
            enteredFirst <- newEmptyMVar
            releaseBoth <- newEmptyMVar
            concurrentPeak <- newTVarIO (0 :: Int)
            activeNow <- newTVarIO (0 :: Int)
            let overlapTask =
                  ScheduledTask
                    { taskName = "drill.concurrent-allow-overlap"
                    , taskDescription = "Overlaps across consecutive minutes without holding leadership lock"
                    , taskCron = everyMin
                    , taskOverlapPolicy = AllowOverlap
                    , taskLeaseSeconds = 60
                    , taskAction = \_ -> liftIO $ do
                        cur <-
                          atomically $ do
                            modifyTVar' activeNow (+ 1)
                            n <- readTVar activeNow
                            modifyTVar' concurrentPeak (max n)
                            pure n
                        if cur == 1
                          then do
                            putMVar enteredFirst ()
                            takeMVar releaseBoth
                          else putMVar releaseBoth ()
                        atomically (modifyTVar' activeNow (subtract 1))
                    }
            regOverlap <- either (fail . show) pure (registerScheduledTask overlapTask emptyScheduleRegistry)
            setFakeClockTime tenv.testHandles.fakeClock (mkUtc 2026 12 5 16 0 0)
            a1 <- async (runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres regOverlap)
            takeMVar enteredFirst
            advanceFakeClock tenv.testHandles.fakeClock 60
            s2 <- runDueTasksOnce tenv.appEnv ScheduleDistributedPostgres regOverlap
            s1 <- wait a1
            s1.tickAcquiredLeadership `shouldBe` True
            s2.tickAcquiredLeadership `shouldBe` True
            map (.outcomeStatus) s1.tickOutcomes `shouldBe` [RunSucceeded]
            map (.outcomeStatus) s2.tickOutcomes `shouldBe` [RunSucceeded]
            readTVarIO concurrentPeak >>= (`shouldBe` 2)

      it
        "CA-03 & CA-05: two independent postgresCacheStore handles share atomic upserts, expiry, and selective pruning"
        $ do
          cfg <- defaultTestDbConfig
          withIsolatedDbTest cfg $ \tenv -> do
            let clk = fakeClockCapability tenv.testHandles.fakeClock
                t0 = mkUtc 2026 12 5 12 0 0
            setFakeClockTime tenv.testHandles.fakeClock t0
            bracket
              (runNoLoggingT (createPostgresqlPool (exposeDatabaseUrl tenv.scopedUrl) 2))
              destroyAllResources
              $ \poolB -> do
                let storeA = postgresCacheStore tenv.dbPool clk
                    storeB = postgresCacheStore poolB clk
                storeA.cacheScope `shouldBe` SharedPostgres
                k1 <- mustKey "shared:post:count"
                k2 <- mustKey "shared:long:ttl"

                -- Put via handle A, read via handle B, atomic overwrite via handle B, read via handle A
                storeA.cachePut k1 (toJSON (41 :: Int)) 30
                storeB.cacheGet k1 >>= (`shouldBe` Just (toJSON (41 :: Int)))
                storeB.cachePut k1 (toJSON (42 :: Int)) 30
                storeA.cacheGet k1 >>= (`shouldBe` Just (toJSON (42 :: Int)))
                storeA.cachePut k2 (toJSON ("keep" :: Text)) 120

                -- rememberCached in AppM uses env.cache
                let envWithPgCache = tenv.appEnv {cache = storeA, rateLimiter = tenv.appEnv.rateLimiter}
                kRem <- mustKey "shared:remember:v1"
                rem1 <- runAppM envWithPgCache (rememberCached kRem 60 (pure (99 :: Int)))
                rem2 <- runAppM envWithPgCache (rememberCached kRem 60 (pure (100 :: Int)))
                rem1 `shouldBe` 99
                rem2 `shouldBe` 99

                -- Advance clock 35s -> k1 expires while k2 and kRem remain live
                advanceFakeClock tenv.testHandles.fakeClock 35
                storeB.cacheGet k1 >>= (`shouldBe` Nothing)
                pruned <- storeA.cachePruneExpired
                pruned `shouldBe` 1
                storeB.cacheGet k2 >>= (`shouldBe` Just (toJSON ("keep" :: Text)))

                -- Delete via handle A is visible to handle B
                storeA.cacheDelete k2
                storeB.cacheGet k2 >>= (`shouldBe` Nothing)

      it
        "RL-01, RL-02 & RL-06: 20 concurrent calls across 2 postgresRateLimiter handles yield strictly 10 allowed & 10 exceeded, roll over cleanly, hash keys, and prune"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 12}
          withIsolatedDbTest cfg $ \tenv -> do
            let clk = fakeClockCapability tenv.testHandles.fakeClock
                t0 = mkUtc 2026 12 5 13 0 0
            setFakeClockTime tenv.testHandles.fakeClock t0
            bracket
              (runNoLoggingT (createPostgresqlPool (exposeDatabaseUrl tenv.scopedUrl) 10))
              destroyAllResources
              $ \poolB -> do
                let limiterA = postgresRateLimiter tenv.dbPool clk
                    limiterB = postgresRateLimiter poolB clk
                    rule =
                      RateLimitRule
                        { ruleName = "api"
                        , ruleMaxRequests = 10
                        , ruleWindowSeconds = 60
                        , ruleMatcher = const True
                        , ruleKeyExtractor = const (pure "ip:198.51.100.42")
                        }
                limiterA.rateLimitScope `shouldBe` SharedPostgres
                decisions <-
                  forConcurrently ([1 .. 20] :: [Int]) $ \idx ->
                    let lim = if even idx then limiterA else limiterB
                     in lim.checkAndIncrementRateLimit rule "ip:198.51.100.42"
                let allowedCount = length [() | RateLimitAllowed _ _ <- decisions]
                    exceededCount = length [() | RateLimitExceeded _ <- decisions]
                allowedCount `shouldBe` 10
                exceededCount `shouldBe` 10

                -- Verify bucket_key in PostgreSQL never contains raw IP
                keys <-
                  withResource tenv.dbPool $ \backend -> do
                    conn <- extractSimpleConn backend
                    PG.query_ conn "SELECT bucket_key FROM rate_limit_bucket" :: IO [Only Text]
                case keys of
                  [Only bk] -> do
                    bk `shouldSatisfy` T.isPrefixOf "api:"
                    bk `shouldSatisfy` (not . T.isInfixOf "198.51.100.42")
                  other -> expectationFailure ("Expected 1 bucket key row, got: " <> show other)

                -- Seed a second bucket 30s later so it survives when the first expires at t0+61s
                advanceFakeClock tenv.testHandles.fakeClock 30
                void (limiterB.checkAndIncrementRateLimit rule "acct:501")

                -- Advance past t0+60s -> first bucket expires and rolls over to hit_count = 1
                advanceFakeClock tenv.testHandles.fakeClock 31
                pruned <- limiterA.pruneExpiredBuckets
                pruned `shouldBe` 1

                -- Active second bucket remains untouched while first bucket resets cleanly
                dAfter <- limiterB.checkAndIncrementRateLimit rule "ip:198.51.100.42"
                dAfter `shouldBe` RateLimitAllowed 9 60

      it
        "SC-06 & CL-02..CL-04: schedule:work drains cleanly on SIGTERM releasing advisory locks, cache:prune prunes PG, and haskavel delegates list --json"
        $ do
          baseCfg <- defaultTestDbConfig
          let cfg = baseCfg {maxConnections = 8}
          withIsolatedDbTest cfg $ \tenv -> do
            -- Seed 2 expired and 1 active cache entry in PG and test cache:prune --json
            withResource tenv.dbPool $ \backend -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute_
                  conn
                  "INSERT INTO app_cache_entry (cache_key, payload, expires_at) VALUES \
                  \('expired-1', '{\"v\":1}'::jsonb, now() - interval '5 minutes'), \
                  \('expired-2', '{\"v\":2}'::jsonb, now() - interval '1 minute'), \
                  \('active-1',  '{\"v\":3}'::jsonb, now() + interval '1 hour')"
            pruneRes <-
              runStarterCliWithEnv
                (("CACHE_DRIVER", "postgres") : dbUrlEnvFor tenv)
                ["cache:prune", "--json"]
            pruneRes.exitCode `shouldBe` ExitSuccess
            pruneJson <- stdoutJson pruneRes
            jsonInt ["schemaVersion"] pruneJson `shouldBe` Just 1
            jsonText ["backendScope"] pruneJson `shouldBe` Just "shared_postgres"
            jsonInt ["prunedEntries"] pruneJson `shouldBe` Just 2

            -- CL-02: distributed schedule:run --json succeeds on PostgreSQL 16
            runRes <- runStarterCliWithEnv (dbUrlEnvFor tenv) ["schedule:run", "--json"]
            runRes.exitCode `shouldBe` ExitSuccess
            runJson <- stdoutJson runRes
            jsonInt ["schemaVersion"] runJson `shouldBe` Just 1
            jsonText ["mode"] runJson `shouldBe` Just "distributed_postgres"
            jsonAt ["acquiredLeadership"] runJson `shouldBe` Just (Bool True)

            -- SC-06: spawn real schedule:work --tick-seconds 0.2 --json, let it complete at least 1 tick, send SIGTERM
            bin <- findStarterCli
            here <- getCurrentDirectory
            baseEnv <- getEnvironment
            let overrides = dbUrlEnvFor tenv
                dropped = ["HASKAVEL_ENV_FILE"] <> map fst overrides
                childEnv = overrides <> [kv | kv@(k, _) <- baseEnv, k `notElem` dropped]
            (_, mOut, mErr, ph) <-
              createProcess
                (proc bin ["schedule:work", "--tick-seconds", "0.2", "--json"])
                  { env = Just childEnv
                  , cwd = Just here
                  , std_in = NoStream
                  , std_out = CreatePipe
                  , std_err = CreatePipe
                  }
            threadDelay 450_000
            mPid <- getPid ph
            pid <- maybe (fail "Expected child PID for schedule:work SIGTERM") pure mPid
            signalProcess sigTERM pid
            (outBytes, errBytes) <-
              case (mOut, mErr) of
                (Just hOut, Just hErr) -> concurrently (BS.hGetContents hOut) (BS.hGetContents hErr)
                _ -> fail "Missing pipes for schedule:work"
            rc <- waitForProcess ph
            let workResult = CliResult rc outBytes errBytes
            workResult.exitCode `shouldBe` ExitSuccess
            workJson <- stdoutJson workResult
            jsonInt ["schemaVersion"] workJson `shouldBe` Just 1
            jsonText ["mode"] workJson `shouldBe` Just "distributed_postgres"
            jsonAt ["drainedCleanly"] workJson `shouldBe` Just (Bool True)
            jsonInt ["ticksCompleted"] workJson `shouldSatisfy` maybe False (>= 1)

            -- Verify zero scheduler advisory locks remain held in pg_locks
            heldLocks <-
              withResource tenv.dbPool $ \backend -> do
                conn <- extractSimpleConn backend
                [Only cnt] <-
                  PG.query
                    conn
                    "SELECT count(*)::int FROM pg_locks \
                    \WHERE locktype = 'advisory' AND objsubid = 2 \
                    \  AND classid IN (?::oid, ?::oid)"
                    (schedulerLeadershipLockClassId, schedulerOverlapLockClassId) ::
                    IO [Only Int]
                pure cnt
            heldLocks `shouldBe` 0

            -- CL-04: haskavel list --json exposes all 4 Square 3.2 project commands via delegation
            listed <- runHaskavelDelegated tenv.migrationCfg ["list", "--json"]
            listed.exitCode `shouldBe` ExitSuccess
            lj <- stdoutJson listed
            let cmdNames =
                  [ name
                  | entry <- jsonArray ["commands"] lj
                  , Just name <- [jsonText ["name"] entry]
                  ]
            forM_ ["schedule:list", "schedule:run", "schedule:work", "cache:prune"] $ \expectedCmd ->
              cmdNames `shouldSatisfy` (expectedCmd `elem`)
