module Haskavel.JobsSpec (spec) where

import Control.Exception (SomeException, try)
import Data.Aeson (eitherDecodeStrict', encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist.Sql (Single (..), SqlBackend, rawExecute, rawSql, toPersistValue)
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  CoreConfig (..),
  PoolConfig (..),
  QueueConfig (..),
  computeConfigFingerprint,
  configSourceFromList,
  decodeCoreConfig,
  defaultQueueConfig,
  mkSqliteDatabaseUrl,
  renderRedactedSummary,
  runEnvReader,
 )
import Haskavel.Data.Sqlite (createConfiguredSqlitePool)
import Haskavel.Data.Tx (TxInfrastructureError (..), TxM, runSql, runTxPool)
import Haskavel.Jobs (
  BackoffPolicy (..),
  EnqueueOptions (..),
  JobDefinition (..),
  JobError (..),
  JobFailureRecord (..),
  JobId (..),
  JobStatus (..),
  claimNextJobPg,
  completeJobPg,
  computeBackoffDelay,
  defaultBackoffPolicy,
  defaultEnqueueOptions,
  emptyJobRegistry,
  enqueueJobTx,
  enqueueRawJobTx,
  isRetryableJobError,
  jobStatusFromText,
  jobStatusToText,
  listFailedJobsPg,
  markJobFailedPg,
  parseJobIdInt64,
  reclaimExpiredLeasesPg,
  registerJob,
  registerMailSendJob,
  registeredJobTypes,
  renewJobLeasePg,
  retryAllFailedJobsPg,
  retryFailedJobPg,
  scheduleJobRetryPg,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

data SamplePayload = SamplePayload
  { spEntityId :: !Int64
  , spChannel :: !Text
  }
  deriving stock (Eq, Show)

sampleJobDef :: JobDefinition SamplePayload
sampleJobDef =
  JobDefinition
    { jobTypeName = "test.sample_job"
    , jobPayloadVersion = 2
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 4
    , jobDefaultTimeout = 45
    , jobEncodePayload = \p ->
        object
          [ "channel" .= p.spChannel
          , "entityId" .= p.spEntityId
          , "payloadVersion" .= (2 :: Int)
          ]
    , jobDecodePayload = \ver val -> case ver of
        1 -> case parseEither (withObject "SamplePayloadV1" (\o -> o .: "entityId")) val of
          Left err -> Left (JobDecodeError 1 (T.pack err))
          Right eid -> Right (SamplePayload eid "email")
        2 ->
          case parseEither
            (withObject "SamplePayloadV2" (\o -> SamplePayload <$> o .: "entityId" <*> o .: "channel"))
            val of
            Left err -> Left (JobDecodeError 2 (T.pack err))
            Right p -> Right p
        other -> Left (JobUnsupportedPayloadVersion "test.sample_job" other [1, 2])
    , jobHandler = \_ _ -> pure ()
    }

withSqliteJobQueuePool :: (Pool SqlBackend -> IO a) -> IO a
withSqliteJobQueuePool action = do
  let dbUrl = mkSqliteDatabaseUrl ":memory:"
      poolCfg = PoolConfig {maxConnections = 1, idleSeconds = 30, stripeCount = Nothing}
  pool <- createConfiguredSqlitePool dbUrl poolCfg 5000
  res <- try @SomeException $ do
    _ <- runTxPool pool $ do
      runSql $ do
        rawExecute
          "CREATE TABLE domain_note (id INTEGER PRIMARY KEY AUTOINCREMENT, body TEXT NOT NULL)"
          []
        rawExecute
          "CREATE TABLE job_queue (\
          \  id INTEGER PRIMARY KEY AUTOINCREMENT,\
          \  queue_name TEXT NOT NULL DEFAULT 'default',\
          \  job_type TEXT NOT NULL DEFAULT 'envelope',\
          \  payload_version INTEGER NOT NULL DEFAULT 1 CHECK (payload_version >= 1),\
          \  payload TEXT NOT NULL CHECK (json_valid(payload)),\
          \  idempotency_key TEXT NULL,\
          \  correlation_id TEXT NULL,\
          \  status TEXT NOT NULL DEFAULT 'queued'\
          \    CHECK (status IN ('queued', 'retry', 'locked', 'completed', 'failed')),\
          \  attempts INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),\
          \  max_attempts INTEGER NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),\
          \  timeout_seconds INTEGER NOT NULL DEFAULT 60 CHECK (timeout_seconds >= 1),\
          \  run_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),\
          \  locked_at TIMESTAMP NULL,\
          \  locked_by TEXT NULL,\
          \  lease_expires_at TIMESTAMP NULL,\
          \  last_error TEXT NULL,\
          \  completed_at TIMESTAMP NULL,\
          \  failed_at TIMESTAMP NULL,\
          \  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),\
          \  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))\
          \)"
          []
        rawExecute
          "CREATE UNIQUE INDEX idx_job_queue_idempotency_key \
          \ON job_queue (idempotency_key) WHERE idempotency_key IS NOT NULL"
          []
      pure (Right () :: Either Text ())
    action pool
  destroyAllResources pool
  either (fail . show) pure res

expectPostgresOnly :: IO a -> IO ()
expectPostgresOnly act = do
  res <- try @TxInfrastructureError act
  case res of
    Left (PostgresOnlyOperationInSqlite msg) ->
      msg `shouldSatisfy` T.isInfixOf "PostgreSQL 16"
    Left other -> expectationFailure ("Expected PostgresOnlyOperationInSqlite, got: " <> show other)
    Right _ -> expectationFailure "Expected PostgresOnlyOperationInSqlite, but succeeded"

spec :: Spec
spec = describe "Haskavel.Jobs (JQ-01..JQ-05, JQ-14 SQLite)" $ do
  describe
    "JQ-01: QueueConfig applicative decoding, cross-field bounds, SQLite guard, and fingerprint"
    $ do
      it "decodes all 11 QUEUE_* keys and updates fingerprint and redacted summary" $ do
        let baseSrc = configSourceFromList []
            customSrc =
              configSourceFromList
                [ ("QUEUE_WORKERS_ENABLED", "true")
                , ("QUEUE_NAMES", "default,mail,webhooks")
                , ("QUEUE_WORKER_CONCURRENCY", "8")
                , ("QUEUE_POLL_INTERVAL_MS", "250")
                , ("QUEUE_LEASE_SECONDS", "90")
                , ("QUEUE_HEARTBEAT_SECONDS", "15")
                , ("QUEUE_DEFAULT_MAX_ATTEMPTS", "7")
                , ("QUEUE_DEFAULT_TIMEOUT_SECONDS", "45")
                , ("QUEUE_BACKOFF_BASE_SECONDS", "3")
                , ("QUEUE_BACKOFF_MAX_SECONDS", "600")
                , ("QUEUE_DRAIN_TIMEOUT_SECONDS", "30")
                ]
        case (runEnvReader baseSrc decodeCoreConfig, runEnvReader customSrc decodeCoreConfig) of
          (Right baseCfg, Right customCfg) -> do
            baseCfg.queue `shouldBe` defaultQueueConfig
            customCfg.queue
              `shouldBe` QueueConfig
                { queueWorkersEnabled = True
                , queueNames = ["default", "mail", "webhooks"]
                , queueWorkerConcurrency = 8
                , queuePollIntervalMs = 250
                , queueLeaseSeconds = 90
                , queueHeartbeatSeconds = 15
                , queueDefaultMaxAttempts = 7
                , queueDefaultTimeoutSeconds = 45
                , queueBackoffBaseSeconds = 3
                , queueBackoffMaxSeconds = 600
                , queueDrainTimeoutSeconds = 30
                }
            computeConfigFingerprint customCfg `shouldSatisfy` (/= computeConfigFingerprint baseCfg)
            let summary = renderRedactedSummary customCfg
            summary `shouldSatisfy` T.isInfixOf "default,mail,webhooks"
            summary `shouldSatisfy` T.isInfixOf "queueConcur:     8"
          other -> expectationFailure ("Expected both configs to decode, got: " <> show other)

      it "rejects heartbeat >= lease and backoff max < base applicatively with InvalidEnvValue" $ do
        let badSrc =
              configSourceFromList
                [ ("QUEUE_LEASE_SECONDS", "20")
                , ("QUEUE_HEARTBEAT_SECONDS", "20")
                , ("QUEUE_BACKOFF_BASE_SECONDS", "30")
                , ("QUEUE_BACKOFF_MAX_SECONDS", "10")
                ]
        case runEnvReader badSrc decodeCoreConfig of
          Left errs -> do
            any (\e -> e.errKey == "QUEUE_HEARTBEAT_SECONDS" && e.errKind == InvalidEnvValue) errs
              `shouldBe` True
            any (\e -> e.errKey == "QUEUE_BACKOFF_MAX_SECONDS" && e.errKind == InvalidEnvValue) errs
              `shouldBe` True
          Right cfg -> expectationFailure ("Expected cross-field validation errors, got: " <> show cfg)

      it "rejects QUEUE_WORKERS_ENABLED=true on SQLite with UnsafeProductionDefault" $ do
        let badSqlite =
              configSourceFromList
                [ ("DB_CONNECTION", "sqlite")
                , ("QUEUE_WORKERS_ENABLED", "true")
                ]
        case runEnvReader badSqlite decodeCoreConfig of
          Left errs ->
            any (\e -> e.errKey == "QUEUE_WORKERS_ENABLED" && e.errKind == UnsafeProductionDefault) errs
              `shouldBe` True
          Right cfg -> expectationFailure ("Expected SQLite worker guard error, got: " <> show cfg)

      it "rejects invalid QUEUE_NAMES entries" $ do
        let badNames = configSourceFromList [("QUEUE_NAMES", "default,BAD QUEUE")]
        case runEnvReader badNames decodeCoreConfig of
          Left errs ->
            any (\e -> e.errKey == "QUEUE_NAMES" && e.errKind == InvalidEnvValue) errs `shouldBe` True
          Right cfg -> expectationFailure ("Expected invalid QUEUE_NAMES error, got: " <> show cfg)

  describe "JQ-02 & JQ-03: computeBackoffDelay, JobStatus/JobId codec, and isRetryableJobError" $ do
    it "scales computeBackoffDelay exponentially within [1s, backoffMaxSeconds] deterministically" $ do
      let pol = defaultBackoffPolicy
          d1Low = computeBackoffDelay pol 1 0.0
          d1Mid = computeBackoffDelay pol 1 0.5
          d1High = computeBackoffDelay pol 1 0.999999999
          d2Mid = computeBackoffDelay pol 2 0.5
          d3Mid = computeBackoffDelay pol 3 0.5
          d20High = computeBackoffDelay pol 20 0.999999999
      d1Low `shouldSatisfy` (\d -> d >= 1 && d <= d1Mid)
      d1Mid `shouldBe` 2
      d1High `shouldSatisfy` (\d -> d >= d1Mid && d <= 2.5)
      d2Mid `shouldBe` 4
      d3Mid `shouldBe` 8
      d20High `shouldSatisfy` (\d -> d >= 1 && d <= pol.backoffMaxSeconds)

    it "classifies retryable vs non-retryable JobError variants accurately" $ do
      isRetryableJobError (JobTransientError "smtp timeout") `shouldBe` True
      isRetryableJobError (JobTimedOut 30) `shouldBe` True
      isRetryableJobError (JobStoreError "connection reset") `shouldBe` True
      isRetryableJobError (JobPermanentError "deleted") `shouldBe` False
      isRetryableJobError (JobDecodeError 1 "bad json") `shouldBe` False
      isRetryableJobError (JobUnsupportedPayloadVersion "test.job" 99 [1, 2]) `shouldBe` False
      isRetryableJobError (JobHandlerNotRegistered "unknown.job") `shouldBe` False
      isRetryableJobError (JobLeaseLost (JobId "1") "w1") `shouldBe` False
      isRetryableJobError (JobInvalidOption "bad") `shouldBe` False

    it "round-trips JobStatus, JobId, JobFailureRecord, and v1 -> v2 payload upcasting" $ do
      mapM_
        (\st -> jobStatusFromText (jobStatusToText st) `shouldBe` Right st)
        [JobQueued, JobRetry, JobLocked, JobCompleted, JobFailed]
      parseJobIdInt64 (JobId "42") `shouldBe` Right 42
      parseJobIdInt64 (JobId "0") `shouldSatisfy` isLeft
      parseJobIdInt64 (JobId "abc") `shouldSatisfy` isLeft
      let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 10)
          rec = JobFailureRecord "transient" "boom" 2 5 "host:1:abcd1234" t0
      eitherDecodeStrict' (LBS.toStrict (encode rec)) `shouldBe` Right rec
      sampleJobDef.jobDecodePayload 1 (object ["entityId" .= (9 :: Int64)])
        `shouldBe` Right (SamplePayload 9 "email")
      sampleJobDef.jobDecodePayload
        2
        (object ["entityId" .= (9 :: Int64), "channel" .= ("digest" :: Text)])
        `shouldBe` Right (SamplePayload 9 "digest")
      sampleJobDef.jobDecodePayload 99 (object ["entityId" .= (9 :: Int64)])
        `shouldBe` Left (JobUnsupportedPayloadVersion "test.sample_job" 99 [1, 2])
      reg <- either (fail . show) pure (registerMailSendJob emptyJobRegistry >>= registerJob sampleJobDef)
      registeredJobTypes reg `shouldBe` ["mail.send", "test.sample_job"]

  describe "JQ-04 & JQ-05 (SQLite): atomic TxM enqueue, rollback suppression, and idempotency dedupe" $ do
    it "commits domain write + enqueueJobTx atomically and rolls back both on Left" $
      withSqliteJobQueuePool $ \pool -> do
        -- Rolled-back transaction writes 0 domain rows and 0 job rows
        rbRes <- runTxPool pool $ do
          runSql $ rawExecute "INSERT INTO domain_note (body) VALUES ('rolled-back')" []
          _ <-
            enqueueJobTx
              sampleJobDef
              (defaultEnqueueOptions {enqCorrelationId = Just "req_rb", enqTimeoutSeconds = Just 22})
              (SamplePayload 10 "email")
          pure (Left ("abort" :: Text) :: Either Text ())
        rbRes `shouldBe` Left "abort"
        cntAfterRb <- countRows pool "job_queue"
        cntAfterRb `shouldBe` 0
        notesAfterRb <- countRows pool "domain_note"
        notesAfterRb `shouldBe` 0

        -- Committed transaction persists both with correlation_id and timeout_seconds
        okRes <- runTxPool pool $ do
          runSql $ rawExecute "INSERT INTO domain_note (body) VALUES ('committed')" []
          enqueueJobTx
            sampleJobDef
            (defaultEnqueueOptions {enqCorrelationId = Just "req_ok_sqlite", enqTimeoutSeconds = Just 33})
            (SamplePayload 11 "email")
        jid <- either (fail . show) pure okRes
        parseJobIdInt64 jid `shouldSatisfy` isRight
        countRows pool "job_queue" >>= (`shouldBe` 1)
        countRows pool "domain_note" >>= (`shouldBe` 1)
        meta <- runTxPool pool $ do
          rows <-
            runSql $
              rawSql
                "SELECT correlation_id, timeout_seconds FROM job_queue WHERE id = ?"
                [toPersistValue (either (const (0 :: Int64)) id (parseJobIdInt64 jid))] ::
              TxM [(Single (Maybe Text), Single Int)]
          pure (Right rows :: Either Text [(Single (Maybe Text), Single Int)])
        meta `shouldBe` Right [(Single (Just "req_ok_sqlite"), Single 33)]

    it "deduplicates identical idempotency_key in SQLite returning the original JobId" $
      withSqliteJobQueuePool $ \pool -> do
        let opts = defaultEnqueueOptions {enqIdempotencyKey = Just "sqlite-idem-1"}
        r1 <- runTxPool pool (enqueueJobTx sampleJobDef opts (SamplePayload 1 "email"))
        r2 <- runTxPool pool (enqueueJobTx sampleJobDef opts (SamplePayload 1 "email"))
        j1 <- either (fail . show) pure r1
        j2 <- either (fail . show) pure r2
        j2 `shouldBe` j1
        countRows pool "job_queue" >>= (`shouldBe` 1)

    it "adopts payload idempotencyKey when enqIdempotencyKey is Nothing and rejects mismatches" $
      withSqliteJobQueuePool $ \pool -> do
        let payloadWithKey =
              object
                [ "entityId" .= (7 :: Int64)
                , "idempotencyKey" .= ("payload-idem-7" :: Text)
                ]
        r1 <-
          runTxPool
            pool
            (enqueueRawJobTx "default" "test.sample_job" 1 payloadWithKey defaultEnqueueOptions 5 60)
        r2 <-
          runTxPool
            pool
            (enqueueRawJobTx "default" "test.sample_job" 1 payloadWithKey defaultEnqueueOptions 5 60)
        j1 <- either (fail . show) pure r1
        j2 <- either (fail . show) pure r2
        j2 `shouldBe` j1
        countRows pool "job_queue" >>= (`shouldBe` 1)

        let mismatchedOpts = defaultEnqueueOptions {enqIdempotencyKey = Just "different-key"}
        rMismatch <-
          runTxPool pool (enqueueRawJobTx "default" "test.sample_job" 1 payloadWithKey mismatchedOpts 5 60)
        case rMismatch of
          Left (JobInvalidOption msg) -> msg `shouldSatisfy` T.isInfixOf "idempotencyKey"
          other ->
            expectationFailure ("Expected JobInvalidOption for mismatched idempotencyKey, got: " <> show other)

  describe "JQ-14 (SQLite): worker store operations fail closed with dialect guard error" $ do
    it "rejects every PG-only worker operation against a SQLite pool" $
      withSqliteJobQueuePool $ \pool -> do
        let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
            rec = JobFailureRecord "transient" "err" 1 5 "w1" t0
        expectPostgresOnly (claimNextJobPg pool ["default"] "w1" 60)
        expectPostgresOnly (renewJobLeasePg pool (JobId "1") "w1" 60)
        expectPostgresOnly (reclaimExpiredLeasesPg pool ["default"])
        expectPostgresOnly (completeJobPg pool (JobId "1") "w1")
        expectPostgresOnly (scheduleJobRetryPg pool (JobId "1") "w1" 5 rec)
        expectPostgresOnly (markJobFailedPg pool (JobId "1") "w1" rec)
        expectPostgresOnly (listFailedJobsPg pool Nothing 50)
        expectPostgresOnly (retryFailedJobPg pool (JobId "1"))
        expectPostgresOnly (retryAllFailedJobsPg pool)
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
    isRight (Right _) = True
    isRight (Left _) = False
    countRows pool tbl = do
      res <- runTxPool pool $ do
        rows <- runSql (rawSql ("SELECT count(*) FROM " <> tbl) []) :: TxM [Single Int64]
        pure (Right rows :: Either Text [Single Int64])
      case res of
        Right [Single n] -> pure (fromIntegral n :: Int)
        other -> fail ("Unexpected countRows result: " <> show other)
