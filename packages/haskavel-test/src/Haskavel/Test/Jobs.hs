module Haskavel.Test.Jobs (
  fetchJobEnvelope,
  countJobsByStatus,
  assertJobEnqueued,
  assertJobCount,
  assertJobStatus,
  assertFailedJobCount,
  assertJobCorrelationId,
  expireJobLeaseForTest,
  runWorkerOnceForTest,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Database.Persist.Sql (
  PersistValue (..),
  Single (..),
  SqlBackend,
  rawSql,
  runSqlConn,
 )
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import GHC.Stack (HasCallStack)
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Tx.Internal (
  TxBackendHandle (..),
  TxInfrastructureError (..),
  resolveTxBackendHandle,
 )
import Haskavel.Jobs (
  BackoffPolicy (..),
  JobEnvelope (..),
  JobError (..),
  JobId (..),
  JobRegistry,
  JobStatus (..),
  WorkerOptions (..),
  WorkerRunSummary,
  jobStatusFromText,
  jobStatusToText,
  mkWorkerId,
  parseJobIdInt64,
  runWorkerOnce,
 )
import Test.Hspec (Expectation, expectationFailure, shouldBe)

data PgJobEnvelopeRow = PgJobEnvelopeRow
  { pjrId :: !Int64
  , pjrQueue :: !Text
  , pjrType :: !Text
  , pjrPayloadVersion :: !Int
  , pjrPayloadText :: !Text
  , pjrIdempotencyKey :: !(Maybe Text)
  , pjrCorrelationId :: !(Maybe Text)
  , pjrStatusText :: !Text
  , pjrAttempts :: !Int
  , pjrMaxAttempts :: !Int
  , pjrTimeoutSeconds :: !Int
  , pjrRunAt :: !UTCTime
  , pjrLockedAt :: !(Maybe UTCTime)
  , pjrLockedBy :: !(Maybe Text)
  , pjrLeaseExpiresAt :: !(Maybe UTCTime)
  , pjrLastErrorText :: !(Maybe Text)
  , pjrCompletedAt :: !(Maybe UTCTime)
  , pjrFailedAt :: !(Maybe UTCTime)
  , pjrCreatedAt :: !UTCTime
  , pjrUpdatedAt :: !UTCTime
  }

instance FromRow PgJobEnvelopeRow where
  fromRow =
    PgJobEnvelopeRow
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

decodeJsonText :: Text -> Text -> IO Value
decodeJsonText label raw =
  case Aeson.eitherDecodeStrict' @Value (TE.encodeUtf8 raw) of
    Right v -> pure v
    Left err -> throwIO (JobStoreError ("Failed to parse JSON in " <> label <> ": " <> T.pack err))

fetchJobEnvelope :: Pool SqlBackend -> JobId -> IO (Maybe JobEnvelope)
fetchJobEnvelope pool jid = do
  rowId <- either throwIO pure (parseJobIdInt64 jid)
  withResource pool $ \backend -> do
    handle <- resolveTxBackendHandle backend
    case handle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, queue_name, job_type, payload_version, payload::text, \
            \       idempotency_key, correlation_id, status, attempts, max_attempts, \
            \       timeout_seconds, run_at, locked_at, locked_by, lease_expires_at, \
            \       last_error::text, completed_at, failed_at, created_at, updated_at \
            \FROM job_queue WHERE id = ? LIMIT 1"
            (Only rowId) ::
            IO [PgJobEnvelopeRow]
        case rows of
          [] -> pure Nothing
          (r : _) -> do
            st <- either (throwIO . JobStoreError) pure (jobStatusFromText r.pjrStatusText)
            payloadVal <- decodeJsonText "job_queue.payload" r.pjrPayloadText
            mErrVal <- traverse (decodeJsonText "job_queue.last_error") r.pjrLastErrorText
            pure
              ( Just
                  JobEnvelope
                    { jobEnvId = JobId (T.pack (show r.pjrId))
                    , jobEnvQueue = r.pjrQueue
                    , jobEnvType = r.pjrType
                    , jobEnvPayloadVersion = r.pjrPayloadVersion
                    , jobEnvPayload = payloadVal
                    , jobEnvIdempotencyKey = r.pjrIdempotencyKey
                    , jobEnvCorrelationId = r.pjrCorrelationId
                    , jobEnvStatus = st
                    , jobEnvAttempts = r.pjrAttempts
                    , jobEnvMaxAttempts = r.pjrMaxAttempts
                    , jobEnvTimeoutSeconds = r.pjrTimeoutSeconds
                    , jobEnvRunAt = r.pjrRunAt
                    , jobEnvLockedAt = r.pjrLockedAt
                    , jobEnvLockedBy = r.pjrLockedBy
                    , jobEnvLeaseExpiresAt = r.pjrLeaseExpiresAt
                    , jobEnvLastError = mErrVal
                    , jobEnvCompletedAt = r.pjrCompletedAt
                    , jobEnvFailedAt = r.pjrFailedAt
                    , jobEnvCreatedAt = r.pjrCreatedAt
                    , jobEnvUpdatedAt = r.pjrUpdatedAt
                    }
              )
      TxSqlite -> do
        -- Fetch in two narrow queries so Persistent tuple arity stays well within bounds.
        coreRows <-
          runSqlConn
            ( rawSql
                "SELECT id, queue_name, job_type, payload_version, payload, \
                \       idempotency_key, correlation_id, status, attempts, max_attempts \
                \FROM job_queue WHERE id = ? LIMIT 1"
                [PersistInt64 rowId]
            )
            backend ::
            IO
              [ ( Single Int64
                , Single Text
                , Single Text
                , Single Int
                , Single Text
                , Single (Maybe Text)
                , Single (Maybe Text)
                , Single Text
                , Single Int
                , Single Int
                )
              ]
        metaRows <-
          runSqlConn
            ( rawSql
                "SELECT timeout_seconds, run_at, locked_at, locked_by, lease_expires_at, \
                \       last_error, completed_at, failed_at, created_at, updated_at \
                \FROM job_queue WHERE id = ? LIMIT 1"
                [PersistInt64 rowId]
            )
            backend ::
            IO
              [ ( Single Int
                , Single UTCTime
                , Single (Maybe UTCTime)
                , Single (Maybe Text)
                , Single (Maybe UTCTime)
                , Single (Maybe Text)
                , Single (Maybe UTCTime)
                , Single (Maybe UTCTime)
                , Single UTCTime
                , Single UTCTime
                )
              ]
        case (coreRows, metaRows) of
          ( [ ( Single rId
                , Single qName
                , Single jType
                , Single pVer
                , Single pTxt
                , Single mIdem
                , Single mCorr
                , Single stTxt
                , Single att
                , Single maxAtt
                )
              ]
            , [ ( Single tSecs
                  , Single runAt
                  , Single lockedAt
                  , Single lockedBy
                  , Single leaseExp
                  , Single mErrTxt
                  , Single compAt
                  , Single failAt
                  , Single createdAt
                  , Single updatedAt
                  )
                ]
            ) -> do
              st <- either (throwIO . JobStoreError) pure (jobStatusFromText stTxt)
              payloadVal <- decodeJsonText "job_queue.payload" pTxt
              mErrVal <- traverse (decodeJsonText "job_queue.last_error") mErrTxt
              pure
                ( Just
                    JobEnvelope
                      { jobEnvId = JobId (T.pack (show rId))
                      , jobEnvQueue = qName
                      , jobEnvType = jType
                      , jobEnvPayloadVersion = pVer
                      , jobEnvPayload = payloadVal
                      , jobEnvIdempotencyKey = mIdem
                      , jobEnvCorrelationId = mCorr
                      , jobEnvStatus = st
                      , jobEnvAttempts = att
                      , jobEnvMaxAttempts = maxAtt
                      , jobEnvTimeoutSeconds = tSecs
                      , jobEnvRunAt = runAt
                      , jobEnvLockedAt = lockedAt
                      , jobEnvLockedBy = lockedBy
                      , jobEnvLeaseExpiresAt = leaseExp
                      , jobEnvLastError = mErrVal
                      , jobEnvCompletedAt = compAt
                      , jobEnvFailedAt = failAt
                      , jobEnvCreatedAt = createdAt
                      , jobEnvUpdatedAt = updatedAt
                      }
                )
          _ -> pure Nothing

countJobsByStatus :: Pool SqlBackend -> Maybe Text -> JobStatus -> IO Int
countJobsByStatus pool mQueue st =
  withResource pool $ \backend -> do
    let stTxt = jobStatusToText st
    rows <-
      case mQueue of
        Nothing ->
          runSqlConn
            (rawSql "SELECT count(*) FROM job_queue WHERE status = ?" [PersistText stTxt])
            backend ::
            IO [Single Int64]
        Just qName ->
          runSqlConn
            ( rawSql
                "SELECT count(*) FROM job_queue WHERE status = ? AND queue_name = ?"
                [PersistText stTxt, PersistText qName]
            )
            backend ::
            IO [Single Int64]
    case rows of
      [Single n] -> pure (fromIntegral n)
      _ -> pure 0

assertJobEnqueued :: HasCallStack => Pool SqlBackend -> Text -> Text -> Expectation
assertJobEnqueued pool queueName jobType =
  withResource pool $ \backend -> do
    rows <-
      runSqlConn
        ( rawSql
            "SELECT count(*) FROM job_queue WHERE queue_name = ? AND job_type = ?"
            [PersistText queueName, PersistText jobType]
        )
        backend ::
        IO [Single Int64]
    let cnt = case rows of
          [Single n] -> n
          _ -> 0
    unless (cnt > 0) $
      expectationFailure
        ( "Expected at least one enqueued job for queue="
            <> show queueName
            <> " jobType="
            <> show jobType
            <> ", but found 0"
        )

assertJobCount :: HasCallStack => Pool SqlBackend -> Maybe Text -> Int -> Expectation
assertJobCount pool mQueue expected =
  withResource pool $ \backend -> do
    rows <-
      case mQueue of
        Nothing ->
          runSqlConn (rawSql "SELECT count(*) FROM job_queue" []) backend :: IO [Single Int64]
        Just qName ->
          runSqlConn
            (rawSql "SELECT count(*) FROM job_queue WHERE queue_name = ?" [PersistText qName])
            backend ::
            IO [Single Int64]
    let actual = case rows of
          [Single n] -> fromIntegral n
          _ -> 0
    actual `shouldBe` expected

assertJobStatus :: HasCallStack => Pool SqlBackend -> JobId -> JobStatus -> Expectation
assertJobStatus pool jid expected = do
  mEnv <- fetchJobEnvelope pool jid
  case mEnv of
    Nothing ->
      expectationFailure ("Expected job " <> show jid <> " to exist, but it was not found")
    Just env -> env.jobEnvStatus `shouldBe` expected

assertFailedJobCount :: HasCallStack => Pool SqlBackend -> Maybe Text -> Int -> Expectation
assertFailedJobCount pool mQueue expected = do
  actual <- countJobsByStatus pool mQueue JobFailed
  actual `shouldBe` expected

assertJobCorrelationId :: HasCallStack => Pool SqlBackend -> JobId -> Text -> Expectation
assertJobCorrelationId pool jid expected = do
  mEnv <- fetchJobEnvelope pool jid
  case mEnv of
    Nothing ->
      expectationFailure ("Expected job " <> show jid <> " to exist, but it was not found")
    Just env -> env.jobEnvCorrelationId `shouldBe` Just expected

expireJobLeaseForTest :: Pool SqlBackend -> JobId -> IO ()
expireJobLeaseForTest pool jid = do
  rowId <- either throwIO pure (parseJobIdInt64 jid)
  res <- withResource pool $ \backend -> do
    handle <- resolveTxBackendHandle backend
    case handle of
      TxPostgres conn -> do
        _ <-
          PG.execute
            conn
            "UPDATE job_queue \
            \SET lease_expires_at = now() - interval '5 seconds', \
            \    updated_at = now() \
            \WHERE id = ?"
            (Only rowId)
        pure (Right ())
      TxSqlite ->
        pure
          ( Left
              ( PostgresOnlyOperationInSqlite
                  "expireJobLeaseForTest requires PostgreSQL 16"
              )
          )
  either throwIO pure res

runWorkerOnceForTest :: AppEnv -> JobRegistry -> [Text] -> IO WorkerRunSummary
runWorkerOnceForTest env reg queues = do
  wid <- mkWorkerId
  let opts =
        WorkerOptions
          { woQueues = queues
          , woConcurrency = 1
          , woPollIntervalMs = 50
          , woLeaseSeconds = 10
          , woHeartbeatSeconds = 2
          , woDrainTimeout = 5
          , woBackoffPolicy =
              BackoffPolicy
                { backoffBaseSeconds = 1
                , backoffMaxSeconds = 5
                , backoffJitterRatio = 0.0
                }
          , woWorkerId = wid
          }
  runWorkerOnce env reg opts
