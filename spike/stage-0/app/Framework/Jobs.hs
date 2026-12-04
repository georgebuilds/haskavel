module Framework.Jobs
  ( JobId (..)
  , EnqueueResult (..)
  , EnqueueError (..)
  , JobOutcome (..)
  , IsJob (..)
  , ClaimedJob (..)
  , FailedJobRecord (..)
  , WorkerConfig (..)
  , defaultWorkerConfig
  , JobRegistry
  , registerJob
  , enqueue
  , enqueueStrict
  , enqueue_
  , claimNextJob
  , executeClaimedJob
  , runWorkerOnce
  , runWorkerWithShutdown
  , listFailedJobs
  ) where

import Application.Monad (AppEnv (..), AppM, TxInfrastructureError (..), TxM, runAppM, withSavepoint)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently_, race_, withAsync)
import Control.Concurrent.MVar (MVar, isEmptyMVar, readMVar)
import Control.Exception (SomeAsyncException (..), SomeException, displayException, fromException, throwIO, try)
import Control.Monad (forever, void)
import Data.Aeson (FromJSON, Result (..), ToJSON (..), Value, fromJSON, object, (.=))
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Pool (Pool, withResource)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Database.Persist.Postgresql (SqlBackend)
import Database.PostgreSQL.Simple (Only (..), Query)
import Database.PostgreSQL.Simple qualified as PG
import Framework.Data.Tx (extractSimpleConn, withTxPgConn)

newtype JobId = JobId { unJobId :: Int64 } deriving stock (Eq, Ord, Show)
data EnqueueResult = Enqueued !JobId | AlreadyEnqueued !Text deriving stock (Eq, Show)
newtype EnqueueError = EnqueueSqlError Text deriving stock (Eq, Show)
data JobOutcome = JobSucceeded | JobRetryableFailure !Text | JobPermanentFailure !Text deriving stock (Eq, Show)

class (ToJSON j, FromJSON j) => IsJob j where
  jobTypeName :: Proxy j -> Text
  currentPayloadVersion :: Proxy j -> Int
  jobIdempotencyKey :: j -> Maybe Text
  jobQueueName :: Proxy j -> Text
  jobQueueName _ = "default"
  jobMaxAttempts :: Proxy j -> Int
  jobMaxAttempts _ = 5

data ClaimedJob = ClaimedJob
  { jobId          :: !JobId
  , jobType        :: !Text
  , payloadVersion :: !Int
  , payload        :: !Value
  , idempotencyKey :: !(Maybe Text)
  , attempts       :: !Int
  , maxAttempts    :: !Int
  } deriving stock (Eq, Show)

data FailedJobRecord = FailedJobRecord
  { jobId     :: !JobId
  , jobType   :: !Text
  , attempts  :: !Int
  , lastError :: !(Maybe Value)
  , failedAt  :: !(Maybe UTCTime)
  } deriving stock (Eq, Show)

data WorkerConfig = WorkerConfig
  { queueName           :: !Text
  , workerId            :: !Text
  , maxConcurrency      :: !Int
  , leaseSeconds        :: !Double
  , heartbeatSeconds    :: !Double
  , pollIntervalMs      :: !Int
  , baseBackoffSeconds  :: !Double
  , drainTimeoutSeconds :: !Double
  } deriving stock (Eq, Show)

defaultWorkerConfig :: WorkerConfig
defaultWorkerConfig = WorkerConfig "default" "spike-worker" 4 30.0 10.0 100 1.0 5.0

newtype JobRegistry = JobRegistry (Map Text (Value -> AppM JobOutcome))
instance Semigroup JobRegistry where JobRegistry a <> JobRegistry b = JobRegistry (Map.union a b)
instance Monoid JobRegistry where mempty = JobRegistry Map.empty

registerJob :: forall j. IsJob j => (j -> AppM JobOutcome) -> JobRegistry -> JobRegistry
registerJob handler (JobRegistry m) =
  let wrapped raw = case fromJSON @j raw of
        Error err -> pure (JobPermanentFailure ("Payload decode failed: " <> T.pack err))
        Success j -> handler j
   in JobRegistry (Map.insert (jobTypeName (Proxy @j)) wrapped m)

insertJobRow :: forall j. IsJob j => Text -> Query -> j -> TxM (Either EnqueueError (Maybe JobId))
insertJobRow spLabel sqlQuery job =
  withSavepoint spLabel . withTxPgConn $ \conn -> do
    let qName = jobQueueName (Proxy @j)
        params = (qName, jobTypeName (Proxy @j), currentPayloadVersion (Proxy @j), toJSON job, jobIdempotencyKey job, jobMaxAttempts (Proxy @j))
    res <- try @PG.SqlError (PG.query conn sqlQuery params)
    case res of
      Left sqlErr -> pure (Left (EnqueueSqlError (T.pack (displayException sqlErr))))
      Right (Only jid : _) -> do
        _ <- PG.query conn "SELECT pg_notify('job_queue', ?)" (Only qName) :: IO [Only ()]
        pure (Right (Just (JobId jid)))
      Right [] -> pure (Right Nothing)

enqueue :: forall j. IsJob j => j -> TxM (Either EnqueueError EnqueueResult)
enqueue job =
  fmap (maybe (AlreadyEnqueued (fromMaybe "" (jobIdempotencyKey job))) Enqueued)
    <$> insertJobRow "job_enqueue" enqueueIdempotentSql job

enqueueStrict :: forall j. IsJob j => j -> TxM (Either EnqueueError JobId)
enqueueStrict job =
  (>>= maybe (Left (EnqueueSqlError "Insert did not return job id")) Right)
    <$> insertJobRow "job_enqueue_strict" enqueueStrictSql job

enqueue_ :: forall j. IsJob j => j -> TxM (Either EnqueueError ())
enqueue_ job = fmap (const ()) <$> enqueue job

withPoolConn :: Pool SqlBackend -> (PG.Connection -> IO a) -> IO a
withPoolConn pool action = withResource pool (\backend -> extractSimpleConn backend >>= action)

claimNextJob :: Pool SqlBackend -> WorkerConfig -> Text -> IO (Maybe ClaimedJob)
claimNextJob pool cfg workerTag = withPoolConn pool $ \conn -> do
  rows <- PG.query conn claimSql (cfg.queueName, workerTag, cfg.leaseSeconds)
  pure $ case rows of
    [(jid, jType, pVer, rawPayload, idem, att, maxAtt)] ->
      Just (ClaimedJob (JobId jid) jType pVer rawPayload idem att maxAtt)
    _ -> Nothing

executeClaimedJob :: AppEnv -> Pool SqlBackend -> WorkerConfig -> JobRegistry -> Text -> ClaimedJob -> IO ()
executeClaimedJob env pool cfg (JobRegistry handlers) workerTag claimed = do
  let hbMicros = max 50_000 (round (cfg.heartbeatSeconds * 1_000_000))
      heartbeatLoop = forever $ do
        threadDelay hbMicros
        void . withPoolConn pool $ \conn -> PG.execute conn renewLeaseSql (cfg.leaseSeconds, claimed.jobId.unJobId, workerTag)
      runHandler = case Map.lookup claimed.jobType handlers of
        Nothing -> pure (JobPermanentFailure ("Unregistered job type: " <> claimed.jobType))
        Just fn -> do
          res <- try (runAppM env (fn claimed.payload))
          case res of
            Right outcome -> pure outcome
            Left (ex :: SomeException)
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure (JobRetryableFailure (T.pack (displayException ex)))
      errPayload msg perm =
        object ["error" .= msg, "attempt" .= claimed.attempts, "maxAttempts" .= claimed.maxAttempts, "permanent" .= perm]
  outcome <- withAsync heartbeatLoop (\_ -> runHandler)
  void . withPoolConn pool $ \conn -> case outcome of
    JobSucceeded            -> PG.execute conn completeSql (claimed.jobId.unJobId, workerTag)
    JobRetryableFailure msg -> PG.execute conn retryOrFailSql (cfg.baseBackoffSeconds, errPayload msg False, claimed.jobId.unJobId, workerTag)
    JobPermanentFailure msg -> PG.execute conn permanentFailSql (errPayload msg True, claimed.jobId.unJobId, workerTag)

runWorkerOnce :: AppEnv -> WorkerConfig -> JobRegistry -> IO Bool
runWorkerOnce env cfg registry = do
  pool <- maybe (throwIO MissingDatabasePool) pure env.dbPool
  claimNextJob pool cfg cfg.workerId >>= maybe (pure False) (\job -> executeClaimedJob env pool cfg registry cfg.workerId job >> pure True)

runWorkerWithShutdown :: AppEnv -> WorkerConfig -> JobRegistry -> MVar () -> IO ()
runWorkerWithShutdown env cfg registry stopFlag = do
  pool <- maybe (throwIO MissingDatabasePool) pure env.dbPool
  let slots = [1 .. max 1 cfg.maxConcurrency]
      pollMicros = max 10_000 (cfg.pollIntervalMs * 1000)
      drainMicros = max 100_000 (round (cfg.drainTimeoutSeconds * 1_000_000))
      drainWaiter = readMVar stopFlag >> threadDelay drainMicros
      workerSlot idx =
        let tag = cfg.workerId <> ":" <> T.pack (show idx)
            loop = do
              stopping <- not <$> isEmptyMVar stopFlag
              if stopping
                then pure ()
                else do
                  mJob <- claimNextJob pool cfg tag
                  case mJob of
                    Just job -> executeClaimedJob env pool cfg registry tag job >> loop
                    Nothing  -> race_ (readMVar stopFlag) (threadDelay pollMicros) >> loop
         in loop
  race_ drainWaiter (mapConcurrently_ workerSlot slots)

listFailedJobs :: Pool SqlBackend -> IO [FailedJobRecord]
listFailedJobs pool = withPoolConn pool $ \conn ->
  map (\(jid, jt, att, lErr, fAt) -> FailedJobRecord (JobId jid) jt att lErr fAt) <$> PG.query_ conn listFailedSql

enqueueIdempotentSql, enqueueStrictSql, claimSql, renewLeaseSql, completeSql, retryOrFailSql, permanentFailSql, listFailedSql :: Query
enqueueIdempotentSql =
  "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, idempotency_key, max_attempts) \
  \VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING RETURNING id"
enqueueStrictSql =
  "INSERT INTO job_queue (queue_name, job_type, payload_version, payload, idempotency_key, max_attempts) \
  \VALUES (?, ?, ?, ?, ?, ?) RETURNING id"
claimSql =
  "WITH next_job AS (SELECT id FROM job_queue WHERE queue_name = ? \
  \AND ((status IN ('queued', 'retry') AND run_at <= now()) \
  \  OR (status = 'locked' AND lease_expires_at IS NOT NULL AND lease_expires_at <= now())) \
  \ORDER BY run_at ASC, id ASC LIMIT 1 FOR UPDATE SKIP LOCKED) \
  \UPDATE job_queue AS q SET status = 'locked', attempts = q.attempts + 1, locked_at = now(), locked_by = ?, \
  \lease_expires_at = now() + (? * interval '1 second'), updated_at = now() \
  \FROM next_job WHERE q.id = next_job.id \
  \RETURNING q.id, q.job_type, q.payload_version, q.payload, q.idempotency_key, q.attempts, q.max_attempts"
renewLeaseSql =
  "UPDATE job_queue SET lease_expires_at = now() + (? * interval '1 second'), updated_at = now() \
  \WHERE id = ? AND status = 'locked' AND locked_by = ?"
completeSql =
  "UPDATE job_queue SET status = 'completed', completed_at = now(), \
  \locked_at = NULL, locked_by = NULL, lease_expires_at = NULL, updated_at = now() WHERE id = ? AND locked_by = ?"
retryOrFailSql =
  "UPDATE job_queue SET status = CASE WHEN attempts >= max_attempts THEN 'failed' ELSE 'retry' END, \
  \run_at = CASE WHEN attempts >= max_attempts THEN run_at ELSE now() + (? * power(2, GREATEST(0, attempts - 1)) * interval '1 second') END, \
  \failed_at = CASE WHEN attempts >= max_attempts THEN now() ELSE NULL END, \
  \locked_at = NULL, locked_by = NULL, lease_expires_at = NULL, last_error = ?, updated_at = now() WHERE id = ? AND locked_by = ?"
permanentFailSql =
  "UPDATE job_queue SET status = 'failed', failed_at = now(), \
  \locked_at = NULL, locked_by = NULL, lease_expires_at = NULL, last_error = ?, updated_at = now() WHERE id = ? AND locked_by = ?"
listFailedSql =
  "SELECT id, job_type, attempts, last_error, failed_at FROM job_queue WHERE status = 'failed' ORDER BY failed_at DESC, id DESC"
