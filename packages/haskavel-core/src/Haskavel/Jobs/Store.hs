module Haskavel.Jobs.Store (
  ClaimedJob (..),
  ReclaimSummary (..),
  enqueueRawJobTx,
  claimNextJobPg,
  renewJobLeasePg,
  renewJobLeaseAttemptPg,
  reclaimExpiredLeasesPg,
  completeJobPg,
  completeJobAttemptPg,
  scheduleJobRetryPg,
  scheduleJobRetryAttemptPg,
  markJobFailedPg,
  markJobFailedAttemptPg,
  listFailedJobsPg,
  retryFailedJobPg,
  retryAllFailedJobsPg,
) where

import Control.Exception (throwIO)
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAsciiLower, isDigit, ord)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, formatTime)
import Database.Persist.Sql (PersistValue (..), Single (..), SqlBackend, rawExecute, rawSql)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Database.PostgreSQL.Simple.Types (PGArray (..))
import Haskavel.Data.Tx.Internal (
  TxBackendHandle (..),
  TxEnv (..),
  TxInfrastructureError (..),
  TxM (..),
  resolveTxBackendHandle,
 )
import Haskavel.Jobs.Types (
  EnqueueOptions (..),
  JobEnvelope (..),
  JobError (..),
  JobFailureRecord,
  JobId (..),
  jobStatusFromText,
  parseJobIdInt64,
 )

data ClaimedJob = ClaimedJob
  { cjId :: !JobId
  , cjRowId :: !Int64
  , cjQueueName :: !Text
  , cjJobType :: !Text
  , cjPayloadVersion :: !Int
  , cjPayload :: !Value
  , cjIdempotencyKey :: !(Maybe Text)
  , cjCorrelationId :: !(Maybe Text)
  , cjAttempts :: !Int
  , cjMaxAttempts :: !Int
  , cjTimeoutSeconds :: !Int
  , cjRunAt :: !UTCTime
  , cjLockedAt :: !UTCTime
  , cjLockedBy :: !Text
  , cjLeaseExpiresAt :: !UTCTime
  }
  deriving stock (Eq, Show)

data ReclaimSummary = ReclaimSummary
  { rsQuarantinedExpiredCount :: !Int
  , rsQuarantinedJobIds :: ![JobId]
  }
  deriving stock (Eq, Show)

data ClaimedJobRow = ClaimedJobRow
  { cjrId :: !Int64
  , cjrQueueName :: !Text
  , cjrJobType :: !Text
  , cjrPayloadVersion :: !Int
  , cjrPayloadText :: !Text
  , cjrIdempotencyKey :: !(Maybe Text)
  , cjrCorrelationId :: !(Maybe Text)
  , cjrAttempts :: !Int
  , cjrMaxAttempts :: !Int
  , cjrTimeoutSeconds :: !Int
  , cjrRunAt :: !UTCTime
  , cjrLockedAt :: !UTCTime
  , cjrLockedBy :: !Text
  , cjrLeaseExpiresAt :: !UTCTime
  }

instance FromRow ClaimedJobRow where
  fromRow =
    ClaimedJobRow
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

data JobEnvelopeRow = JobEnvelopeRow
  { jerId :: !Int64
  , jerQueue :: !Text
  , jerJobType :: !Text
  , jerPayloadVersion :: !Int
  , jerPayloadText :: !Text
  , jerIdempotencyKey :: !(Maybe Text)
  , jerCorrelationId :: !(Maybe Text)
  , jerStatusText :: !Text
  , jerAttempts :: !Int
  , jerMaxAttempts :: !Int
  , jerTimeoutSeconds :: !Int
  , jerRunAt :: !UTCTime
  , jerLockedAt :: !(Maybe UTCTime)
  , jerLockedBy :: !(Maybe Text)
  , jerLeaseExpiresAt :: !(Maybe UTCTime)
  , jerLastErrorText :: !(Maybe Text)
  , jerCompletedAt :: !(Maybe UTCTime)
  , jerFailedAt :: !(Maybe UTCTime)
  , jerCreatedAt :: !UTCTime
  , jerUpdatedAt :: !UTCTime
  }

instance FromRow JobEnvelopeRow where
  fromRow =
    JobEnvelopeRow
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

hasControlChar :: Text -> Bool
hasControlChar = T.any (\c -> let code = ord c in code < 0x20 || code == 0x7f)

isValidQueueName :: Text -> Bool
isValidQueueName q =
  not (T.null q)
    && T.length q <= 64
    && T.all (\c -> isAsciiLower c || isDigit c || c == '_' || c == '.' || c == ':' || c == '-') q

validateOptionalToken :: Text -> Maybe Text -> Either JobError (Maybe Text)
validateOptionalToken _ Nothing = Right Nothing
validateOptionalToken fieldLabel (Just raw)
  | hasControlChar raw =
      Left (JobInvalidOption (fieldLabel <> " must not contain control characters"))
  | otherwise =
      let trimmed = T.strip raw
       in if T.null trimmed
            then Left (JobInvalidOption (fieldLabel <> " must not be blank"))
            else
              if T.length trimmed > 255
                then Left (JobInvalidOption (fieldLabel <> " exceeds 255 characters"))
                else Right (Just trimmed)

validatePayloadVersionConsistency :: Int -> Value -> Either JobError ()
validatePayloadVersionConsistency expectedVer (Object km) =
  case KM.lookup "payloadVersion" km of
    Nothing -> Right ()
    Just verVal ->
      case Aeson.fromJSON @Int verVal of
        Aeson.Success embeddedVer
          | embeddedVer == expectedVer -> Right ()
          | otherwise ->
              Left
                ( JobInvalidOption
                    ( "Payload payloadVersion ("
                        <> T.pack (show embeddedVer)
                        <> ") does not match jobPayloadVersion ("
                        <> T.pack (show expectedVer)
                        <> ")"
                    )
                )
        Aeson.Error _ ->
          Left (JobInvalidOption "Payload payloadVersion field must be an integer")
validatePayloadVersionConsistency _ _ = Right ()

reconcilePayloadIdempotencyKey :: Maybe Text -> Value -> Either JobError (Maybe Text)
reconcilePayloadIdempotencyKey mOptKey (Object km) =
  case KM.lookup "idempotencyKey" km of
    Nothing -> Right mOptKey
    Just Null -> Right mOptKey
    Just (String rawEmbedded) -> do
      mEmbedded <- validateOptionalToken "payload.idempotencyKey" (Just rawEmbedded)
      case (mOptKey, mEmbedded) of
        (Nothing, Just emb) -> Right (Just emb)
        (Just opt, Just emb)
          | opt == emb -> Right (Just opt)
          | otherwise ->
              Left
                ( JobInvalidOption
                    ( "Payload idempotencyKey ("
                        <> emb
                        <> ") does not match enqIdempotencyKey ("
                        <> opt
                        <> ")"
                    )
                )
        _ -> Right mOptKey
    Just _ -> Left (JobInvalidOption "Payload idempotencyKey field must be a string")
reconcilePayloadIdempotencyKey mOptKey _ = Right mOptKey

data ValidatedEnqueue = ValidatedEnqueue
  { veQueue :: !Text
  , veJobType :: !Text
  , vePayloadVersion :: !Int
  , vePayloadBytes :: !ByteString
  , veIdempotencyKey :: !(Maybe Text)
  , veCorrelationId :: !(Maybe Text)
  , veMaxAttempts :: !Int
  , veTimeoutSeconds :: !Int
  , veRunAt :: !(Maybe UTCTime)
  , veDelaySeconds :: !Double
  }

validateEnqueue ::
  Text ->
  Text ->
  Int ->
  Value ->
  EnqueueOptions ->
  Int ->
  Int ->
  Either JobError ValidatedEnqueue
validateEnqueue defaultQueue rawJobType payloadVer payloadVal opts defMaxAttempts defTimeout = do
  let effectiveQueue = T.strip (fromMaybe defaultQueue opts.enqQueue)
      effectiveJobType = T.strip rawJobType
      effectiveMaxAttempts = fromMaybe defMaxAttempts opts.enqMaxAttempts
      effectiveTimeout = fromMaybe defTimeout opts.enqTimeoutSeconds
  if not (isValidQueueName effectiveQueue)
    then Left (JobInvalidOption ("Invalid queue name: " <> effectiveQueue))
    else pure ()
  if T.null effectiveJobType || hasControlChar effectiveJobType || T.length effectiveJobType > 128
    then Left (JobInvalidOption ("Invalid job type: " <> rawJobType))
    else pure ()
  if payloadVer < 1
    then Left (JobInvalidOption ("payloadVersion must be >= 1, got " <> T.pack (show payloadVer)))
    else pure ()
  if effectiveMaxAttempts < 1
    then
      Left (JobInvalidOption ("maxAttempts must be >= 1, got " <> T.pack (show effectiveMaxAttempts)))
    else pure ()
  if effectiveTimeout < 1
    then Left (JobInvalidOption ("timeoutSeconds must be >= 1, got " <> T.pack (show effectiveTimeout)))
    else pure ()
  validatePayloadVersionConsistency payloadVer payloadVal
  optIdemKey <- validateOptionalToken "idempotencyKey" opts.enqIdempotencyKey
  idemKey <- reconcilePayloadIdempotencyKey optIdemKey payloadVal
  corrId <- validateOptionalToken "correlationId" opts.enqCorrelationId
  (mRunAt, delaySecs) <-
    case (opts.enqDelay, opts.enqRunAt) of
      (Just _, Just _) ->
        Left (JobInvalidOption "enqDelay and enqRunAt are mutually exclusive")
      (Just d, Nothing)
        | d < 0 -> Left (JobInvalidOption "enqDelay must be >= 0")
        | otherwise -> Right (Nothing, realToFrac d)
      (Nothing, Just ts) -> Right (Just ts, 0.0)
      (Nothing, Nothing) -> Right (Nothing, 0.0)
  pure
    ValidatedEnqueue
      { veQueue = effectiveQueue
      , veJobType = effectiveJobType
      , vePayloadVersion = payloadVer
      , vePayloadBytes = LBS.toStrict (Aeson.encode payloadVal)
      , veIdempotencyKey = idemKey
      , veCorrelationId = corrId
      , veMaxAttempts = effectiveMaxAttempts
      , veTimeoutSeconds = effectiveTimeout
      , veRunAt = mRunAt
      , veDelaySeconds = delaySecs
      }

-- | Atomic single-connection enqueue inside TxM (works on BOTH PostgreSQL 16 and SQLite 3).
enqueueRawJobTx ::
  Text ->
  Text ->
  Int ->
  Value ->
  EnqueueOptions ->
  Int ->
  Int ->
  TxM (Either JobError JobId)
enqueueRawJobTx defaultQueue jobType payloadVer payloadVal opts defMaxAttempts defTimeout =
  case validateEnqueue defaultQueue jobType payloadVer payloadVal opts defMaxAttempts defTimeout of
    Left err -> pure (Left err)
    Right ve ->
      TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> enqueueRawJobPostgres conn ve
          TxSqlite -> enqueueRawJobSqlite txEnv ve

enqueueRawJobPostgres :: PG.Connection -> ValidatedEnqueue -> IO (Either JobError JobId)
enqueueRawJobPostgres conn ve = do
  inserted <-
    PG.query
      conn
      "INSERT INTO job_queue (\
      \  queue_name, job_type, payload_version, payload, \
      \  idempotency_key, correlation_id, max_attempts, timeout_seconds, run_at\
      \) \
      \VALUES (\
      \  ?, ?, ?, ?::jsonb, ?, ?, ?, ?, \
      \  COALESCE(?::timestamptz, now() + make_interval(secs => ?))\
      \) \
      \ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING \
      \RETURNING id"
      ( ve.veQueue
      , ve.veJobType
      , ve.vePayloadVersion
      , ve.vePayloadBytes
      , ve.veIdempotencyKey
      , ve.veCorrelationId
      , ve.veMaxAttempts
      , ve.veTimeoutSeconds
      , ve.veRunAt
      , ve.veDelaySeconds
      ) ::
      IO [Only Int64]
  case inserted of
    [Only jid] -> pure (Right (JobId (T.pack (show jid))))
    _ ->
      case ve.veIdempotencyKey of
        Nothing -> pure (Left (JobStoreError "INSERT INTO job_queue returned no id"))
        Just key -> do
          existing <-
            PG.query
              conn
              "SELECT id FROM job_queue WHERE idempotency_key = ? LIMIT 1"
              (Only key) ::
              IO [Only Int64]
          case existing of
            [Only jid] -> pure (Right (JobId (T.pack (show jid))))
            _ ->
              pure
                ( Left
                    ( JobStoreError
                        ("Failed to resolve deduplicated job_queue id for key: " <> key)
                    )
                )

formatSqliteUtc :: UTCTime -> Text
formatSqliteUtc ts =
  let base = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" ts)
      frac = T.pack (formatTime defaultTimeLocale "%q" ts)
      ms = T.take 3 (frac <> "000")
   in base <> "." <> ms <> "Z"

enqueueRawJobSqlite :: TxEnv -> ValidatedEnqueue -> IO (Either JobError JobId)
enqueueRawJobSqlite txEnv ve =
  flip runReaderT txEnv.sqlBackend $ do
    let payloadTxt = TE.decodeUtf8Lenient ve.vePayloadBytes
        runAtParam = maybe PersistNull (PersistText . formatSqliteUtc) ve.veRunAt
        delayTxt = T.pack (show ve.veDelaySeconds)
    rawExecute
      "INSERT INTO job_queue (\
      \  queue_name, job_type, payload_version, payload, \
      \  idempotency_key, correlation_id, max_attempts, timeout_seconds, run_at\
      \) \
      \VALUES (\
      \  ?, ?, ?, ?, ?, ?, ?, ?, \
      \  COALESCE(?, strftime('%Y-%m-%dT%H:%M:%fZ', 'now', '+' || ? || ' seconds'))\
      \) \
      \ON CONFLICT (idempotency_key) WHERE idempotency_key IS NOT NULL DO NOTHING"
      [ PersistText ve.veQueue
      , PersistText ve.veJobType
      , PersistInt64 (fromIntegral ve.vePayloadVersion)
      , PersistText payloadTxt
      , maybe PersistNull PersistText ve.veIdempotencyKey
      , maybe PersistNull PersistText ve.veCorrelationId
      , PersistInt64 (fromIntegral ve.veMaxAttempts)
      , PersistInt64 (fromIntegral ve.veTimeoutSeconds)
      , runAtParam
      , PersistText delayTxt
      ]
    rows <-
      case ve.veIdempotencyKey of
        Just key ->
          rawSql
            "SELECT id FROM job_queue WHERE idempotency_key = ? LIMIT 1"
            [PersistText key] ::
            ReaderT SqlBackend IO [Single Int64]
        Nothing ->
          rawSql "SELECT last_insert_rowid()" [] :: ReaderT SqlBackend IO [Single Int64]
    case rows of
      [Single jid] -> pure (Right (JobId (T.pack (show jid))))
      _ -> pure (Left (JobStoreError "Failed to resolve job_queue id in SQLite"))

sqliteQueueGuardMessage :: Text
sqliteQueueGuardMessage =
  "Queue worker operations require PostgreSQL 16 (SKIP LOCKED and multi-worker leases are unsupported on SQLite)"

withPgConn :: Pool SqlBackend -> (PG.Connection -> IO a) -> IO a
withPgConn pool action = do
  res <- withResource pool $ \backend -> do
    handle <- resolveTxBackendHandle backend
    case handle of
      TxPostgres conn -> Right <$> action conn
      TxSqlite -> pure (Left (PostgresOnlyOperationInSqlite sqliteQueueGuardMessage))
  either throwIO pure res

requireJobRowId :: JobId -> IO Int64
requireJobRowId jid = either throwIO pure (parseJobIdInt64 jid)

decodeStoredJson :: Text -> Text -> IO Value
decodeStoredJson label raw =
  case Aeson.eitherDecodeStrict' @Value (TE.encodeUtf8 raw) of
    Right val -> pure val
    Left err -> throwIO (JobStoreError ("Failed to parse stored JSON in " <> label <> ": " <> T.pack err))

claimNextJobPg :: Pool SqlBackend -> [Text] -> Text -> NominalDiffTime -> IO (Maybe ClaimedJob)
claimNextJobPg pool queues workerId leaseSeconds =
  withPgConn pool $ \conn ->
    if null queues
      then pure Nothing
      else do
        let leaseSecsDouble :: Double
            leaseSecsDouble = max 1.0 (realToFrac leaseSeconds)
        rows <-
          PG.query
            conn
            "WITH candidate AS (\
            \  SELECT id \
            \  FROM job_queue \
            \  WHERE queue_name = ANY(?::text[]) \
            \    AND (\
            \      (status IN ('queued', 'retry') AND run_at <= now()) \
            \      OR (\
            \        status = 'locked' \
            \        AND lease_expires_at IS NOT NULL \
            \        AND lease_expires_at <= now() \
            \        AND attempts < max_attempts\
            \      )\
            \    ) \
            \  ORDER BY \
            \    CASE WHEN status = 'locked' THEN 0 ELSE 1 END ASC, \
            \    COALESCE(lease_expires_at, run_at) ASC, \
            \    id ASC \
            \  LIMIT 1 \
            \  FOR UPDATE SKIP LOCKED\
            \) \
            \UPDATE job_queue AS q \
            \SET status = 'locked', \
            \    attempts = q.attempts + 1, \
            \    locked_at = now(), \
            \    locked_by = ?, \
            \    lease_expires_at = now() + make_interval(secs => ?), \
            \    updated_at = now() \
            \FROM candidate \
            \WHERE q.id = candidate.id \
            \RETURNING \
            \  q.id, q.queue_name, q.job_type, q.payload_version, \
            \  q.payload::text, q.idempotency_key, q.correlation_id, \
            \  q.attempts, q.max_attempts, q.timeout_seconds, \
            \  q.run_at, q.locked_at, q.locked_by, q.lease_expires_at"
            (PGArray queues, workerId, leaseSecsDouble) ::
            IO [ClaimedJobRow]
        case rows of
          [] -> pure Nothing
          (r : _) -> do
            payloadVal <- decodeStoredJson "job_queue.payload" r.cjrPayloadText
            pure
              ( Just
                  ClaimedJob
                    { cjId = JobId (T.pack (show r.cjrId))
                    , cjRowId = r.cjrId
                    , cjQueueName = r.cjrQueueName
                    , cjJobType = r.cjrJobType
                    , cjPayloadVersion = r.cjrPayloadVersion
                    , cjPayload = payloadVal
                    , cjIdempotencyKey = r.cjrIdempotencyKey
                    , cjCorrelationId = r.cjrCorrelationId
                    , cjAttempts = r.cjrAttempts
                    , cjMaxAttempts = r.cjrMaxAttempts
                    , cjTimeoutSeconds = r.cjrTimeoutSeconds
                    , cjRunAt = r.cjrRunAt
                    , cjLockedAt = r.cjrLockedAt
                    , cjLockedBy = r.cjrLockedBy
                    , cjLeaseExpiresAt = r.cjrLeaseExpiresAt
                    }
              )

renewJobLeasePg :: Pool SqlBackend -> JobId -> Text -> NominalDiffTime -> IO Bool
renewJobLeasePg pool jobId workerId leaseSeconds =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let leaseSecsDouble :: Double
        leaseSecsDouble = max 1.0 (realToFrac leaseSeconds)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET lease_expires_at = now() + make_interval(secs => ?), \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ?"
        (leaseSecsDouble, rowId, workerId)
    pure (affected == 1)

renewJobLeaseAttemptPg :: Pool SqlBackend -> JobId -> Text -> Int -> NominalDiffTime -> IO Bool
renewJobLeaseAttemptPg pool jobId workerId attempt leaseSeconds =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let leaseSecsDouble :: Double
        leaseSecsDouble = max 1.0 (realToFrac leaseSeconds)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET lease_expires_at = now() + make_interval(secs => ?), \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ? \
        \  AND attempts = ?"
        (leaseSecsDouble, rowId, workerId, attempt)
    pure (affected == 1)

reclaimExpiredLeasesPg :: Pool SqlBackend -> [Text] -> IO ReclaimSummary
reclaimExpiredLeasesPg pool queues =
  withPgConn pool $ \conn ->
    if null queues
      then pure (ReclaimSummary 0 [])
      else do
        rows <-
          PG.query
            conn
            "WITH exhausted AS (\
            \  SELECT id, attempts, max_attempts, locked_by \
            \  FROM job_queue \
            \  WHERE queue_name = ANY(?::text[]) \
            \    AND status = 'locked' \
            \    AND lease_expires_at IS NOT NULL \
            \    AND lease_expires_at <= now() \
            \    AND attempts >= max_attempts \
            \  ORDER BY lease_expires_at ASC, id ASC \
            \  LIMIT 100 \
            \  FOR UPDATE SKIP LOCKED\
            \) \
            \UPDATE job_queue AS q \
            \SET status = 'failed', \
            \    failed_at = now(), \
            \    locked_at = NULL, \
            \    locked_by = NULL, \
            \    lease_expires_at = NULL, \
            \    last_error = jsonb_build_object(\
            \      'kind', 'lease_expired_exhausted', \
            \      'message', 'Worker lease expired after reaching max_attempts; quarantined by reclaim sweep', \
            \      'attempt', exhausted.attempts, \
            \      'maxAttempts', exhausted.max_attempts, \
            \      'workerId', COALESCE(exhausted.locked_by, 'unknown'), \
            \      'failedAt', to_char(now() AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.US\"Z\"')\
            \    ), \
            \    updated_at = now() \
            \FROM exhausted \
            \WHERE q.id = exhausted.id \
            \RETURNING q.id"
            (Only (PGArray queues)) ::
            IO [Only Int64]
        let jids = [JobId (T.pack (show n)) | Only n <- rows]
        pure
          ReclaimSummary
            { rsQuarantinedExpiredCount = length jids
            , rsQuarantinedJobIds = jids
            }

completeJobPg :: Pool SqlBackend -> JobId -> Text -> IO Bool
completeJobPg pool jobId workerId =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'completed', \
        \    completed_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = NULL, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ?"
        (rowId, workerId)
    pure (affected == 1)

completeJobAttemptPg :: Pool SqlBackend -> JobId -> Text -> Int -> IO Bool
completeJobAttemptPg pool jobId workerId attempt =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'completed', \
        \    completed_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = NULL, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ? \
        \  AND attempts = ?"
        (rowId, workerId, attempt)
    pure (affected == 1)

scheduleJobRetryPg ::
  Pool SqlBackend -> JobId -> Text -> NominalDiffTime -> JobFailureRecord -> IO Bool
scheduleJobRetryPg pool jobId workerId delaySeconds failureRec =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let delayDouble :: Double
        delayDouble = max 0.0 (realToFrac delaySeconds)
        errBytes = LBS.toStrict (Aeson.encode failureRec)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'retry', \
        \    run_at = now() + make_interval(secs => ?), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = ?::jsonb, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ?"
        (delayDouble, errBytes, rowId, workerId)
    pure (affected == 1)

scheduleJobRetryAttemptPg ::
  Pool SqlBackend -> JobId -> Text -> Int -> NominalDiffTime -> JobFailureRecord -> IO Bool
scheduleJobRetryAttemptPg pool jobId workerId attempt delaySeconds failureRec =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let delayDouble :: Double
        delayDouble = max 0.0 (realToFrac delaySeconds)
        errBytes = LBS.toStrict (Aeson.encode failureRec)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'retry', \
        \    run_at = now() + make_interval(secs => ?), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = ?::jsonb, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ? \
        \  AND attempts = ?"
        (delayDouble, errBytes, rowId, workerId, attempt)
    pure (affected == 1)

markJobFailedPg :: Pool SqlBackend -> JobId -> Text -> JobFailureRecord -> IO Bool
markJobFailedPg pool jobId workerId failureRec =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let errBytes = LBS.toStrict (Aeson.encode failureRec)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'failed', \
        \    failed_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = ?::jsonb, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ?"
        (errBytes, rowId, workerId)
    pure (affected == 1)

markJobFailedAttemptPg :: Pool SqlBackend -> JobId -> Text -> Int -> JobFailureRecord -> IO Bool
markJobFailedAttemptPg pool jobId workerId attempt failureRec =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    let errBytes = LBS.toStrict (Aeson.encode failureRec)
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'failed', \
        \    failed_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    last_error = ?::jsonb, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'locked' \
        \  AND locked_by = ? \
        \  AND attempts = ?"
        (errBytes, rowId, workerId, attempt)
    pure (affected == 1)

listFailedJobsPg :: Pool SqlBackend -> Maybe Text -> Int -> IO [JobEnvelope]
listFailedJobsPg pool mQueue rawLimit =
  withPgConn pool $ \conn -> do
    let lim = max 1 (min 500 rawLimit)
    rows <-
      PG.query
        conn
        "SELECT id, queue_name, job_type, payload_version, payload::text, \
        \       idempotency_key, correlation_id, status, attempts, max_attempts, \
        \       timeout_seconds, run_at, locked_at, locked_by, lease_expires_at, \
        \       last_error::text, completed_at, failed_at, created_at, updated_at \
        \FROM job_queue \
        \WHERE status = 'failed' \
        \  AND (?::text IS NULL OR queue_name = ?) \
        \ORDER BY failed_at DESC, id DESC \
        \LIMIT ?"
        (mQueue, mQueue, lim) ::
        IO [JobEnvelopeRow]
    traverse decodeEnvelopeRow rows

decodeEnvelopeRow :: JobEnvelopeRow -> IO JobEnvelope
decodeEnvelopeRow r = do
  statusVal <-
    either (throwIO . JobStoreError) pure (jobStatusFromText r.jerStatusText)
  payloadVal <- decodeStoredJson "job_queue.payload" r.jerPayloadText
  mErrVal <- traverse (decodeStoredJson "job_queue.last_error") r.jerLastErrorText
  pure
    JobEnvelope
      { jobEnvId = JobId (T.pack (show r.jerId))
      , jobEnvQueue = r.jerQueue
      , jobEnvType = r.jerJobType
      , jobEnvPayloadVersion = r.jerPayloadVersion
      , jobEnvPayload = payloadVal
      , jobEnvIdempotencyKey = r.jerIdempotencyKey
      , jobEnvCorrelationId = r.jerCorrelationId
      , jobEnvStatus = statusVal
      , jobEnvAttempts = r.jerAttempts
      , jobEnvMaxAttempts = r.jerMaxAttempts
      , jobEnvTimeoutSeconds = r.jerTimeoutSeconds
      , jobEnvRunAt = r.jerRunAt
      , jobEnvLockedAt = r.jerLockedAt
      , jobEnvLockedBy = r.jerLockedBy
      , jobEnvLeaseExpiresAt = r.jerLeaseExpiresAt
      , jobEnvLastError = mErrVal
      , jobEnvCompletedAt = r.jerCompletedAt
      , jobEnvFailedAt = r.jerFailedAt
      , jobEnvCreatedAt = r.jerCreatedAt
      , jobEnvUpdatedAt = r.jerUpdatedAt
      }

retryFailedJobPg :: Pool SqlBackend -> JobId -> IO Bool
retryFailedJobPg pool jobId =
  withPgConn pool $ \conn -> do
    rowId <- requireJobRowId jobId
    affected <-
      PG.execute
        conn
        "UPDATE job_queue \
        \SET status = 'queued', \
        \    attempts = 0, \
        \    run_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    failed_at = NULL, \
        \    last_error = NULL, \
        \    updated_at = now() \
        \WHERE id = ? \
        \  AND status = 'failed'"
        (Only rowId)
    pure (affected == 1)

retryAllFailedJobsPg :: Pool SqlBackend -> IO [JobId]
retryAllFailedJobsPg pool =
  withPgConn pool $ \conn -> do
    rows <-
      PG.query_
        conn
        "UPDATE job_queue \
        \SET status = 'queued', \
        \    attempts = 0, \
        \    run_at = now(), \
        \    locked_at = NULL, \
        \    locked_by = NULL, \
        \    lease_expires_at = NULL, \
        \    failed_at = NULL, \
        \    last_error = NULL, \
        \    updated_at = now() \
        \WHERE status = 'failed' \
        \RETURNING id" ::
        IO [Only Int64]
    pure [JobId (T.pack (show n)) | Only n <- rows]
