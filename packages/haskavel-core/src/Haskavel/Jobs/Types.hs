module Haskavel.Jobs.Types (
  JobId (..),
  parseJobIdInt64,
  JobStatus (..),
  jobStatusToText,
  jobStatusFromText,
  JobEnvelope (..),
  JobContext (..),
  JobError (..),
  isRetryableJobError,
  EnqueueOptions (..),
  defaultEnqueueOptions,
  BackoffPolicy (..),
  defaultBackoffPolicy,
  computeBackoffDelay,
  JobFailureRecord (..),
) where

import Control.Exception (Exception)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value,
  object,
  withObject,
  withText,
  (.:),
  (.:?),
  (.=),
 )
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime)
import Text.Read (readMaybe)

-- | Opaque numeric row identifier wrapped as Text (preserved verbatim from Stage 1).
newtype JobId = JobId {unJobId :: Text}
  deriving stock (Eq, Ord, Show)

instance ToJSON JobId where
  toJSON (JobId t) = toJSON t

instance FromJSON JobId where
  parseJSON = withText "JobId" (pure . JobId)

parseJobIdInt64 :: JobId -> Either JobError Int64
parseJobIdInt64 (JobId raw) =
  case readMaybe @Int64 (T.unpack (T.strip raw)) of
    Just n | n > 0 -> Right n
    _ -> Left (JobInvalidOption ("Invalid numeric JobId: " <> raw))

data JobStatus
  = JobQueued
  | JobRetry
  | JobLocked
  | JobCompleted
  | JobFailed
  deriving stock (Eq, Ord, Show)

jobStatusToText :: JobStatus -> Text
jobStatusToText st = case st of
  JobQueued -> "queued"
  JobRetry -> "retry"
  JobLocked -> "locked"
  JobCompleted -> "completed"
  JobFailed -> "failed"

jobStatusFromText :: Text -> Either Text JobStatus
jobStatusFromText raw = case T.toLower (T.strip raw) of
  "queued" -> Right JobQueued
  "retry" -> Right JobRetry
  "locked" -> Right JobLocked
  "completed" -> Right JobCompleted
  "failed" -> Right JobFailed
  other -> Left ("Unknown job status: " <> other)

instance ToJSON JobStatus where
  toJSON = toJSON . jobStatusToText

instance FromJSON JobStatus where
  parseJSON = withText "JobStatus" $ \raw ->
    either (fail . T.unpack) pure (jobStatusFromText raw)

data JobEnvelope = JobEnvelope
  { jobEnvId :: !JobId
  , jobEnvQueue :: !Text
  , jobEnvType :: !Text
  , jobEnvPayloadVersion :: !Int
  , jobEnvPayload :: !Value
  , jobEnvIdempotencyKey :: !(Maybe Text)
  , jobEnvCorrelationId :: !(Maybe Text)
  , jobEnvStatus :: !JobStatus
  , jobEnvAttempts :: !Int
  , jobEnvMaxAttempts :: !Int
  , jobEnvTimeoutSeconds :: !Int
  , jobEnvRunAt :: !UTCTime
  , jobEnvLockedAt :: !(Maybe UTCTime)
  , jobEnvLockedBy :: !(Maybe Text)
  , jobEnvLeaseExpiresAt :: !(Maybe UTCTime)
  , jobEnvLastError :: !(Maybe Value)
  , jobEnvCompletedAt :: !(Maybe UTCTime)
  , jobEnvFailedAt :: !(Maybe UTCTime)
  , jobEnvCreatedAt :: !UTCTime
  , jobEnvUpdatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON JobEnvelope where
  toJSON env =
    object
      [ "attempts" .= env.jobEnvAttempts
      , "completedAt" .= env.jobEnvCompletedAt
      , "correlationId" .= env.jobEnvCorrelationId
      , "createdAt" .= env.jobEnvCreatedAt
      , "failedAt" .= env.jobEnvFailedAt
      , "id" .= env.jobEnvId
      , "idempotencyKey" .= env.jobEnvIdempotencyKey
      , "jobType" .= env.jobEnvType
      , "lastError" .= env.jobEnvLastError
      , "leaseExpiresAt" .= env.jobEnvLeaseExpiresAt
      , "lockedAt" .= env.jobEnvLockedAt
      , "lockedBy" .= env.jobEnvLockedBy
      , "maxAttempts" .= env.jobEnvMaxAttempts
      , "payload" .= env.jobEnvPayload
      , "payloadVersion" .= env.jobEnvPayloadVersion
      , "queue" .= env.jobEnvQueue
      , "runAt" .= env.jobEnvRunAt
      , "status" .= env.jobEnvStatus
      , "timeoutSeconds" .= env.jobEnvTimeoutSeconds
      , "updatedAt" .= env.jobEnvUpdatedAt
      ]

instance FromJSON JobEnvelope where
  parseJSON = withObject "JobEnvelope" $ \o ->
    JobEnvelope
      <$> o .: "id"
      <*> o .: "queue"
      <*> o .: "jobType"
      <*> o .: "payloadVersion"
      <*> o .: "payload"
      <*> o .:? "idempotencyKey"
      <*> o .:? "correlationId"
      <*> o .: "status"
      <*> o .: "attempts"
      <*> o .: "maxAttempts"
      <*> o .: "timeoutSeconds"
      <*> o .: "runAt"
      <*> o .:? "lockedAt"
      <*> o .:? "lockedBy"
      <*> o .:? "leaseExpiresAt"
      <*> o .:? "lastError"
      <*> o .:? "completedAt"
      <*> o .:? "failedAt"
      <*> o .: "createdAt"
      <*> o .: "updatedAt"

data JobContext = JobContext
  { jobCtxId :: !JobId
  , jobCtxQueue :: !Text
  , jobCtxType :: !Text
  , jobCtxPayloadVersion :: !Int
  , jobCtxAttempt :: !Int
  , jobCtxMaxAttempts :: !Int
  , jobCtxCorrelationId :: !(Maybe Text)
  , jobCtxTraceId :: !(Maybe Text)
  , jobCtxDeadline :: !UTCTime
  }
  deriving stock (Eq, Show)

data JobError
  = JobPermanentError !Text
  | JobTransientError !Text
  | JobDecodeError !Int !Text
  | JobUnsupportedPayloadVersion !Text !Int ![Int]
  | JobHandlerNotRegistered !Text
  | JobTimedOut !NominalDiffTime
  | JobLeaseLost !JobId !Text
  | JobInvalidOption !Text
  | JobStoreError !Text
  deriving stock (Eq, Show)

instance Exception JobError

-- | Permanent/schema/unregistered errors quarantine immediately; transient/timeout errors retry.
isRetryableJobError :: JobError -> Bool
isRetryableJobError err = case err of
  JobTransientError _ -> True
  JobTimedOut _ -> True
  JobStoreError _ -> True
  JobPermanentError _ -> False
  JobDecodeError _ _ -> False
  JobUnsupportedPayloadVersion {} -> False
  JobHandlerNotRegistered _ -> False
  JobLeaseLost _ _ -> False
  JobInvalidOption _ -> False

data EnqueueOptions = EnqueueOptions
  { enqQueue :: !(Maybe Text)
  , enqDelay :: !(Maybe NominalDiffTime)
  , enqRunAt :: !(Maybe UTCTime)
  , enqMaxAttempts :: !(Maybe Int)
  , enqTimeoutSeconds :: !(Maybe Int)
  , enqIdempotencyKey :: !(Maybe Text)
  , enqCorrelationId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

defaultEnqueueOptions :: EnqueueOptions
defaultEnqueueOptions =
  EnqueueOptions
    { enqQueue = Nothing
    , enqDelay = Nothing
    , enqRunAt = Nothing
    , enqMaxAttempts = Nothing
    , enqTimeoutSeconds = Nothing
    , enqIdempotencyKey = Nothing
    , enqCorrelationId = Nothing
    }

data BackoffPolicy = BackoffPolicy
  { backoffBaseSeconds :: !NominalDiffTime
  , backoffMaxSeconds :: !NominalDiffTime
  , backoffJitterRatio :: !Double
  -- ^ Clamped to [0.0, 0.5]; default 0.25 (+/- 25%)
  }
  deriving stock (Eq, Show)

defaultBackoffPolicy :: BackoffPolicy
defaultBackoffPolicy =
  BackoffPolicy
    { backoffBaseSeconds = 2
    , backoffMaxSeconds = 300
    , backoffJitterRatio = 0.25
    }

{- | Pure bounded exponential backoff with symmetric jitter.
Takes attempt >= 1 and a uniform unit sample u in [0.0, 1.0) so unit tests stay
100% deterministic while production workers draw u from CSPRNG (Crypto.Random).
-}
computeBackoffDelay :: BackoffPolicy -> Int -> Double -> NominalDiffTime
computeBackoffDelay policy attempt unitSample =
  let baseSecs = max 1.0 (realToFrac policy.backoffBaseSeconds :: Double)
      maxSecs = max baseSecs (realToFrac policy.backoffMaxSeconds :: Double)
      jitter = max 0.0 (min 0.5 policy.backoffJitterRatio)
      u = max 0.0 (min 0.999999999 unitSample)
      expPow = min 20 (max 0 (attempt - 1))
      rawExp = min maxSecs (baseSecs * (2.0 ** fromIntegral expPow))
      factor = (1.0 - jitter) + (2.0 * jitter * u)
      bounded = max 1.0 (min maxSecs (rawExp * factor))
   in realToFrac bounded

-- | Structured payload stored in job_queue.last_error (JSONB on PG, JSON text on SQLite).
data JobFailureRecord = JobFailureRecord
  { jfrKind :: !Text
  , jfrMessage :: !Text
  , jfrAttempt :: !Int
  , jfrMaxAttempts :: !Int
  , jfrWorkerId :: !Text
  , jfrFailedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON JobFailureRecord where
  toJSON r =
    object
      [ "attempt" .= r.jfrAttempt
      , "failedAt" .= r.jfrFailedAt
      , "kind" .= r.jfrKind
      , "maxAttempts" .= r.jfrMaxAttempts
      , "message" .= r.jfrMessage
      , "workerId" .= r.jfrWorkerId
      ]

instance FromJSON JobFailureRecord where
  parseJSON = withObject "JobFailureRecord" $ \o ->
    JobFailureRecord
      <$> o .: "kind"
      <*> o .: "message"
      <*> o .: "attempt"
      <*> o .: "maxAttempts"
      <*> o .: "workerId"
      <*> o .: "failedAt"
