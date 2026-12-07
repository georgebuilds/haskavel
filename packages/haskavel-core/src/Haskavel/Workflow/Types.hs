{-# LANGUAGE GADTs #-}

{- |
Module      : Haskavel.Workflow.Types
Description : Deterministic workflow monad, typed identifiers, statuses, registry, and configuration.
License     : MIT

Defines the non-'Control.Monad.IO.Class.MonadIO' 'WorkflowM' monad so arbitrary
IO is rejected at compile time inside durable workflows, alongside workflow
execution statuses, step log records, signal records, and engine configuration.
-}
module Haskavel.Workflow.Types (
  -- * Typed identifiers and constants
  WorkflowId (..),
  parseWorkflowIdText,
  StepKey (..),
  mkStepKey,
  SignalName (..),
  mkSignalName,
  SchemaVersion,
  FencingToken (..),
  workflowReaperAdvisoryLockClass,
  workflowReaperAdvisoryLockKey,
  workflowResumeJobType,
  activityIdempotencyKey,
  compensationIdempotencyKey,
  workflowWakeIdempotencyKey,

  -- * Status and step log enums
  WorkflowStatus (..),
  workflowStatusToText,
  workflowStatusFromText,
  isTerminalWorkflowStatus,
  StepKind (..),
  stepKindToText,
  stepKindFromText,
  StepLogStatus (..),
  stepLogStatusToText,
  stepLogStatusFromText,

  -- * Persistence and inspection records
  WorkflowExecution (..),
  WorkflowStepLogEntry (..),
  WorkflowPatchMarker (..),
  WorkflowSignalEntry (..),
  WorkflowInspection (..),
  WorkflowResumeJobV1 (..),

  -- * Errors and policies
  WorkflowError (..),
  CompensationPolicy (..),
  defaultCompensationPolicy,
  WorkflowEngineConfig (..),
  defaultWorkflowEngineConfig,
  validateWorkflowDialect,
  WorkflowPassOutcome (..),

  -- * Deterministic WorkflowM monad (intentionally without MonadIO)
  WorkflowM (..),
  stepTx,
  activity,
  workflowNow,
  workflowUuid,
  workflowRandom,
  patched,
  deprecatePatch,
  sleepUntil,
  waitForSignal,
  registerCompensation,
  withCompensation,
  failWorkflow,

  -- * Workflow definition and registry
  CompensationHandler,
  WorkflowDefinition (..),
  WorkflowRegistry (..),
  emptyWorkflowRegistry,
  registerWorkflow,
  lookupWorkflowDefinition,
) where

import Control.Exception (Exception)
import Data.Aeson (
  FromJSON (..),
  Result (..),
  ToJSON (..),
  Value (..),
  fromJSON,
  object,
  withObject,
  withText,
  (.!=),
  (.:),
  (.:?),
  (.=),
 )
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit)
import Data.Int (Int32, Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Word (Word64)
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Core.App (AppM)
import Haskavel.Data.Tx (TxM)
import Text.Read (readMaybe)

-- | Numeric database identifier for a row in @workflow_execution@.
newtype WorkflowId = WorkflowId {unWorkflowId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

parseWorkflowIdText :: Text -> Either WorkflowError WorkflowId
parseWorkflowIdText raw =
  case readMaybe @Int64 (T.unpack (T.strip raw)) of
    Just n | n > 0 -> Right (WorkflowId n)
    _ -> Left (WorkflowInvalidOption ("Invalid numeric WorkflowId: " <> raw))

-- | Deterministic step identifier checked across replays alongside 'SchemaVersion'.
newtype StepKey = StepKey {unStepKey :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

mkStepKey :: Text -> Either Text StepKey
mkStepKey raw =
  let clean = T.strip raw
   in if T.null clean || T.length clean > 128 || not (T.all isSafeTokenChar clean)
        then Left ("Invalid StepKey (expected 1..128 ASCII [A-Za-z0-9._:-]): " <> raw)
        else Right (StepKey clean)

-- | Named external signal identifier delivered via @workflow_signal@.
newtype SignalName = SignalName {unSignalName :: Text}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

mkSignalName :: Text -> Either Text SignalName
mkSignalName raw =
  let clean = T.strip raw
   in if T.null clean || T.length clean > 128 || not (T.all isSafeTokenChar clean)
        then Left ("Invalid SignalName (expected 1..128 ASCII [A-Za-z0-9._:-]): " <> raw)
        else Right (SignalName clean)

isSafeTokenChar :: Char -> Bool
isSafeTokenChar c =
  isAscii c
    && (isAsciiLower c || isAsciiUpper c || isDigit c || c == '.' || c == '_' || c == ':' || c == '-')

type SchemaVersion = Int

-- | Monotonically increasing lease fencing token preventing zombie worker commits.
newtype FencingToken = FencingToken {unFencingToken :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving newtype (ToJSON, FromJSON)

{- | Reserved PostgreSQL advisory lock class ID for global expired-lease reaping.
Per-workflow execution fencing uses row-level @FOR UPDATE SKIP LOCKED@ and
@fencing_token@ rather than per-workflow advisory locks.
-}
workflowReaperAdvisoryLockClass :: Int32
workflowReaperAdvisoryLockClass = 1819436655

workflowReaperAdvisoryLockKey :: Int32
workflowReaperAdvisoryLockKey = 1

-- | Canonical @job_queue@ job type for resuming workflow executions.
workflowResumeJobType :: Text
workflowResumeJobType = "workflow.resume"

-- | Deterministic activity idempotency key @wf:ID:STEP_SEQ@.
activityIdempotencyKey :: WorkflowId -> Int -> Text
activityIdempotencyKey (WorkflowId wid) stepSeq =
  "wf:" <> T.pack (show wid) <> ":" <> T.pack (show stepSeq)

-- | Deterministic compensation idempotency key @wf:ID:comp:STEP_SEQ@.
compensationIdempotencyKey :: WorkflowId -> Int -> Text
compensationIdempotencyKey (WorkflowId wid) stepSeq =
  "wf:" <> T.pack (show wid) <> ":comp:" <> T.pack (show stepSeq)

-- | Deterministic continuation wake job idempotency key @wf:ID:wake:N@.
workflowWakeIdempotencyKey :: WorkflowId -> Int -> Text
workflowWakeIdempotencyKey (WorkflowId wid) wakeSeq =
  "wf:" <> T.pack (show wid) <> ":wake:" <> T.pack (show wakeSeq)

data WorkflowStatus
  = WfPending
  | WfRunning
  | WfWaitingTimer
  | WfWaitingSignal
  | WfCompensating
  | WfCompensationFailed
  | WfCancelled
  | WfCompleted
  | WfFailed
  | WfDeterminismFailed
  deriving stock (Eq, Ord, Show)

workflowStatusToText :: WorkflowStatus -> Text
workflowStatusToText st = case st of
  WfPending -> "Pending"
  WfRunning -> "Running"
  WfWaitingTimer -> "WaitingTimer"
  WfWaitingSignal -> "WaitingSignal"
  WfCompensating -> "Compensating"
  WfCompensationFailed -> "CompensationFailed"
  WfCancelled -> "Cancelled"
  WfCompleted -> "Completed"
  WfFailed -> "Failed"
  WfDeterminismFailed -> "DeterminismFailed"

workflowStatusFromText :: Text -> Either Text WorkflowStatus
workflowStatusFromText raw = case T.strip raw of
  "Pending" -> Right WfPending
  "Running" -> Right WfRunning
  "WaitingTimer" -> Right WfWaitingTimer
  "WaitingSignal" -> Right WfWaitingSignal
  "Compensating" -> Right WfCompensating
  "CompensationFailed" -> Right WfCompensationFailed
  "Cancelled" -> Right WfCancelled
  "Completed" -> Right WfCompleted
  "Failed" -> Right WfFailed
  "DeterminismFailed" -> Right WfDeterminismFailed
  other -> Left ("Unknown WorkflowStatus: " <> other)

isTerminalWorkflowStatus :: WorkflowStatus -> Bool
isTerminalWorkflowStatus st = case st of
  WfCompleted -> True
  WfFailed -> True
  WfCompensationFailed -> True
  WfCancelled -> True
  WfDeterminismFailed -> True
  _ -> False

instance ToJSON WorkflowStatus where
  toJSON = toJSON . workflowStatusToText

instance FromJSON WorkflowStatus where
  parseJSON = withText "WorkflowStatus" (either (fail . T.unpack) pure . workflowStatusFromText)

data StepKind
  = StepKindTx
  | StepKindActivity
  | StepKindPrimitive
  | StepKindCompensationReg
  deriving stock (Eq, Ord, Show)

stepKindToText :: StepKind -> Text
stepKindToText k = case k of
  StepKindTx -> "StepTx"
  StepKindActivity -> "Activity"
  StepKindPrimitive -> "Primitive"
  StepKindCompensationReg -> "CompensationReg"

stepKindFromText :: Text -> Either Text StepKind
stepKindFromText raw = case T.strip raw of
  "StepTx" -> Right StepKindTx
  "Activity" -> Right StepKindActivity
  "Primitive" -> Right StepKindPrimitive
  "CompensationReg" -> Right StepKindCompensationReg
  other -> Left ("Unknown StepKind: " <> other)

instance ToJSON StepKind where
  toJSON = toJSON . stepKindToText

instance FromJSON StepKind where
  parseJSON = withText "StepKind" (either (fail . T.unpack) pure . stepKindFromText)

data StepLogStatus
  = StepLogCompleted
  | StepLogCompensated
  | StepLogFailed
  deriving stock (Eq, Ord, Show)

stepLogStatusToText :: StepLogStatus -> Text
stepLogStatusToText st = case st of
  StepLogCompleted -> "Completed"
  StepLogCompensated -> "Compensated"
  StepLogFailed -> "Failed"

stepLogStatusFromText :: Text -> Either Text StepLogStatus
stepLogStatusFromText raw = case T.strip raw of
  "Completed" -> Right StepLogCompleted
  "Compensated" -> Right StepLogCompensated
  "Failed" -> Right StepLogFailed
  other -> Left ("Unknown StepLogStatus: " <> other)

instance ToJSON StepLogStatus where
  toJSON = toJSON . stepLogStatusToText

instance FromJSON StepLogStatus where
  parseJSON = withText "StepLogStatus" (either (fail . T.unpack) pure . stepLogStatusFromText)

data WorkflowExecution = WorkflowExecution
  { wfExecId :: !WorkflowId
  , wfExecName :: !Text
  , wfExecVersion :: !Int
  , wfExecIdempotencyKey :: !Text
  , wfExecStatus :: !WorkflowStatus
  , wfExecInput :: !Value
  , wfExecOutput :: !(Maybe Value)
  , wfExecError :: !(Maybe Value)
  , wfExecLeaseOwner :: !(Maybe Text)
  , wfExecLeaseExpiresAt :: !(Maybe UTCTime)
  , wfExecFencingToken :: !FencingToken
  , wfExecCorrelationId :: !(Maybe Text)
  , wfExecTraceId :: !(Maybe Text)
  , wfExecWakeAt :: !(Maybe UTCTime)
  , wfExecCreatedAt :: !UTCTime
  , wfExecUpdatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowExecution where
  toJSON e =
    object
      [ "id" .= e.wfExecId
      , "workflowName" .= e.wfExecName
      , "workflowVersion" .= e.wfExecVersion
      , "idempotencyKey" .= e.wfExecIdempotencyKey
      , "status" .= e.wfExecStatus
      , "input" .= e.wfExecInput
      , "output" .= e.wfExecOutput
      , "error" .= e.wfExecError
      , "leaseOwner" .= e.wfExecLeaseOwner
      , "leaseExpiresAt" .= e.wfExecLeaseExpiresAt
      , "fencingToken" .= e.wfExecFencingToken
      , "correlationId" .= e.wfExecCorrelationId
      , "traceId" .= e.wfExecTraceId
      , "wakeAt" .= e.wfExecWakeAt
      , "createdAt" .= e.wfExecCreatedAt
      , "updatedAt" .= e.wfExecUpdatedAt
      ]

data WorkflowStepLogEntry = WorkflowStepLogEntry
  { wslWorkflowId :: !WorkflowId
  , wslStepSeq :: !Int
  , wslStepKey :: !StepKey
  , wslSchemaVersion :: !SchemaVersion
  , wslKind :: !StepKind
  , wslStatus :: !StepLogStatus
  , wslOutput :: !Value
  , wslCompletedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowStepLogEntry where
  toJSON s =
    object
      [ "workflowId" .= s.wslWorkflowId
      , "stepSeq" .= s.wslStepSeq
      , "stepKey" .= s.wslStepKey
      , "schemaVersion" .= s.wslSchemaVersion
      , "kind" .= s.wslKind
      , "status" .= s.wslStatus
      , "output" .= s.wslOutput
      , "completedAt" .= s.wslCompletedAt
      ]

data WorkflowPatchMarker = WorkflowPatchMarker
  { wpmWorkflowId :: !WorkflowId
  , wpmPatchId :: !Text
  , wpmRecordedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowPatchMarker where
  toJSON m =
    object
      [ "workflowId" .= m.wpmWorkflowId
      , "patchId" .= m.wpmPatchId
      , "recordedAt" .= m.wpmRecordedAt
      ]

data WorkflowSignalEntry = WorkflowSignalEntry
  { wsigId :: !Int64
  , wsigWorkflowId :: !WorkflowId
  , wsigName :: !SignalName
  , wsigIdempotencyKey :: !Text
  , wsigPayload :: !Value
  , wsigConsumedAt :: !(Maybe UTCTime)
  , wsigCreatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowSignalEntry where
  toJSON s =
    object
      [ "id" .= s.wsigId
      , "workflowId" .= s.wsigWorkflowId
      , "signalName" .= s.wsigName
      , "idempotencyKey" .= s.wsigIdempotencyKey
      , "payload" .= s.wsigPayload
      , "consumedAt" .= s.wsigConsumedAt
      , "createdAt" .= s.wsigCreatedAt
      ]

data WorkflowInspection = WorkflowInspection
  { wiExecution :: !WorkflowExecution
  , wiSteps :: ![WorkflowStepLogEntry]
  , wiPatches :: ![WorkflowPatchMarker]
  , wiSignals :: ![WorkflowSignalEntry]
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowInspection where
  toJSON i =
    object
      [ "execution" .= i.wiExecution
      , "steps" .= i.wiSteps
      , "patches" .= i.wiPatches
      , "signals" .= i.wiSignals
      ]

-- | Canonical @workflow.resume@ job payload (@payloadVersion: 1@).
data WorkflowResumeJobV1 = WorkflowResumeJobV1
  { wrjPayloadVersion :: !Int
  , wrjWorkflowId :: !WorkflowId
  , wrjWakeSeq :: !Int
  }
  deriving stock (Eq, Show)

instance ToJSON WorkflowResumeJobV1 where
  toJSON j =
    object
      [ "payloadVersion" .= j.wrjPayloadVersion
      , "workflowId" .= j.wrjWorkflowId
      , "wakeSeq" .= j.wrjWakeSeq
      ]

instance FromJSON WorkflowResumeJobV1 where
  parseJSON = withObject "WorkflowResumeJobV1" $ \o ->
    WorkflowResumeJobV1
      <$> o .: "payloadVersion"
      <*> o .: "workflowId"
      <*> o .:? "wakeSeq" .!= 0

data WorkflowError
  = WorkflowNotFound !WorkflowId
  | WorkflowInvalidOption !Text
  | WorkflowTerminalState !WorkflowId !WorkflowStatus
  | WorkflowSignalTooLarge !Int !Int
  | WorkflowFencingLost !WorkflowId !FencingToken
  | WorkflowDeterminismError !Text
  | WorkflowStepFailed !Text
  | WorkflowCompensationExhausted !Text
  | WorkflowMultiWorkerSqliteUnsupported
  | WorkflowUnknownName !Text !Int
  | WorkflowStorageError !Text
  deriving stock (Eq, Show)

instance Exception WorkflowError

data CompensationPolicy = CompensationPolicy
  { compMaxRetries :: !Int
  }
  deriving stock (Eq, Show)

defaultCompensationPolicy :: CompensationPolicy
defaultCompensationPolicy = CompensationPolicy {compMaxRetries = 3}

data WorkflowEngineConfig = WorkflowEngineConfig
  { wfWorkerId :: !Text
  , wfLeaseSeconds :: !Int
  , wfMaxStepsPerPass :: !Int
  , wfPassBudgetSeconds :: !Int
  , wfJobTimeoutSeconds :: !Int
  , wfMaxSignalBytes :: !Int
  , wfWorkerConcurrency :: !Int
  , wfLocalSqliteMode :: !Bool
  , wfCompensationPolicy :: !CompensationPolicy
  , wfBeforeStepCommitHook :: !(Maybe (WorkflowId -> Int -> StepKind -> IO ()))
  }

defaultWorkflowEngineConfig :: WorkflowEngineConfig
defaultWorkflowEngineConfig =
  WorkflowEngineConfig
    { wfWorkerId = "workflow-worker-1"
    , wfLeaseSeconds = 60
    , wfMaxStepsPerPass = 16
    , wfPassBudgetSeconds = 20
    , wfJobTimeoutSeconds = 60
    , wfMaxSignalBytes = 64 * 1024
    , wfWorkerConcurrency = 1
    , wfLocalSqliteMode = False
    , wfCompensationPolicy = defaultCompensationPolicy
    , wfBeforeStepCommitHook = Nothing
    }

{- | Validates dialect and concurrency constraints. PostgreSQL 16 supports
multi-worker workflows; SQLite 3 requires explicit single-worker @--local@ mode.
-}
validateWorkflowDialect :: WorkflowEngineConfig -> DbDialect -> Either WorkflowError ()
validateWorkflowDialect cfg dialect
  | cfg.wfLeaseSeconds <= 0 =
      Left (WorkflowInvalidOption "wfLeaseSeconds must be > 0.")
  | cfg.wfMaxStepsPerPass <= 0 =
      Left (WorkflowInvalidOption "wfMaxStepsPerPass must be > 0.")
  | cfg.wfPassBudgetSeconds <= 0 =
      Left (WorkflowInvalidOption "wfPassBudgetSeconds must be > 0.")
  | cfg.wfJobTimeoutSeconds <= 0 =
      Left (WorkflowInvalidOption "wfJobTimeoutSeconds must be > 0.")
  | cfg.wfWorkerConcurrency < 1 =
      Left (WorkflowInvalidOption "wfWorkerConcurrency must be >= 1.")
  | cfg.wfPassBudgetSeconds >= cfg.wfJobTimeoutSeconds =
      Left
        ( WorkflowInvalidOption
            "wfPassBudgetSeconds must be strictly less than wfJobTimeoutSeconds so continuation jobs yield before lease timeout."
        )
  | dialect == DbSqlite && (not cfg.wfLocalSqliteMode || cfg.wfWorkerConcurrency > 1) =
      Left WorkflowMultiWorkerSqliteUnsupported
  | otherwise = Right ()

data WorkflowPassOutcome
  = WorkflowPassNotClaimed
  | WorkflowPassCompleted !Value
  | WorkflowPassYielded !Int
  | WorkflowPassWaitingTimer !UTCTime
  | WorkflowPassWaitingSignal !SignalName
  | WorkflowPassFailed !Text
  | WorkflowPassCompensationFailed !Text
  | WorkflowPassDeterminismFailed !Text
  | WorkflowPassCancelled
  | WorkflowPassFencingLost
  deriving stock (Eq, Show)

{- | Deterministic replayable workflow monad.
Intentionally does NOT define a 'Control.Monad.IO.Class.MonadIO' instance;
side effects must go through transactional 'stepTx', at-least-once 'activity',
or memoized primitives ('workflowNow', 'workflowUuid', 'workflowRandom').
-}
data WorkflowM a where
  WfPure :: a -> WorkflowM a
  WfBind :: WorkflowM x -> (x -> WorkflowM a) -> WorkflowM a
  WfFail :: !Text -> WorkflowM a
  WfStepTx ::
    !StepKey ->
    !SchemaVersion ->
    (Value -> Either Text a) ->
    (a -> Value) ->
    TxM a ->
    WorkflowM a
  WfActivity ::
    !StepKey ->
    !SchemaVersion ->
    (Value -> Either Text a) ->
    (a -> Value) ->
    (Text -> AppM a) ->
    WorkflowM a
  WfNow :: WorkflowM UTCTime
  WfUuid :: WorkflowM Text
  WfRandom :: WorkflowM Word64
  WfPatched :: !Text -> WorkflowM Bool
  WfDeprecatePatch :: !Text -> WorkflowM ()
  WfSleepUntil :: !UTCTime -> WorkflowM ()
  WfWaitForSignal :: !SignalName -> WorkflowM Value
  WfRegisterComp :: !StepKey -> !Text -> !Value -> WorkflowM ()

instance Functor WorkflowM where
  fmap f ma = WfBind ma (WfPure . f)

instance Applicative WorkflowM where
  pure = WfPure
  mf <*> ma = WfBind mf (\f -> WfBind ma (WfPure . f))

instance Monad WorkflowM where
  (>>=) = WfBind

decodeJsonVia :: FromJSON a => Value -> Either Text a
decodeJsonVia v =
  case fromJSON v of
    Success a -> Right a
    Error err -> Left (T.pack err)

{- | Executes a transactional database step inside the same SQL transaction as
its @workflow_step_log@ commit (fencing-checked, effectively once).
-}
stepTx :: (ToJSON a, FromJSON a) => StepKey -> SchemaVersion -> TxM a -> WorkflowM a
stepTx sk ver = WfStepTx sk (max 1 ver) decodeJsonVia toJSON

{- | Executes an external side effect with at-least-once semantics, supplying
deterministic idempotency key @wf:ID:STEP_SEQ@.
-}
activity :: (ToJSON a, FromJSON a) => StepKey -> SchemaVersion -> (Text -> AppM a) -> WorkflowM a
activity sk ver = WfActivity sk (max 1 ver) decodeJsonVia toJSON

workflowNow :: WorkflowM UTCTime
workflowNow = WfNow

workflowUuid :: WorkflowM Text
workflowUuid = WfUuid

workflowRandom :: WorkflowM Word64
workflowRandom = WfRandom

patched :: Text -> WorkflowM Bool
patched = WfPatched

deprecatePatch :: Text -> WorkflowM ()
deprecatePatch = WfDeprecatePatch

sleepUntil :: UTCTime -> WorkflowM ()
sleepUntil = WfSleepUntil

waitForSignal :: SignalName -> WorkflowM Value
waitForSignal = WfWaitForSignal

registerCompensation :: StepKey -> Text -> Value -> WorkflowM ()
registerCompensation = WfRegisterComp

{- | Runs an inner workflow step and persists a durable LIFO compensation
registration immediately after it succeeds.
-}
withCompensation :: StepKey -> Text -> Value -> WorkflowM a -> WorkflowM a
withCompensation compStepKey handlerName compPayload inner = do
  res <- inner
  registerCompensation compStepKey handlerName compPayload
  pure res

failWorkflow :: Text -> WorkflowM a
failWorkflow = WfFail

-- | Named compensation handler invoked with @(persistedPayload, deterministicIdempotencyKey)@.
type CompensationHandler = Value -> Text -> AppM ()

data WorkflowDefinition = WorkflowDefinition
  { wfDefName :: !Text
  , wfDefVersion :: !Int
  , wfDefRun :: !(Value -> WorkflowM Value)
  , wfDefCompensations :: !(Map Text CompensationHandler)
  }

newtype WorkflowRegistry = WorkflowRegistry
  { unWorkflowRegistry :: Map (Text, Int) WorkflowDefinition
  }

emptyWorkflowRegistry :: WorkflowRegistry
emptyWorkflowRegistry = WorkflowRegistry Map.empty

registerWorkflow :: WorkflowDefinition -> WorkflowRegistry -> Either WorkflowError WorkflowRegistry
registerWorkflow def (WorkflowRegistry m)
  | T.null (T.strip def.wfDefName) = Left (WorkflowInvalidOption "Workflow name must not be blank.")
  | def.wfDefVersion < 1 = Left (WorkflowInvalidOption "Workflow version must be >= 1.")
  | Map.member (def.wfDefName, def.wfDefVersion) m =
      Left
        ( WorkflowInvalidOption
            ( "Duplicate workflow registration for "
                <> def.wfDefName
                <> " v"
                <> T.pack (show def.wfDefVersion)
            )
        )
  | otherwise =
      Right (WorkflowRegistry (Map.insert (def.wfDefName, def.wfDefVersion) def m))

lookupWorkflowDefinition :: Text -> Int -> WorkflowRegistry -> Maybe WorkflowDefinition
lookupWorkflowDefinition name ver (WorkflowRegistry m) =
  case Map.lookup (name, ver) m of
    Just d -> Just d
    Nothing ->
      -- Only fall forward to registered versions >= the execution's version so older workers
      -- during rolling deployments never downgrade a newer execution.
      case [d | ((n, v), d) <- Map.toDescList m, n == name, v >= ver] of
        (latest : _) -> Just latest
        [] -> Nothing
