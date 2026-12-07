{- |
Module      : Haskavel.Workflow.Store
Description : Dual-dialect PostgreSQL 16 and SQLite 3 persistence for Haskavel.Workflow.
License     : MIT

Implements transactional 'TxM' and pooled operations over @workflow_execution@,
@workflow_step_log@, @workflow_patch_marker@, and @workflow_signal@ with
row-level @FOR UPDATE SKIP LOCKED@ leasing on PostgreSQL 16, single-worker
SQLite 3 @--local@ parity, monotonic @fencing_token@ checks, and global
advisory-locked expired-lease reaping (class @1819436655@).
-}
module Haskavel.Workflow.Store (
  startWorkflowTx,
  enqueueWorkflowResumeTx,
  claimWorkflowExecutionTx,
  renewWorkflowLeaseTx,
  assertFencingTokenTx,
  insertStepLogFencedTx,
  markStepLogCompensatedFencedTx,
  insertPatchMarkerFencedTx,
  consumeOldestUnreadSignalFencedTx,
  consumeOrParkWaitingSignalFencedTx,
  signalWorkflowTx,
  updateWorkflowStatusFencedTx,
  yieldOrParkTimerFencedTx,
  cancelWorkflowTx,
  resetWorkflowForReplayTx,
  reapExpiredWorkflowLeasesTx,
  loadWorkflowExecutionTx,
  loadWorkflowStepLogsTx,
  loadWorkflowPatchMarkersTx,
  loadWorkflowSignalsTx,
  inspectWorkflowTx,
  listWorkflowExecutionsTx,
) where

import Control.Applicative ((<|>))
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.Aeson (Value (..), eitherDecodeStrict', encode, toJSON)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime, parseTimeM)
import Database.Persist.Sql (
  PersistValue (..),
  Single (..),
  SqlBackend,
  rawExecuteCount,
  rawSql,
 )
import Database.PostgreSQL.Simple (Only (..), (:.) (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), TxEnv (..), TxM (..))
import Haskavel.Jobs.Store (enqueueRawJobTx)
import Haskavel.Jobs.Types (EnqueueOptions (..), defaultEnqueueOptions)
import Haskavel.Workflow.Types (
  FencingToken (..),
  SchemaVersion,
  SignalName (..),
  StepKey (..),
  StepKind (..),
  StepLogStatus (..),
  WorkflowError (..),
  WorkflowExecution (..),
  WorkflowId (..),
  WorkflowInspection (..),
  WorkflowPatchMarker (..),
  WorkflowResumeJobV1 (..),
  WorkflowSignalEntry (..),
  WorkflowStatus (..),
  WorkflowStepLogEntry (..),
  isTerminalWorkflowStatus,
  stepKindFromText,
  stepKindToText,
  stepLogStatusFromText,
  stepLogStatusToText,
  workflowReaperAdvisoryLockClass,
  workflowReaperAdvisoryLockKey,
  workflowResumeJobType,
  workflowStatusFromText,
  workflowStatusToText,
  workflowWakeIdempotencyKey,
 )

formatSqliteUtc :: UTCTime -> Text
formatSqliteUtc ts =
  let base = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" ts)
      frac = T.pack (formatTime defaultTimeLocale "%q" ts)
      ms = T.take 3 (frac <> "000")
   in base <> "." <> ms <> "Z"

parseSqliteUtc :: Text -> UTCTime
parseSqliteUtc raw =
  let s = T.unpack (T.strip raw)
   in fromMaybe
        (error ("Invalid SQLite UTC timestamp: " <> s))
        ( parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" s
            <|> parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q" s
            <|> parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" s
        )

decodeJsonText :: Text -> Value
decodeJsonText raw =
  either (const Null) id (eitherDecodeStrict' (TE.encodeUtf8 raw))

encodeJsonBytes :: Value -> ByteString
encodeJsonBytes = LBS.toStrict . encode

encodeJsonText :: Value -> Text
encodeJsonText = TE.decodeUtf8Lenient . encodeJsonBytes

-- | Enqueues a canonical @workflow.resume@ job (@payloadVersion: 1@) inside 'TxM'.
enqueueWorkflowResumeTx ::
  WorkflowId ->
  Int ->
  Maybe UTCTime ->
  Maybe Text ->
  Int ->
  TxM (Either WorkflowError ())
enqueueWorkflowResumeTx wfId wakeSeq mRunAt mCorrId timeoutSecs = do
  let payload =
        WorkflowResumeJobV1
          { wrjPayloadVersion = 1
          , wrjWorkflowId = wfId
          , wrjWakeSeq = wakeSeq
          }
      opts =
        defaultEnqueueOptions
          { enqQueue = Just "workflows"
          , enqIdempotencyKey = Just (workflowWakeIdempotencyKey wfId wakeSeq)
          , enqCorrelationId = mCorrId
          , enqRunAt = mRunAt
          , enqTimeoutSeconds = Just (max 5 timeoutSecs)
          }
  eJob <-
    enqueueRawJobTx
      "workflows"
      workflowResumeJobType
      1
      (toJSON payload)
      opts
      5
      (max 5 timeoutSecs)
  pure $ case eJob of
    Left jobErr -> Left (WorkflowStorageError ("Failed to enqueue workflow.resume job: " <> T.pack (show jobErr)))
    Right _ -> Right ()

{- | Starts a durable workflow idempotently on @(workflow_name, idempotency_key)@
and atomically enqueues its initial @workflow.resume@ job in the same SQL transaction.
-}
startWorkflowTx ::
  Text ->
  Int ->
  Text ->
  Value ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  Int ->
  TxM (Either WorkflowError WorkflowId)
startWorkflowTx wfName wfVer idemKey inputVal mCorr mTrace now jobTimeoutSecs
  | T.null (T.strip wfName) = pure (Left (WorkflowInvalidOption "Workflow name must not be blank."))
  | wfVer < 1 = pure (Left (WorkflowInvalidOption "Workflow version must be >= 1."))
  | T.null (T.strip idemKey) =
      pure (Left (WorkflowInvalidOption "Workflow idempotency key must not be blank."))
  | otherwise = do
      eWfId <- insertOrResolveExecutionTx wfName wfVer idemKey inputVal mCorr mTrace now
      case eWfId of
        Left err -> pure (Left err)
        Right (wfId, createdNew) ->
          if createdNew
            then do
              eEnq <- enqueueWorkflowResumeTx wfId 0 Nothing mCorr jobTimeoutSecs
              pure (fmap (const wfId) eEnq)
            else pure (Right wfId)

insertOrResolveExecutionTx ::
  Text ->
  Int ->
  Text ->
  Value ->
  Maybe Text ->
  Maybe Text ->
  UTCTime ->
  TxM (Either WorkflowError (WorkflowId, Bool))
insertOrResolveExecutionTx wfName wfVer idemKey inputVal mCorr mTrace now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "INSERT INTO workflow_execution \
            \  (workflow_name, workflow_version, idempotency_key, status, input_json, correlation_id, trace_id, created_at, updated_at) \
            \VALUES (?, ?, ?, 'Pending', ?::jsonb, ?, ?, ?, ?) \
            \ON CONFLICT (workflow_name, idempotency_key) DO NOTHING \
            \RETURNING id"
            (wfName, wfVer, idemKey, encodeJsonBytes inputVal, mCorr, mTrace, now, now) ::
            IO [Only Int64]
        case rows of
          [Only wid] -> pure (Right (WorkflowId wid, True))
          _ -> do
            existing <-
              PG.query
                conn
                "SELECT id FROM workflow_execution WHERE workflow_name = ? AND idempotency_key = ? LIMIT 1"
                (wfName, idemKey) ::
                IO [Only Int64]
            case existing of
              [Only wid] -> pure (Right (WorkflowId wid, False))
              _ -> pure (Left (WorkflowStorageError "Failed to insert or resolve workflow_execution row."))
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          let nowTxt = formatSqliteUtc now
          inserted <-
            rawExecuteCount
              "INSERT OR IGNORE INTO workflow_execution \
              \  (workflow_name, workflow_version, idempotency_key, status, input_json, correlation_id, trace_id, created_at, updated_at) \
              \VALUES (?, ?, ?, 'Pending', ?, ?, ?, ?, ?)"
              [ PersistText wfName
              , PersistInt64 (fromIntegral wfVer)
              , PersistText idemKey
              , PersistText (encodeJsonText inputVal)
              , maybe PersistNull PersistText mCorr
              , maybe PersistNull PersistText mTrace
              , PersistText nowTxt
              , PersistText nowTxt
              ]
          rows <-
            rawSql
              "SELECT id FROM workflow_execution WHERE workflow_name = ? AND idempotency_key = ? LIMIT 1"
              [PersistText wfName, PersistText idemKey] ::
              ReaderT SqlBackend IO [Single Int64]
          case rows of
            [Single wid] -> pure (Right (WorkflowId wid, inserted > 0))
            _ -> pure (Left (WorkflowStorageError "Failed to insert or resolve SQLite workflow_execution row."))

{- | Claims a workflow execution using row-level @FOR UPDATE SKIP LOCKED@ on
PostgreSQL 16 (or atomic conditional UPDATE on SQLite 3 @--local@), increments
@fencing_token@, and sets @lease_owner@ and @lease_expires_at@.
-}
claimWorkflowExecutionTx ::
  WorkflowId ->
  Text ->
  UTCTime ->
  Int ->
  TxM (Maybe WorkflowExecution)
claimWorkflowExecutionTx wfId@(WorkflowId wid) workerId now leaseSecs =
  let leaseUntil = addUTCTime (fromIntegral (max 1 leaseSecs)) now
   in TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            locked <-
              PG.query
                conn
                "SELECT id FROM workflow_execution \
                \WHERE id = ? \
                \  AND (status = 'Pending' \
                \       OR (status = 'WaitingTimer' AND wake_at IS NOT NULL AND wake_at <= ?) \
                \       OR (status = 'Running' AND lease_expires_at IS NOT NULL AND lease_expires_at <= ?) \
                \       OR (status = 'Compensating' AND (lease_expires_at IS NULL OR lease_expires_at <= ?))) \
                \FOR UPDATE SKIP LOCKED"
                (wid, now, now, now) ::
                IO [Only Int64]
            case locked of
              [Only _] -> do
                _ <-
                  PG.execute
                    conn
                    "UPDATE workflow_execution \
                    \SET status = CASE WHEN status = 'Compensating' THEN 'Compensating' ELSE 'Running' END, \
                    \    lease_owner = ?, lease_expires_at = ?, \
                    \    fencing_token = fencing_token + 1, wake_at = NULL, updated_at = ? \
                    \WHERE id = ?"
                    (workerId, leaseUntil, now, wid)
                runReaderT ((loadWorkflowExecutionTx wfId).unTxM) txEnv
              _ -> pure Nothing
          TxSqlite -> do
            let nowTxt = formatSqliteUtc now
                untilTxt = formatSqliteUtc leaseUntil
            updated <-
              flip runReaderT txEnv.sqlBackend $
                rawExecuteCount
                  "UPDATE workflow_execution \
                  \SET status = CASE WHEN status = 'Compensating' THEN 'Compensating' ELSE 'Running' END, \
                  \    lease_owner = ?, lease_expires_at = ?, \
                  \    fencing_token = fencing_token + 1, wake_at = NULL, updated_at = ? \
                  \WHERE id = ? \
                  \  AND (status = 'Pending' \
                  \       OR (status = 'WaitingTimer' AND wake_at IS NOT NULL AND wake_at <= ?) \
                  \       OR (status = 'Running' AND lease_expires_at IS NOT NULL AND lease_expires_at <= ?) \
                  \       OR (status = 'Compensating' AND (lease_expires_at IS NULL OR lease_expires_at <= ?)))"
                  [ PersistText workerId
                  , PersistText untilTxt
                  , PersistText nowTxt
                  , PersistInt64 wid
                  , PersistText nowTxt
                  , PersistText nowTxt
                  , PersistText nowTxt
                  ]
            if updated == 1
              then runReaderT ((loadWorkflowExecutionTx wfId).unTxM) txEnv
              else pure Nothing

renewWorkflowLeaseTx :: WorkflowId -> FencingToken -> UTCTime -> Int -> TxM Bool
renewWorkflowLeaseTx (WorkflowId wid) (FencingToken tok) now leaseSecs =
  let leaseUntil = addUTCTime (fromIntegral (max 1 leaseSecs)) now
   in TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            n <-
              PG.execute
                conn
                "UPDATE workflow_execution \
                \SET lease_expires_at = ?, updated_at = ? \
                \WHERE id = ? AND fencing_token = ? AND status IN ('Running', 'Compensating')"
                (leaseUntil, now, wid, tok)
            pure (n == 1)
          TxSqlite -> do
            n <-
              flip runReaderT txEnv.sqlBackend $
                rawExecuteCount
                  "UPDATE workflow_execution \
                  \SET lease_expires_at = ?, updated_at = ? \
                  \WHERE id = ? AND fencing_token = ? AND status IN ('Running', 'Compensating')"
                  [ PersistText (formatSqliteUtc leaseUntil)
                  , PersistText (formatSqliteUtc now)
                  , PersistInt64 wid
                  , PersistInt64 tok
                  ]
            pure (n == 1)

-- | Verifies the caller still holds the active 'FencingToken' before committing step mutations.
assertFencingTokenTx :: WorkflowId -> FencingToken -> UTCTime -> TxM (Either WorkflowError ())
assertFencingTokenTx wfId@(WorkflowId wid) tok@(FencingToken rawTok) now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        n <-
          PG.execute
            conn
            "UPDATE workflow_execution SET updated_at = ? WHERE id = ? AND fencing_token = ? AND status IN ('Running','Compensating')"
            (now, wid, rawTok)
        pure (if n == 1 then Right () else Left (WorkflowFencingLost wfId tok))
      TxSqlite -> do
        n <-
          flip runReaderT txEnv.sqlBackend $
            rawExecuteCount
              "UPDATE workflow_execution SET updated_at = ? WHERE id = ? AND fencing_token = ? AND status IN ('Running','Compensating')"
              [PersistText (formatSqliteUtc now), PersistInt64 wid, PersistInt64 rawTok]
        pure (if n == 1 then Right () else Left (WorkflowFencingLost wfId tok))

insertStepLogFencedTx ::
  WorkflowId ->
  FencingToken ->
  Int ->
  StepKey ->
  SchemaVersion ->
  StepKind ->
  StepLogStatus ->
  Value ->
  UTCTime ->
  TxM (Either WorkflowError ())
insertStepLogFencedTx wfId@(WorkflowId wid) tok stepSeq (StepKey sk) schemaVer kind st outVal now = do
  eFence <- assertFencingTokenTx wfId tok now
  case eFence of
    Left err -> pure (Left err)
    Right () ->
      TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            _ <-
              PG.execute
                conn
                "INSERT INTO workflow_step_log \
                \  (workflow_id, step_seq, step_key, schema_version, kind, status, output_json, completed_at) \
                \VALUES (?, ?, ?, ?, ?, ?, ?::jsonb, ?)"
                ( wid
                , stepSeq
                , sk
                , schemaVer
                , stepKindToText kind
                , stepLogStatusToText st
                , encodeJsonBytes outVal
                , now
                )
            pure (Right ())
          TxSqlite -> do
            _ <-
              flip runReaderT txEnv.sqlBackend $
                rawExecuteCount
                  "INSERT INTO workflow_step_log \
                  \  (workflow_id, step_seq, step_key, schema_version, kind, status, output_json, completed_at) \
                  \VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
                  [ PersistInt64 wid
                  , PersistInt64 (fromIntegral stepSeq)
                  , PersistText sk
                  , PersistInt64 (fromIntegral schemaVer)
                  , PersistText (stepKindToText kind)
                  , PersistText (stepLogStatusToText st)
                  , PersistText (encodeJsonText outVal)
                  , PersistText (formatSqliteUtc now)
                  ]
            pure (Right ())

markStepLogCompensatedFencedTx ::
  WorkflowId -> FencingToken -> Int -> UTCTime -> TxM (Either WorkflowError ())
markStepLogCompensatedFencedTx wfId@(WorkflowId wid) tok stepSeq now = do
  eFence <- assertFencingTokenTx wfId tok now
  case eFence of
    Left err -> pure (Left err)
    Right () ->
      TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            _ <-
              PG.execute
                conn
                "UPDATE workflow_step_log SET status = 'Compensated' WHERE workflow_id = ? AND step_seq = ?"
                (wid, stepSeq)
            pure (Right ())
          TxSqlite -> do
            _ <-
              flip runReaderT txEnv.sqlBackend $
                rawExecuteCount
                  "UPDATE workflow_step_log SET status = 'Compensated' WHERE workflow_id = ? AND step_seq = ?"
                  [PersistInt64 wid, PersistInt64 (fromIntegral stepSeq)]
            pure (Right ())

insertPatchMarkerFencedTx ::
  WorkflowId -> FencingToken -> Text -> UTCTime -> TxM (Either WorkflowError ())
insertPatchMarkerFencedTx wfId@(WorkflowId wid) tok patchId now = do
  eFence <- assertFencingTokenTx wfId tok now
  case eFence of
    Left err -> pure (Left err)
    Right () ->
      TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            _ <-
              PG.execute
                conn
                "INSERT INTO workflow_patch_marker (workflow_id, patch_id, recorded_at) \
                \VALUES (?, ?, ?) ON CONFLICT (workflow_id, patch_id) DO NOTHING"
                (wid, patchId, now)
            pure (Right ())
          TxSqlite -> do
            _ <-
              flip runReaderT txEnv.sqlBackend $
                rawExecuteCount
                  "INSERT OR IGNORE INTO workflow_patch_marker (workflow_id, patch_id, recorded_at) VALUES (?, ?, ?)"
                  [PersistInt64 wid, PersistText patchId, PersistText (formatSqliteUtc now)]
            pure (Right ())

{- | Atomically consumes the oldest unread signal matching @(workflow_id, signal_name)@
and records its step log entry inside the same SQL transaction.
-}
consumeOldestUnreadSignalFencedTx ::
  WorkflowId ->
  FencingToken ->
  Int ->
  SignalName ->
  UTCTime ->
  TxM (Either WorkflowError (Maybe Value))
consumeOldestUnreadSignalFencedTx wfId@(WorkflowId wid) tok stepSeq (SignalName sName) now = do
  eFence <- assertFencingTokenTx wfId tok now
  case eFence of
    Left err -> pure (Left err)
    Right () -> do
      mFound <-
        TxM . ReaderT $ \txEnv ->
          case txEnv.backendHandle of
            TxPostgres conn -> do
              rows <-
                PG.query
                  conn
                  "SELECT id, payload_json::text FROM workflow_signal \
                  \WHERE workflow_id = ? AND signal_name = ? AND consumed_at IS NULL \
                  \ORDER BY id ASC LIMIT 1 FOR UPDATE"
                  (wid, sName) ::
                  IO [(Int64, Text)]
              case rows of
                [(sigId, payloadTxt)] -> do
                  _ <-
                    PG.execute
                      conn
                      "UPDATE workflow_signal SET consumed_at = ? WHERE id = ?"
                      (now, sigId)
                  pure (Just (decodeJsonText payloadTxt))
                _ -> pure Nothing
            TxSqlite ->
              flip runReaderT txEnv.sqlBackend $ do
                rows <-
                  rawSql
                    "SELECT id, payload_json FROM workflow_signal \
                    \WHERE workflow_id = ? AND signal_name = ? AND consumed_at IS NULL \
                    \ORDER BY id ASC LIMIT 1"
                    [PersistInt64 wid, PersistText sName] ::
                    ReaderT SqlBackend IO [(Single Int64, Single Text)]
                case rows of
                  [(Single sigId, Single payloadTxt)] -> do
                    _ <-
                      rawExecuteCount
                        "UPDATE workflow_signal SET consumed_at = ? WHERE id = ?"
                        [PersistText (formatSqliteUtc now), PersistInt64 sigId]
                    pure (Just (decodeJsonText payloadTxt))
                  _ -> pure Nothing
      case mFound of
        Nothing -> pure (Right Nothing)
        Just payloadVal -> do
          eIns <-
            insertStepLogFencedTx
              wfId
              tok
              stepSeq
              (StepKey ("sys.signal:" <> sName))
              1
              StepKindPrimitive
              StepLogCompleted
              payloadVal
              now
          pure (fmap (const (Just payloadVal)) eIns)

{- | Atomically consumes the oldest unread signal matching @(workflow_id, signal_name)@
and records its step log entry inside the same SQL transaction. When no unread
signal exists, atomically transitions the execution to @WaitingSignal@ under the
same row lock so concurrent 'signalWorkflowTx' calls cannot cause a lost wakeup.
-}
consumeOrParkWaitingSignalFencedTx ::
  WorkflowId ->
  FencingToken ->
  Int ->
  SignalName ->
  UTCTime ->
  TxM (Either WorkflowError (Maybe Value))
consumeOrParkWaitingSignalFencedTx wfId tok stepSeq sigName now = do
  eConsumed <- consumeOldestUnreadSignalFencedTx wfId tok stepSeq sigName now
  case eConsumed of
    Left err -> pure (Left err)
    Right (Just payloadVal) -> pure (Right (Just payloadVal))
    Right Nothing -> do
      eParked <-
        updateWorkflowStatusFencedTx
          wfId
          tok
          WfWaitingSignal
          Nothing
          Nothing
          Nothing
          True
          now
      pure (fmap (const Nothing) eParked)

{- | Delivers an idempotent external signal, validating payload size ceiling and
rejecting signals targeting terminal workflow executions. Acquires a row-level
@FOR UPDATE@ lock on PostgreSQL 16 so concurrent signal arrival and @WaitingSignal@
parking serialize cleanly without lost wakeups.
-}
signalWorkflowTx ::
  WorkflowId ->
  SignalName ->
  Text ->
  Value ->
  Int ->
  UTCTime ->
  Int ->
  TxM (Either WorkflowError Bool)
signalWorkflowTx wfId@(WorkflowId wid) (SignalName sName) idemKey payloadVal maxSignalBytes now jobTimeoutSecs
  | T.null (T.strip idemKey) =
      pure (Left (WorkflowInvalidOption "Signal idempotency key must not be blank."))
  | BS.length (encodeJsonBytes payloadVal) > maxSignalBytes =
      pure (Left (WorkflowSignalTooLarge (BS.length (encodeJsonBytes payloadVal)) maxSignalBytes))
  | otherwise = do
      mExec <- loadWorkflowExecutionForUpdateTx wfId
      case mExec of
        Nothing -> pure (Left (WorkflowNotFound wfId))
        Just ex
          | isTerminalWorkflowStatus ex.wfExecStatus ->
              pure (Left (WorkflowTerminalState wfId ex.wfExecStatus))
          | otherwise -> do
              inserted <-
                TxM . ReaderT $ \txEnv ->
                  case txEnv.backendHandle of
                    TxPostgres conn -> do
                      n <-
                        PG.execute
                          conn
                          "INSERT INTO workflow_signal (workflow_id, signal_name, idempotency_key, payload_json, created_at) \
                          \VALUES (?, ?, ?, ?::jsonb, ?) \
                          \ON CONFLICT (workflow_id, idempotency_key) DO NOTHING"
                          (wid, sName, idemKey, encodeJsonBytes payloadVal, now)
                      pure (n == 1)
                    TxSqlite ->
                      flip runReaderT txEnv.sqlBackend $ do
                        n <-
                          rawExecuteCount
                            "INSERT OR IGNORE INTO workflow_signal (workflow_id, signal_name, idempotency_key, payload_json, created_at) \
                            \VALUES (?, ?, ?, ?, ?)"
                            [ PersistInt64 wid
                            , PersistText sName
                            , PersistText idemKey
                            , PersistText (encodeJsonText payloadVal)
                            , PersistText (formatSqliteUtc now)
                            ]
                        pure (n == 1)
              if inserted && ex.wfExecStatus == WfWaitingSignal
                then do
                  mWakeSeq <- wakeWaitingSignalTx wfId now
                  case mWakeSeq of
                    Nothing -> pure (Right inserted)
                    Just wakeSeq -> do
                      eEnq <-
                        enqueueWorkflowResumeTx
                          wfId
                          wakeSeq
                          Nothing
                          ex.wfExecCorrelationId
                          jobTimeoutSecs
                      pure (fmap (const inserted) eEnq)
                else pure (Right inserted)

wakeWaitingSignalTx :: WorkflowId -> UTCTime -> TxM (Maybe Int)
wakeWaitingSignalTx (WorkflowId wid) now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "UPDATE workflow_execution \
            \SET status = 'Pending', lease_owner = NULL, lease_expires_at = NULL, \
            \    wake_seq = wake_seq + 1, updated_at = ? \
            \WHERE id = ? AND status = 'WaitingSignal' \
            \RETURNING wake_seq"
            (now, wid) ::
            IO [Only Int64]
        pure $ case rows of
          [Only ws] -> Just (fromIntegral ws)
          _ -> Nothing
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          updated <-
            rawExecuteCount
              "UPDATE workflow_execution \
              \SET status = 'Pending', lease_owner = NULL, lease_expires_at = NULL, \
              \    wake_seq = wake_seq + 1, updated_at = ? \
              \WHERE id = ? AND status = 'WaitingSignal'"
              [PersistText (formatSqliteUtc now), PersistInt64 wid]
          if updated == 1
            then do
              rows <-
                rawSql
                  "SELECT wake_seq FROM workflow_execution WHERE id = ? LIMIT 1"
                  [PersistInt64 wid] ::
                  ReaderT SqlBackend IO [Single Int64]
              pure $ case rows of
                [Single ws] -> Just (fromIntegral ws)
                _ -> Nothing
            else pure Nothing

updateWorkflowStatusFencedTx ::
  WorkflowId ->
  FencingToken ->
  WorkflowStatus ->
  Maybe Value ->
  Maybe Value ->
  Maybe UTCTime ->
  Bool ->
  UTCTime ->
  TxM (Either WorkflowError ())
updateWorkflowStatusFencedTx wfId@(WorkflowId wid) tok@(FencingToken rawTok) nextStatus mOut mErr mWake releaseLease now =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        n <-
          PG.execute
            conn
            "UPDATE workflow_execution \
            \SET status = ?, \
            \    output_json = COALESCE(?::jsonb, output_json), \
            \    error_json = COALESCE(?::jsonb, error_json), \
            \    wake_at = ?, \
            \    lease_owner = CASE WHEN ? THEN NULL ELSE lease_owner END, \
            \    lease_expires_at = CASE WHEN ? THEN NULL ELSE lease_expires_at END, \
            \    updated_at = ? \
            \WHERE id = ? AND fencing_token = ?"
            ( workflowStatusToText nextStatus
            , fmap encodeJsonBytes mOut
            , fmap encodeJsonBytes mErr
            , mWake
            , releaseLease
            , releaseLease
            , now
            , wid
            , rawTok
            )
        pure (if n == 1 then Right () else Left (WorkflowFencingLost wfId tok))
      TxSqlite -> do
        n <-
          flip runReaderT txEnv.sqlBackend $
            rawExecuteCount
              "UPDATE workflow_execution \
              \SET status = ?, \
              \    output_json = COALESCE(?, output_json), \
              \    error_json = COALESCE(?, error_json), \
              \    wake_at = ?, \
              \    lease_owner = CASE WHEN ? THEN NULL ELSE lease_owner END, \
              \    lease_expires_at = CASE WHEN ? THEN NULL ELSE lease_expires_at END, \
              \    updated_at = ? \
              \WHERE id = ? AND fencing_token = ?"
              [ PersistText (workflowStatusToText nextStatus)
              , maybe PersistNull (PersistText . encodeJsonText) mOut
              , maybe PersistNull (PersistText . encodeJsonText) mErr
              , maybe PersistNull (PersistText . formatSqliteUtc) mWake
              , PersistInt64 (if releaseLease then 1 else 0)
              , PersistInt64 (if releaseLease then 1 else 0)
              , PersistText (formatSqliteUtc now)
              , PersistInt64 wid
              , PersistInt64 rawTok
              ]
        pure (if n == 1 then Right () else Left (WorkflowFencingLost wfId tok))

{- | Atomically releases the lease, transitions to @Pending@ (bounded yield) or
@WaitingTimer@ (durable sleep), increments @wake_seq@ monotonically, and enqueues
the corresponding @workflow.resume@ job inside the same SQL transaction.
-}
yieldOrParkTimerFencedTx ::
  WorkflowId ->
  FencingToken ->
  WorkflowStatus ->
  Maybe UTCTime ->
  Maybe Text ->
  UTCTime ->
  Int ->
  TxM (Either WorkflowError ())
yieldOrParkTimerFencedTx wfId@(WorkflowId wid) tok@(FencingToken rawTok) nextStatus mWake mCorr now jobTimeoutSecs = do
  eWakeSeq <-
    TxM . ReaderT $ \txEnv ->
      case txEnv.backendHandle of
        TxPostgres conn -> do
          rows <-
            PG.query
              conn
              "UPDATE workflow_execution \
              \SET status = ?, wake_at = ?, lease_owner = NULL, lease_expires_at = NULL, \
              \    wake_seq = wake_seq + 1, updated_at = ? \
              \WHERE id = ? AND fencing_token = ? \
              \RETURNING wake_seq"
              (workflowStatusToText nextStatus, mWake, now, wid, rawTok) ::
              IO [Only Int64]
          pure $ case rows of
            [Only ws] -> Right (fromIntegral ws)
            _ -> Left (WorkflowFencingLost wfId tok)
        TxSqlite ->
          flip runReaderT txEnv.sqlBackend $ do
            n <-
              rawExecuteCount
                "UPDATE workflow_execution \
                \SET status = ?, wake_at = ?, lease_owner = NULL, lease_expires_at = NULL, \
                \    wake_seq = wake_seq + 1, updated_at = ? \
                \WHERE id = ? AND fencing_token = ?"
                [ PersistText (workflowStatusToText nextStatus)
                , maybe PersistNull (PersistText . formatSqliteUtc) mWake
                , PersistText (formatSqliteUtc now)
                , PersistInt64 wid
                , PersistInt64 rawTok
                ]
            if n == 1
              then do
                rows <-
                  rawSql
                    "SELECT wake_seq FROM workflow_execution WHERE id = ? LIMIT 1"
                    [PersistInt64 wid] ::
                    ReaderT SqlBackend IO [Single Int64]
                pure $ case rows of
                  [Single ws] -> Right (fromIntegral ws)
                  _ -> Left (WorkflowNotFound wfId)
              else pure (Left (WorkflowFencingLost wfId tok))
  case eWakeSeq of
    Left err -> pure (Left err)
    Right wakeSeq -> enqueueWorkflowResumeTx wfId wakeSeq mWake mCorr jobTimeoutSecs

cancelWorkflowTx ::
  WorkflowId -> Maybe Text -> UTCTime -> TxM (Either WorkflowError WorkflowExecution)
cancelWorkflowTx wfId@(WorkflowId wid) mReason now = do
  mExec <- loadWorkflowExecutionForUpdateTx wfId
  case mExec of
    Nothing -> pure (Left (WorkflowNotFound wfId))
    Just ex
      | isTerminalWorkflowStatus ex.wfExecStatus ->
          pure (Left (WorkflowTerminalState wfId ex.wfExecStatus))
      | otherwise -> do
          let errJson = Just (toJSON ("Cancelled" <> maybe "" (": " <>) mReason))
          updated <-
            TxM . ReaderT $ \txEnv ->
              case txEnv.backendHandle of
                TxPostgres conn -> do
                  n <-
                    PG.execute
                      conn
                      "UPDATE workflow_execution \
                      \SET status = 'Cancelled', error_json = ?::jsonb, lease_owner = NULL, lease_expires_at = NULL, \
                      \    fencing_token = fencing_token + 1, wake_at = NULL, updated_at = ? \
                      \WHERE id = ? \
                      \  AND status NOT IN ('Completed','Failed','CompensationFailed','Cancelled','DeterminismFailed')"
                      (fmap encodeJsonBytes errJson, now, wid)
                  pure (n == 1)
                TxSqlite ->
                  flip runReaderT txEnv.sqlBackend $ do
                    n <-
                      rawExecuteCount
                        "UPDATE workflow_execution \
                        \SET status = 'Cancelled', error_json = ?, lease_owner = NULL, lease_expires_at = NULL, \
                        \    fencing_token = fencing_token + 1, wake_at = NULL, updated_at = ? \
                        \WHERE id = ? \
                        \  AND status NOT IN ('Completed','Failed','CompensationFailed','Cancelled','DeterminismFailed')"
                        [ maybe PersistNull (PersistText . encodeJsonText) errJson
                        , PersistText (formatSqliteUtc now)
                        , PersistInt64 wid
                        ]
                    pure (n == 1)
          mUpdated <- loadWorkflowExecutionTx wfId
          pure $ case (updated, mUpdated) of
            (True, Just row) -> Right row
            (False, Just row) -> Left (WorkflowTerminalState wfId row.wfExecStatus)
            (_, Nothing) -> Left (WorkflowNotFound wfId)

{- | Data-only replay reset: acquires the row lock, rejects actively @Running@ or
@Compensating@ executions, bumps @fencing_token@ and @wake_seq@ BEFORE truncating
@workflow_step_log@ from @step_seq >= fromStep@, and enqueues @workflow.resume@.
-}
resetWorkflowForReplayTx ::
  WorkflowId ->
  Maybe Int ->
  UTCTime ->
  Int ->
  TxM (Either WorkflowError WorkflowExecution)
resetWorkflowForReplayTx wfId@(WorkflowId wid) mFromStep now jobTimeoutSecs = do
  mExec <- loadWorkflowExecutionForUpdateTx wfId
  case mExec of
    Nothing -> pure (Left (WorkflowNotFound wfId))
    Just ex
      | ex.wfExecStatus `elem` [WfRunning, WfCompensating] ->
          pure
            ( Left
                ( WorkflowInvalidOption
                    "Cannot replay an actively Running or Compensating workflow; cancel it or wait for lease expiry first."
                )
            )
      | otherwise ->
          case mFromStep of
            Just n | n < 1 -> pure (Left (WorkflowInvalidOption "--from-step must be >= 1."))
            _ -> do
              eWakeSeq <-
                TxM . ReaderT $ \txEnv ->
                  case txEnv.backendHandle of
                    TxPostgres conn -> do
                      rows <-
                        PG.query
                          conn
                          "UPDATE workflow_execution \
                          \SET status = 'Pending', error_json = NULL, output_json = NULL, \
                          \    lease_owner = NULL, lease_expires_at = NULL, wake_at = NULL, \
                          \    fencing_token = fencing_token + 1, wake_seq = wake_seq + 1, updated_at = ? \
                          \WHERE id = ? AND status NOT IN ('Running','Compensating') \
                          \RETURNING wake_seq"
                          (now, wid) ::
                          IO [Only Int64]
                      case rows of
                        [Only ws] -> do
                          case mFromStep of
                            Just fromSeq -> do
                              _ <-
                                PG.execute
                                  conn
                                  "DELETE FROM workflow_step_log WHERE workflow_id = ? AND step_seq >= ?"
                                  (wid, fromSeq)
                              pure ()
                            Nothing -> pure ()
                          pure (Right (fromIntegral ws))
                        _ ->
                          pure
                            ( Left
                                ( WorkflowInvalidOption
                                    "Cannot replay an actively Running or Compensating workflow."
                                )
                            )
                    TxSqlite ->
                      flip runReaderT txEnv.sqlBackend $ do
                        n <-
                          rawExecuteCount
                            "UPDATE workflow_execution \
                            \SET status = 'Pending', error_json = NULL, output_json = NULL, \
                            \    lease_owner = NULL, lease_expires_at = NULL, wake_at = NULL, \
                            \    fencing_token = fencing_token + 1, wake_seq = wake_seq + 1, updated_at = ? \
                            \WHERE id = ? AND status NOT IN ('Running','Compensating')"
                            [PersistText (formatSqliteUtc now), PersistInt64 wid]
                        if n == 1
                          then do
                            case mFromStep of
                              Just fromSeq -> do
                                _ <-
                                  rawExecuteCount
                                    "DELETE FROM workflow_step_log WHERE workflow_id = ? AND step_seq >= ?"
                                    [PersistInt64 wid, PersistInt64 (fromIntegral fromSeq)]
                                pure ()
                              Nothing -> pure ()
                            rows <-
                              rawSql
                                "SELECT wake_seq FROM workflow_execution WHERE id = ? LIMIT 1"
                                [PersistInt64 wid] ::
                                ReaderT SqlBackend IO [Single Int64]
                            pure $ case rows of
                              [Single ws] -> Right (fromIntegral ws)
                              _ -> Left (WorkflowNotFound wfId)
                          else
                            pure
                              ( Left
                                  ( WorkflowInvalidOption
                                      "Cannot replay an actively Running or Compensating workflow."
                                  )
                              )
              case eWakeSeq of
                Left err -> pure (Left err)
                Right nextWakeSeq -> do
                  eEnq <- enqueueWorkflowResumeTx wfId nextWakeSeq Nothing ex.wfExecCorrelationId jobTimeoutSecs
                  case eEnq of
                    Left err -> pure (Left err)
                    Right () -> do
                      mUpdated <- loadWorkflowExecutionTx wfId
                      pure (maybe (Left (WorkflowNotFound wfId)) Right mUpdated)

{- | Global stale-lease and due-timer reaper guarded by PostgreSQL advisory lock
class @1819436655@ (transaction-scoped @pg_try_advisory_xact_lock@). Increments
@fencing_token@ and @wake_seq@ atomically on reclaimed executions so zombie workers
cannot commit and wakeups never collide in @job_queue@.
-}
reapExpiredWorkflowLeasesTx :: UTCTime -> Int -> TxM (Either WorkflowError [WorkflowId])
reapExpiredWorkflowLeasesTx now jobTimeoutSecs = do
  reclaimed <-
    TxM . ReaderT $ \txEnv ->
      case txEnv.backendHandle of
        TxPostgres conn -> do
          lockRows <-
            PG.query
              conn
              "SELECT pg_try_advisory_xact_lock(?, ?)"
              (workflowReaperAdvisoryLockClass, workflowReaperAdvisoryLockKey) ::
              IO [Only Bool]
          case lockRows of
            [Only True] -> do
              rows <-
                PG.query
                  conn
                  "UPDATE workflow_execution \
                  \SET status = CASE WHEN status = 'Compensating' THEN 'Compensating' ELSE 'Pending' END, \
                  \    lease_owner = NULL, lease_expires_at = NULL, \
                  \    wake_at = NULL, fencing_token = fencing_token + 1, wake_seq = wake_seq + 1, updated_at = ? \
                  \WHERE (status IN ('Running', 'Compensating') AND lease_expires_at IS NOT NULL AND lease_expires_at <= ?) \
                  \   OR (status = 'WaitingTimer' AND wake_at IS NOT NULL AND wake_at <= ?) \
                  \RETURNING id, wake_seq, correlation_id"
                  (now, now, now) ::
                  IO [(Int64, Int64, Maybe Text)]
              pure [(WorkflowId wid, fromIntegral wSeq, mCorr) | (wid, wSeq, mCorr) <- rows]
            _ -> pure []
        TxSqlite ->
          flip runReaderT txEnv.sqlBackend $ do
            let nowTxt = formatSqliteUtc now
            rows <-
              rawSql
                "SELECT id, wake_seq, correlation_id FROM workflow_execution \
                \WHERE (status IN ('Running', 'Compensating') AND lease_expires_at IS NOT NULL AND lease_expires_at <= ?) \
                \   OR (status = 'WaitingTimer' AND wake_at IS NOT NULL AND wake_at <= ?)"
                [PersistText nowTxt, PersistText nowTxt] ::
                ReaderT SqlBackend IO [(Single Int64, Single Int64, Single (Maybe Text))]
            _ <-
              rawExecuteCount
                "UPDATE workflow_execution \
                \SET status = CASE WHEN status = 'Compensating' THEN 'Compensating' ELSE 'Pending' END, \
                \    lease_owner = NULL, lease_expires_at = NULL, \
                \    wake_at = NULL, fencing_token = fencing_token + 1, wake_seq = wake_seq + 1, updated_at = ? \
                \WHERE (status IN ('Running', 'Compensating') AND lease_expires_at IS NOT NULL AND lease_expires_at <= ?) \
                \   OR (status = 'WaitingTimer' AND wake_at IS NOT NULL AND wake_at <= ?)"
                [PersistText nowTxt, PersistText nowTxt, PersistText nowTxt]
            pure
              [(WorkflowId wid, fromIntegral wSeq + 1, mCorr) | (Single wid, Single wSeq, Single mCorr) <- rows]
  enqueueAll reclaimed
  where
    enqueueAll :: [(WorkflowId, Int, Maybe Text)] -> TxM (Either WorkflowError [WorkflowId])
    enqueueAll [] = pure (Right [])
    enqueueAll ((wfId, wakeSeq, mCorr) : rest) = do
      eOne <- enqueueWorkflowResumeTx wfId wakeSeq Nothing mCorr jobTimeoutSecs
      case eOne of
        Left err -> pure (Left err)
        Right () -> fmap (wfId :) <$> enqueueAll rest

loadWorkflowExecutionForUpdateTx :: WorkflowId -> TxM (Maybe WorkflowExecution)
loadWorkflowExecutionForUpdateTx wfId@(WorkflowId wid) =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, workflow_name, workflow_version, idempotency_key, status, \
            \       input_json::text, output_json::text, error_json::text, \
            \       lease_owner, lease_expires_at, fencing_token, correlation_id, \
            \       trace_id, wake_at, created_at, updated_at \
            \FROM workflow_execution WHERE id = ? LIMIT 1 FOR UPDATE"
            (Only wid) ::
            IO
              [ (Int64, Text, Int, Text, Text, Text, Maybe Text, Maybe Text)
                :. (Maybe Text, Maybe UTCTime, Int64, Maybe Text, Maybe Text, Maybe UTCTime, UTCTime, UTCTime)
              ]
        pure $ case rows of
          [(a :. b)] -> Just (pgExecRowToRecord a b)
          _ -> Nothing
      TxSqlite -> runReaderT ((loadWorkflowExecutionTx wfId).unTxM) txEnv

loadWorkflowExecutionTx :: WorkflowId -> TxM (Maybe WorkflowExecution)
loadWorkflowExecutionTx (WorkflowId wid) =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, workflow_name, workflow_version, idempotency_key, status, \
            \       input_json::text, output_json::text, error_json::text, \
            \       lease_owner, lease_expires_at, fencing_token, correlation_id, \
            \       trace_id, wake_at, created_at, updated_at \
            \FROM workflow_execution WHERE id = ? LIMIT 1"
            (Only wid) ::
            IO
              [ (Int64, Text, Int, Text, Text, Text, Maybe Text, Maybe Text)
                :. (Maybe Text, Maybe UTCTime, Int64, Maybe Text, Maybe Text, Maybe UTCTime, UTCTime, UTCTime)
              ]
        pure $ case rows of
          [(a :. b)] -> Just (pgExecRowToRecord a b)
          _ -> Nothing
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT id, workflow_name, workflow_version, idempotency_key, status, \
              \       input_json, output_json, error_json, \
              \       lease_owner, lease_expires_at, fencing_token, correlation_id, \
              \       trace_id, wake_at, created_at, updated_at \
              \FROM workflow_execution WHERE id = ? LIMIT 1"
              [PersistInt64 wid] ::
              ReaderT SqlBackend IO [SqliteExecRow]
          pure $ case rows of
            (r : _) -> Just (sqliteExecRowToRecord r)
            [] -> Nothing

type SqliteExecRow =
  ( ( Single Int64
    , Single Text
    , Single Int
    , Single Text
    , Single Text
    , Single Text
    , Single (Maybe Text)
    , Single (Maybe Text)
    )
  , ( Single (Maybe Text)
    , Single (Maybe Text)
    , Single Int64
    , Single (Maybe Text)
    , Single (Maybe Text)
    , Single (Maybe Text)
    , Single Text
    , Single Text
    )
  )

pgExecRowToRecord ::
  (Int64, Text, Int, Text, Text, Text, Maybe Text, Maybe Text) ->
  (Maybe Text, Maybe UTCTime, Int64, Maybe Text, Maybe Text, Maybe UTCTime, UTCTime, UTCTime) ->
  WorkflowExecution
pgExecRowToRecord
  (wid, name, ver, idem, stTxt, inTxt, mOutTxt, mErrTxt)
  (mOwner, mLeaseExp, fTok, mCorr, mTrace, mWake, createdAt, updatedAt) =
    WorkflowExecution
      { wfExecId = WorkflowId wid
      , wfExecName = name
      , wfExecVersion = ver
      , wfExecIdempotencyKey = idem
      , wfExecStatus = either (const WfFailed) id (workflowStatusFromText stTxt)
      , wfExecInput = decodeJsonText inTxt
      , wfExecOutput = fmap decodeJsonText mOutTxt
      , wfExecError = fmap decodeJsonText mErrTxt
      , wfExecLeaseOwner = mOwner
      , wfExecLeaseExpiresAt = mLeaseExp
      , wfExecFencingToken = FencingToken fTok
      , wfExecCorrelationId = mCorr
      , wfExecTraceId = mTrace
      , wfExecWakeAt = mWake
      , wfExecCreatedAt = createdAt
      , wfExecUpdatedAt = updatedAt
      }

sqliteExecRowToRecord :: SqliteExecRow -> WorkflowExecution
sqliteExecRowToRecord
  ( ( Single wid
      , Single name
      , Single ver
      , Single idem
      , Single stTxt
      , Single inTxt
      , Single mOutTxt
      , Single mErrTxt
      )
    , ( Single mOwner
        , Single mLeaseExpTxt
        , Single fTok
        , Single mCorr
        , Single mTrace
        , Single mWakeTxt
        , Single createdTxt
        , Single updatedTxt
        )
    ) =
    WorkflowExecution
      { wfExecId = WorkflowId wid
      , wfExecName = name
      , wfExecVersion = ver
      , wfExecIdempotencyKey = idem
      , wfExecStatus = either (const WfFailed) id (workflowStatusFromText stTxt)
      , wfExecInput = decodeJsonText inTxt
      , wfExecOutput = fmap decodeJsonText mOutTxt
      , wfExecError = fmap decodeJsonText mErrTxt
      , wfExecLeaseOwner = mOwner
      , wfExecLeaseExpiresAt = fmap parseSqliteUtc mLeaseExpTxt
      , wfExecFencingToken = FencingToken fTok
      , wfExecCorrelationId = mCorr
      , wfExecTraceId = mTrace
      , wfExecWakeAt = fmap parseSqliteUtc mWakeTxt
      , wfExecCreatedAt = parseSqliteUtc createdTxt
      , wfExecUpdatedAt = parseSqliteUtc updatedTxt
      }

loadWorkflowStepLogsTx :: WorkflowId -> TxM [WorkflowStepLogEntry]
loadWorkflowStepLogsTx wfId@(WorkflowId wid) =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT step_seq, step_key, schema_version, kind, status, output_json::text, completed_at \
            \FROM workflow_step_log WHERE workflow_id = ? ORDER BY step_seq ASC"
            (Only wid) ::
            IO [(Int, Text, Int, Text, Text, Text, UTCTime)]
        pure
          [ WorkflowStepLogEntry
              { wslWorkflowId = wfId
              , wslStepSeq = sSeq
              , wslStepKey = StepKey sKey
              , wslSchemaVersion = sVer
              , wslKind = either (const StepKindPrimitive) id (stepKindFromText kTxt)
              , wslStatus = either (const StepLogCompleted) id (stepLogStatusFromText stTxt)
              , wslOutput = decodeJsonText outTxt
              , wslCompletedAt = compAt
              }
          | (sSeq, sKey, sVer, kTxt, stTxt, outTxt, compAt) <- rows
          ]
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT step_seq, step_key, schema_version, kind, status, output_json, completed_at \
              \FROM workflow_step_log WHERE workflow_id = ? ORDER BY step_seq ASC"
              [PersistInt64 wid] ::
              ReaderT
                SqlBackend
                IO
                [(Single Int, Single Text, Single Int, Single Text, Single Text, Single Text, Single Text)]
          pure
            [ WorkflowStepLogEntry
                { wslWorkflowId = wfId
                , wslStepSeq = sSeq
                , wslStepKey = StepKey sKey
                , wslSchemaVersion = sVer
                , wslKind = either (const StepKindPrimitive) id (stepKindFromText kTxt)
                , wslStatus = either (const StepLogCompleted) id (stepLogStatusFromText stTxt)
                , wslOutput = decodeJsonText outTxt
                , wslCompletedAt = parseSqliteUtc compTxt
                }
            | (Single sSeq, Single sKey, Single sVer, Single kTxt, Single stTxt, Single outTxt, Single compTxt) <-
                rows
            ]

loadWorkflowPatchMarkersTx :: WorkflowId -> TxM [WorkflowPatchMarker]
loadWorkflowPatchMarkersTx wfId@(WorkflowId wid) =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT patch_id, recorded_at FROM workflow_patch_marker WHERE workflow_id = ? ORDER BY patch_id ASC"
            (Only wid) ::
            IO [(Text, UTCTime)]
        pure [WorkflowPatchMarker wfId pid ts | (pid, ts) <- rows]
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT patch_id, recorded_at FROM workflow_patch_marker WHERE workflow_id = ? ORDER BY patch_id ASC"
              [PersistInt64 wid] ::
              ReaderT SqlBackend IO [(Single Text, Single Text)]
          pure [WorkflowPatchMarker wfId pid (parseSqliteUtc ts) | (Single pid, Single ts) <- rows]

loadWorkflowSignalsTx :: WorkflowId -> TxM [WorkflowSignalEntry]
loadWorkflowSignalsTx wfId@(WorkflowId wid) =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT id, signal_name, idempotency_key, payload_json::text, consumed_at, created_at \
            \FROM workflow_signal WHERE workflow_id = ? ORDER BY id ASC"
            (Only wid) ::
            IO [(Int64, Text, Text, Text, Maybe UTCTime, UTCTime)]
        pure
          [ WorkflowSignalEntry sid wfId (SignalName sn) ik (decodeJsonText pt) mCons cr
          | (sid, sn, ik, pt, mCons, cr) <- rows
          ]
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT id, signal_name, idempotency_key, payload_json, consumed_at, created_at \
              \FROM workflow_signal WHERE workflow_id = ? ORDER BY id ASC"
              [PersistInt64 wid] ::
              ReaderT
                SqlBackend
                IO
                [(Single Int64, Single Text, Single Text, Single Text, Single (Maybe Text), Single Text)]
          pure
            [ WorkflowSignalEntry
                sid
                wfId
                (SignalName sn)
                ik
                (decodeJsonText pt)
                (fmap parseSqliteUtc mCons)
                (parseSqliteUtc cr)
            | (Single sid, Single sn, Single ik, Single pt, Single mCons, Single cr) <- rows
            ]

inspectWorkflowTx :: WorkflowId -> TxM (Maybe WorkflowInspection)
inspectWorkflowTx wfId = do
  mExec <- loadWorkflowExecutionTx wfId
  case mExec of
    Nothing -> pure Nothing
    Just ex -> do
      steps <- loadWorkflowStepLogsTx wfId
      patches <- loadWorkflowPatchMarkersTx wfId
      sigs <- loadWorkflowSignalsTx wfId
      pure
        (Just WorkflowInspection {wiExecution = ex, wiSteps = steps, wiPatches = patches, wiSignals = sigs})

listWorkflowExecutionsTx ::
  Maybe WorkflowStatus ->
  Maybe Text ->
  Int ->
  TxM [WorkflowExecution]
listWorkflowExecutionsTx mStatus mName rawLimit =
  let lim = max 1 (min 500 rawLimit)
      mStTxt = fmap workflowStatusToText mStatus
   in TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            rows <-
              PG.query
                conn
                "SELECT id, workflow_name, workflow_version, idempotency_key, status, \
                \       input_json::text, output_json::text, error_json::text, \
                \       lease_owner, lease_expires_at, fencing_token, correlation_id, \
                \       trace_id, wake_at, created_at, updated_at \
                \FROM workflow_execution \
                \WHERE (?::text IS NULL OR status = ?::text) \
                \  AND (?::text IS NULL OR workflow_name = ?::text) \
                \ORDER BY id DESC LIMIT ?"
                (mStTxt, mStTxt, mName, mName, lim) ::
                IO
                  [ (Int64, Text, Int, Text, Text, Text, Maybe Text, Maybe Text)
                    :. (Maybe Text, Maybe UTCTime, Int64, Maybe Text, Maybe Text, Maybe UTCTime, UTCTime, UTCTime)
                  ]
            pure [pgExecRowToRecord a b | (a :. b) <- rows]
          TxSqlite ->
            flip runReaderT txEnv.sqlBackend $ do
              rows <-
                rawSql
                  "SELECT id, workflow_name, workflow_version, idempotency_key, status, \
                  \       input_json, output_json, error_json, \
                  \       lease_owner, lease_expires_at, fencing_token, correlation_id, \
                  \       trace_id, wake_at, created_at, updated_at \
                  \FROM workflow_execution \
                  \WHERE (? IS NULL OR status = ?) \
                  \  AND (? IS NULL OR workflow_name = ?) \
                  \ORDER BY id DESC LIMIT ?"
                  [ maybe PersistNull PersistText mStTxt
                  , maybe PersistNull PersistText mStTxt
                  , maybe PersistNull PersistText mName
                  , maybe PersistNull PersistText mName
                  , PersistInt64 (fromIntegral lim)
                  ] ::
                  ReaderT SqlBackend IO [SqliteExecRow]
              pure (map sqliteExecRowToRecord rows)
