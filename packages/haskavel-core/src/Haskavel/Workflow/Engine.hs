{- |
Module      : Haskavel.Workflow.Engine
Description : Deterministic replay runner, saga compensation executor, and job_queue integration.
License     : MIT

Executes 'WorkflowM' programs deterministically over persisted step logs,
enforcing 'StepKey' and 'SchemaVersion' parity on replay, transactional
'stepTx' vs. at-least-once 'activity' semantics, non-seq 'patched' evolution,
bounded continuation passes, durable timers/signals, and LIFO compensations.
-}
module Haskavel.Workflow.Engine (
  startWorkflow,
  signalWorkflow,
  cancelWorkflow,
  replayWorkflow,
  inspectWorkflow,
  listWorkflows,
  reapExpiredWorkflowLeases,
  runWorkflowPass,
  registerWorkflowResumeJob,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.Word (Word64, Word8)
import Database.PostgreSQL.Simple qualified as PG
import Database.Sqlite qualified as Sqlite
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (AppEnv (..), AppM, runAppM)
import Haskavel.Data (transaction, transaction_)
import Haskavel.Data.Tx (TxInfrastructureError)
import Haskavel.Jobs (JobDefinition (..), JobError (..), JobRegistry, registerJob)
import Haskavel.Services (Clock (..), LogLevel (..), logWithLevel)
import Haskavel.Workflow.Store (
  cancelWorkflowTx,
  claimWorkflowExecutionTx,
  consumeOrParkWaitingSignalFencedTx,
  insertPatchMarkerFencedTx,
  insertStepLogFencedTx,
  inspectWorkflowTx,
  listWorkflowExecutionsTx,
  loadWorkflowExecutionTx,
  loadWorkflowPatchMarkersTx,
  loadWorkflowStepLogsTx,
  markStepLogCompensatedFencedTx,
  reapExpiredWorkflowLeasesTx,
  renewWorkflowLeaseTx,
  resetWorkflowForReplayTx,
  signalWorkflowTx,
  startWorkflowTx,
  updateWorkflowStatusFencedTx,
  yieldOrParkTimerFencedTx,
 )
import Haskavel.Workflow.Types (
  CompensationPolicy (..),
  SchemaVersion,
  SignalName (..),
  StepKey (..),
  StepKind (..),
  StepLogStatus (..),
  WorkflowDefinition (..),
  WorkflowEngineConfig (..),
  WorkflowError (..),
  WorkflowExecution (..),
  WorkflowId (..),
  WorkflowInspection,
  WorkflowM (..),
  WorkflowPassOutcome (..),
  WorkflowPatchMarker (..),
  WorkflowRegistry,
  WorkflowResumeJobV1 (..),
  WorkflowStatus (..),
  WorkflowStepLogEntry (..),
  activityIdempotencyKey,
  compensationIdempotencyKey,
  lookupWorkflowDefinition,
  stepKindToText,
  validateWorkflowDialect,
  workflowResumeJobType,
 )
import Numeric (showHex)

-- * High-level AppM operations

startWorkflow ::
  WorkflowEngineConfig ->
  Text ->
  Int ->
  Text ->
  Value ->
  Maybe Text ->
  Maybe Text ->
  AppM (Either WorkflowError WorkflowId)
startWorkflow cfg wfName wfVer idemKey inputVal mCorr mTrace = do
  env <- ask
  case validateWorkflowDialect cfg env.config.dbDialect of
    Left err -> pure (Left err)
    Right () -> do
      now <- liftIO env.clock.nowUtc
      transaction $
        startWorkflowTx wfName wfVer idemKey inputVal mCorr mTrace now cfg.wfJobTimeoutSeconds

signalWorkflow ::
  WorkflowEngineConfig ->
  WorkflowId ->
  SignalName ->
  Text ->
  Value ->
  AppM (Either WorkflowError Bool)
signalWorkflow cfg wfId sigName idemKey payloadVal = do
  env <- ask
  now <- liftIO env.clock.nowUtc
  transaction $
    signalWorkflowTx wfId sigName idemKey payloadVal cfg.wfMaxSignalBytes now cfg.wfJobTimeoutSeconds

cancelWorkflow :: WorkflowId -> Maybe Text -> AppM (Either WorkflowError WorkflowExecution)
cancelWorkflow wfId mReason = do
  env <- ask
  now <- liftIO env.clock.nowUtc
  transaction (cancelWorkflowTx wfId mReason now)

replayWorkflow ::
  WorkflowEngineConfig ->
  WorkflowId ->
  Maybe Int ->
  AppM (Either WorkflowError WorkflowExecution)
replayWorkflow cfg wfId mFromStep = do
  env <- ask
  now <- liftIO env.clock.nowUtc
  transaction (resetWorkflowForReplayTx wfId mFromStep now cfg.wfJobTimeoutSeconds)

inspectWorkflow :: WorkflowId -> AppM (Maybe WorkflowInspection)
inspectWorkflow wfId = transaction_ (inspectWorkflowTx wfId)

listWorkflows :: Maybe WorkflowStatus -> Maybe Text -> Int -> AppM [WorkflowExecution]
listWorkflows mStatus mName limitN = transaction_ (listWorkflowExecutionsTx mStatus mName limitN)

reapExpiredWorkflowLeases :: WorkflowEngineConfig -> AppM (Either WorkflowError [WorkflowId])
reapExpiredWorkflowLeases cfg = do
  env <- ask
  case validateWorkflowDialect cfg env.config.dbDialect of
    Left err -> pure (Left err)
    Right () -> do
      now <- liftIO env.clock.nowUtc
      transaction (reapExpiredWorkflowLeasesTx now cfg.wfJobTimeoutSeconds)

-- * Deterministic replay engine

data ReplayState = ReplayState
  { rsStepSeq :: !Int
  , rsNewStepsExecuted :: !Int
  , rsPassStartMonoNs :: !Word64
  , rsStepMap :: !(Map Int WorkflowStepLogEntry)
  , rsMaxRecordedSeq :: !Int
  , rsPatches :: !(Set Text)
  }

data EngineStop
  = StopYielded !Int
  | StopWaitingTimer !UTCTime !Int
  | StopWaitingSignal !SignalName
  | StopDeterminism !Text !Int
  | StopFailed !Text
  | StopFencingLost

runWorkflowPass ::
  WorkflowEngineConfig ->
  WorkflowRegistry ->
  WorkflowId ->
  AppM (Either WorkflowError WorkflowPassOutcome)
runWorkflowPass cfg registry wfId = do
  env <- ask
  case validateWorkflowDialect cfg env.config.dbDialect of
    Left err -> pure (Left err)
    Right () -> do
      nowClaim <- liftIO env.clock.nowUtc
      mExec <-
        transaction_ $
          claimWorkflowExecutionTx wfId cfg.wfWorkerId nowClaim cfg.wfLeaseSeconds
      case mExec of
        Nothing -> pure (Right WorkflowPassNotClaimed)
        Just exec ->
          case lookupWorkflowDefinition exec.wfExecName exec.wfExecVersion registry of
            Nothing -> do
              -- Release lease back to Pending (preserving Compensating if already compensating)
              -- rather than failing permanently so rolling deployments can retry on a newer worker.
              nowErr <- liftIO env.clock.nowUtc
              let releaseStatus =
                    if exec.wfExecStatus == WfCompensating then WfCompensating else WfPending
              _ <-
                transaction $
                  updateWorkflowStatusFencedTx
                    wfId
                    exec.wfExecFencingToken
                    releaseStatus
                    Nothing
                    Nothing
                    Nothing
                    True
                    nowErr
              pure (Left (WorkflowUnknownName exec.wfExecName exec.wfExecVersion))
            Just def -> executeClaimedPass env cfg exec def

executeClaimedPass ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowExecution ->
  WorkflowDefinition ->
  AppM (Either WorkflowError WorkflowPassOutcome)
executeClaimedPass env cfg exec def
  | exec.wfExecStatus == WfCompensating =
      let origErr =
            case exec.wfExecError of
              Just (Object obj)
                | Just (String msg) <- KM.lookup "error" obj -> msg
              _ -> "Resumed compensation after worker failure"
       in runCompensationsAndFail env cfg exec def origErr
  | otherwise = executeForwardPass env cfg exec def

executeForwardPass ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowExecution ->
  WorkflowDefinition ->
  AppM (Either WorkflowError WorkflowPassOutcome)
executeForwardPass env cfg exec def = do
  let wfId = exec.wfExecId
      tok = exec.wfExecFencingToken
  stepLogs <- transaction_ (loadWorkflowStepLogsTx wfId)
  patchMarkers <- transaction_ (loadWorkflowPatchMarkersTx wfId)
  passStartNs <- liftIO env.clock.monotonicNsec
  let stepMap = Map.fromList [(s.wslStepSeq, s) | s <- stepLogs]
      maxSeq = if Map.null stepMap then 0 else fst (Map.findMax stepMap)
      initState =
        ReplayState
          { rsStepSeq = 1
          , rsNewStepsExecuted = 0
          , rsPassStartMonoNs = passStartNs
          , rsStepMap = stepMap
          , rsMaxRecordedSeq = maxSeq
          , rsPatches = Set.fromList (map (.wpmPatchId) patchMarkers)
          }
  outcome <- liftIO (evalWf env cfg exec initState (def.wfDefRun exec.wfExecInput))
  case outcome of
    Right (stFinal, outVal)
      | stFinal.rsStepSeq <= stFinal.rsMaxRecordedSeq ->
          let msg =
                "Determinism mismatch: workflow completed at step_seq "
                  <> T.pack (show (stFinal.rsStepSeq - 1))
                  <> " with unvisited recorded step_seq up to "
                  <> T.pack (show stFinal.rsMaxRecordedSeq)
           in failDeterminism env exec msg stFinal.rsStepSeq
      | otherwise -> do
          nowDone <- liftIO env.clock.nowUtc
          eUpd <-
            transaction $
              updateWorkflowStatusFencedTx wfId tok WfCompleted (Just outVal) Nothing Nothing True nowDone
          pure $ case eUpd of
            Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
            Left err -> Left err
            Right () -> Right (WorkflowPassCompleted outVal)
    Left StopFencingLost ->
      pure (Right WorkflowPassFencingLost)
    Left (StopYielded nextSeq) -> do
      nowY <- liftIO env.clock.nowUtc
      eUpd <-
        transaction $
          yieldOrParkTimerFencedTx
            wfId
            tok
            WfPending
            Nothing
            exec.wfExecCorrelationId
            nowY
            cfg.wfJobTimeoutSeconds
      pure $ case eUpd of
        Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
        Left err -> Left err
        Right () -> Right (WorkflowPassYielded nextSeq)
    Left (StopWaitingTimer targetUtc _) -> do
      nowW <- liftIO env.clock.nowUtc
      eUpd <-
        transaction $
          yieldOrParkTimerFencedTx
            wfId
            tok
            WfWaitingTimer
            (Just targetUtc)
            exec.wfExecCorrelationId
            nowW
            cfg.wfJobTimeoutSeconds
      pure $ case eUpd of
        Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
        Left err -> Left err
        Right () -> Right (WorkflowPassWaitingTimer targetUtc)
    Left (StopWaitingSignal sigName) ->
      -- WaitingSignal status and lease release were already committed atomically with the
      -- empty unread-signal check inside consumeOrParkWaitingSignalFencedTx.
      pure (Right (WorkflowPassWaitingSignal sigName))
    Left (StopDeterminism msg seqNum) ->
      failDeterminism env exec msg seqNum
    Left (StopFailed errMsg) ->
      runCompensationsAndFail env cfg exec def errMsg

failDeterminism ::
  AppEnv ->
  WorkflowExecution ->
  Text ->
  Int ->
  AppM (Either WorkflowError WorkflowPassOutcome)
failDeterminism env exec msg seqNum = do
  let wfId = exec.wfExecId
      tok = exec.wfExecFencingToken
  nowD <- liftIO env.clock.nowUtc
  liftIO $
    logWithLevel
      env.logger
      LogError
      exec.wfExecCorrelationId
      "workflow.determinism_failed"
      ( Map.fromList
          [ ("workflowId", toJSON wfId)
          , ("workflowName", toJSON exec.wfExecName)
          , ("stepSeq", toJSON seqNum)
          , ("traceId", toJSON exec.wfExecTraceId)
          , ("error", toJSON msg)
          ]
      )
  eUpd <-
    transaction $
      updateWorkflowStatusFencedTx
        wfId
        tok
        WfDeterminismFailed
        Nothing
        (Just (object ["error" .= msg, "stepSeq" .= seqNum]))
        Nothing
        True
        nowD
  pure $ case eUpd of
    Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
    Left err -> Left err
    Right () -> Right (WorkflowPassDeterminismFailed msg)

runCompensationsAndFail ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowExecution ->
  WorkflowDefinition ->
  Text ->
  AppM (Either WorkflowError WorkflowPassOutcome)
runCompensationsAndFail env cfg exec def errMsg = do
  let wfId = exec.wfExecId
      tok = exec.wfExecFencingToken
  nowStart <- liftIO env.clock.nowUtc
  eMarkComp <-
    transaction $
      updateWorkflowStatusFencedTx
        wfId
        tok
        WfCompensating
        Nothing
        (Just (object ["error" .= errMsg]))
        Nothing
        False
        nowStart
  case eMarkComp of
    Left (WorkflowFencingLost _ _) -> pure (Right WorkflowPassFencingLost)
    Left err -> pure (Left err)
    Right () -> do
      latestLogs <- transaction_ (loadWorkflowStepLogsTx wfId)
      let pendingComps =
            [ s
            | s <- reverse latestLogs
            , s.wslKind == StepKindCompensationReg
            , s.wslStatus == StepLogCompleted
            ]
      compRes <- runLifoComps pendingComps
      nowEnd <- liftIO env.clock.nowUtc
      case compRes of
        Left (WorkflowFencingLost _ _) -> pure (Right WorkflowPassFencingLost)
        Left (WorkflowCompensationExhausted compErr) -> do
          liftIO $
            logWithLevel
              env.logger
              LogError
              exec.wfExecCorrelationId
              "workflow.compensation_failed"
              ( Map.fromList
                  [ ("workflowId", toJSON wfId)
                  , ("workflowName", toJSON exec.wfExecName)
                  , ("error", toJSON compErr)
                  , ("originalError", toJSON errMsg)
                  ]
              )
          eUpd <-
            transaction $
              updateWorkflowStatusFencedTx
                wfId
                tok
                WfCompensationFailed
                Nothing
                (Just (object ["error" .= compErr, "originalError" .= errMsg]))
                Nothing
                True
                nowEnd
          pure $ case eUpd of
            Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
            Left err -> Left err
            Right () -> Right (WorkflowPassCompensationFailed compErr)
        Left err -> pure (Left err)
        Right () -> do
          eUpd <-
            transaction $
              updateWorkflowStatusFencedTx
                wfId
                tok
                WfFailed
                Nothing
                (Just (object ["error" .= errMsg]))
                Nothing
                True
                nowEnd
          pure $ case eUpd of
            Left (WorkflowFencingLost _ _) -> Right WorkflowPassFencingLost
            Left err -> Left err
            Right () -> Right (WorkflowPassFailed errMsg)
  where
    maxRetries :: Int
    maxRetries = max 1 cfg.wfCompensationPolicy.compMaxRetries

    runLifoComps :: [WorkflowStepLogEntry] -> AppM (Either WorkflowError ())
    runLifoComps [] = pure (Right ())
    runLifoComps (entry : rest) = do
      case parseCompReg entry.wslOutput of
        Left parseErr -> pure (Left (WorkflowCompensationExhausted parseErr))
        Right (handlerName, compPayload) ->
          case Map.lookup handlerName def.wfDefCompensations of
            Nothing ->
              pure
                ( Left
                    ( WorkflowCompensationExhausted
                        ("Unregistered compensation handler: " <> handlerName)
                    )
                )
            Just handlerFn -> do
              let idemKey = compensationIdempotencyKey exec.wfExecId entry.wslStepSeq
              eAttempt <- tryCompRetries 1 handlerFn compPayload idemKey
              case eAttempt of
                Left err -> pure (Left err)
                Right () -> do
                  nowC <- liftIO env.clock.nowUtc
                  eMarked <-
                    transaction $
                      markStepLogCompensatedFencedTx exec.wfExecId exec.wfExecFencingToken entry.wslStepSeq nowC
                  case eMarked of
                    Left err -> pure (Left err)
                    Right () -> do
                      renewed <- liftIO (renewAfterStep env cfg exec)
                      if renewed
                        then runLifoComps rest
                        else pure (Left (WorkflowFencingLost exec.wfExecId exec.wfExecFencingToken))

    tryCompRetries ::
      Int -> (Value -> Text -> AppM ()) -> Value -> Text -> AppM (Either WorkflowError ())
    tryCompRetries attempt fn payloadVal idemKey = do
      renewed <- liftIO (renewAfterStep env cfg exec)
      if not renewed
        then pure (Left (WorkflowFencingLost exec.wfExecId exec.wfExecFencingToken))
        else do
          res <- liftIO (try @SomeException (runAppM env (fn payloadVal idemKey)))
          case res of
            Right () -> pure (Right ())
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> liftIO (throwIO ex)
              | attempt < maxRetries -> tryCompRetries (attempt + 1) fn payloadVal idemKey
              | otherwise ->
                  pure
                    ( Left
                        ( WorkflowCompensationExhausted
                            ( "Compensation handler failed after "
                                <> T.pack (show maxRetries)
                                <> " attempts: "
                                <> T.pack (show ex)
                            )
                        )
                    )

    parseCompReg :: Value -> Either Text (Text, Value)
    parseCompReg (Object km) =
      case (KM.lookup "handler" km, KM.lookup "payload" km) of
        (Just (String h), Just p) -> Right (h, p)
        _ -> Left "Malformed CompensationReg JSON entry in workflow_step_log."
    parseCompReg _ = Left "Malformed CompensationReg JSON entry in workflow_step_log."

evalWf ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowExecution ->
  ReplayState ->
  WorkflowM a ->
  IO (Either EngineStop (ReplayState, a))
evalWf _ _ _ st (WfPure a) = pure (Right (st, a))
evalWf env cfg exec st (WfBind ma k) = do
  eRes <- evalWf env cfg exec st ma
  case eRes of
    Left stop -> pure (Left stop)
    Right (st', a) -> evalWf env cfg exec st' (k a)
evalWf _ _ _ _ (WfFail msg) = pure (Left (StopFailed msg))
evalWf env _ exec st (WfPatched patchId)
  | Set.member patchId st.rsPatches = pure (Right (st, True))
  | st.rsStepSeq <= st.rsMaxRecordedSeq = pure (Right (st, False))
  | otherwise = do
      now <- env.clock.nowUtc
      eIns <-
        runAppM env . transaction $
          insertPatchMarkerFencedTx exec.wfExecId exec.wfExecFencingToken patchId now
      case eIns of
        Left (WorkflowFencingLost _ _) -> pure (Left StopFencingLost)
        Left err -> pure (Left (StopFailed (T.pack (show err))))
        Right () ->
          pure (Right (st {rsPatches = Set.insert patchId st.rsPatches}, True))
evalWf _ _ _ st (WfDeprecatePatch _) = pure (Right (st, ()))
evalWf env cfg exec st (WfStepTx sk ver decodeFn encodeFn txAct) =
  runDeterministicStep env cfg exec st sk ver StepKindTx decodeFn $ \seqNum -> do
    maybe (pure ()) (\hook -> hook exec.wfExecId seqNum StepKindTx) cfg.wfBeforeStepCommitHook
    now <- env.clock.nowUtc
    eRun <-
      try @SomeException . runAppM env . transaction $ do
        val <- txAct
        eIns <-
          insertStepLogFencedTx
            exec.wfExecId
            exec.wfExecFencingToken
            seqNum
            sk
            ver
            StepKindTx
            StepLogCompleted
            (encodeFn val)
            now
        case eIns of
          Left err -> pure (Left err)
          Right () -> pure (Right val)
    case eRun of
      Left ex
        | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
        | isTransientDbException ex -> throwIO ex
        | otherwise -> pure (Left (StopFailed (T.pack (show ex))))
      Right (Left (WorkflowFencingLost _ _)) -> pure (Left StopFencingLost)
      Right (Left err) -> pure (Left (StopFailed (T.pack (show err))))
      Right (Right val) -> pure (Right val)
evalWf env cfg exec st (WfActivity sk ver decodeFn encodeFn actFn) =
  runDeterministicStep env cfg exec st sk ver StepKindActivity decodeFn $ \seqNum -> do
    let idemKey = activityIdempotencyKey exec.wfExecId seqNum
    eAct <- try @SomeException (runAppM env (actFn idemKey))
    case eAct of
      Left ex
        | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
        | otherwise -> pure (Left (StopFailed (T.pack (show ex))))
      Right val -> do
        maybe (pure ()) (\hook -> hook exec.wfExecId seqNum StepKindActivity) cfg.wfBeforeStepCommitHook
        now <- env.clock.nowUtc
        eIns <-
          runAppM env . transaction $
            insertStepLogFencedTx
              exec.wfExecId
              exec.wfExecFencingToken
              seqNum
              sk
              ver
              StepKindActivity
              StepLogCompleted
              (encodeFn val)
              now
        case eIns of
          Left (WorkflowFencingLost _ _) -> pure (Left StopFencingLost)
          Left err -> pure (Left (StopFailed (T.pack (show err))))
          Right () -> pure (Right val)
evalWf env cfg exec st WfNow =
  runDeterministicStep env cfg exec st (StepKey "sys.now") 1 StepKindPrimitive decodeJsonVal $ \seqNum -> do
    now <- env.clock.nowUtc
    commitPrimitiveStep env exec seqNum (StepKey "sys.now") (toJSON now) now
evalWf env cfg exec st WfUuid =
  runDeterministicStep env cfg exec st (StepKey "sys.uuid") 1 StepKindPrimitive decodeJsonVal $ \seqNum -> do
    bytes <- getRandomBytes 16
    let uuidTxt = formatUuidV4 bytes
    commitPrimitiveStep env exec seqNum (StepKey "sys.uuid") (toJSON uuidTxt) uuidTxt
evalWf env cfg exec st WfRandom =
  runDeterministicStep env cfg exec st (StepKey "sys.random") 1 StepKindPrimitive decodeJsonVal $ \seqNum -> do
    bytes <- getRandomBytes 8
    let randWord = bytesToWord64 bytes
    commitPrimitiveStep env exec seqNum (StepKey "sys.random") (toJSON randWord) randWord
evalWf env cfg exec st (WfSleepUntil targetUtc) =
  let sk = StepKey "sys.sleep_until"
   in case Map.lookup st.rsStepSeq st.rsStepMap of
        Just existing ->
          case checkReplayEntry existing sk 1 StepKindPrimitive of
            Left msg -> pure (Left (StopDeterminism msg st.rsStepSeq))
            Right () -> pure (Right (st {rsStepSeq = st.rsStepSeq + 1}, ()))
        Nothing -> do
          overBudget <- checkPassBudget env cfg st
          if overBudget
            then pure (Left (StopYielded st.rsStepSeq))
            else do
              now <- env.clock.nowUtc
              if now < targetUtc
                then pure (Left (StopWaitingTimer targetUtc st.rsStepSeq))
                else do
                  eRes <- commitPrimitiveStep env exec st.rsStepSeq sk (toJSON targetUtc) ()
                  case eRes of
                    Left stop -> pure (Left stop)
                    Right () -> do
                      renewed <- renewAfterStep env cfg exec
                      if renewed
                        then
                          pure
                            ( Right
                                ( st
                                    { rsStepSeq = st.rsStepSeq + 1
                                    , rsNewStepsExecuted = st.rsNewStepsExecuted + 1
                                    }
                                , ()
                                )
                            )
                        else pure (Left StopFencingLost)
evalWf env cfg exec st (WfWaitForSignal sigName@(SignalName sName)) =
  let sk = StepKey ("sys.signal:" <> sName)
   in case Map.lookup st.rsStepSeq st.rsStepMap of
        Just existing ->
          case checkReplayEntry existing sk 1 StepKindPrimitive of
            Left msg -> pure (Left (StopDeterminism msg st.rsStepSeq))
            Right () -> pure (Right (st {rsStepSeq = st.rsStepSeq + 1}, existing.wslOutput))
        Nothing -> do
          overBudget <- checkPassBudget env cfg st
          if overBudget
            then pure (Left (StopYielded st.rsStepSeq))
            else do
              now <- env.clock.nowUtc
              eCons <-
                runAppM env . transaction $
                  consumeOrParkWaitingSignalFencedTx
                    exec.wfExecId
                    exec.wfExecFencingToken
                    st.rsStepSeq
                    sigName
                    now
              case eCons of
                Left (WorkflowFencingLost _ _) -> pure (Left StopFencingLost)
                Left err -> pure (Left (StopFailed (T.pack (show err))))
                Right Nothing -> pure (Left (StopWaitingSignal sigName))
                Right (Just payloadVal) -> do
                  renewed <- renewAfterStep env cfg exec
                  if renewed
                    then
                      pure
                        ( Right
                            ( st
                                { rsStepSeq = st.rsStepSeq + 1
                                , rsNewStepsExecuted = st.rsNewStepsExecuted + 1
                                }
                            , payloadVal
                            )
                        )
                    else pure (Left StopFencingLost)
evalWf env cfg exec st (WfRegisterComp compKey handlerName compPayload) =
  runDeterministicStep env cfg exec st compKey 1 StepKindCompensationReg (const (Right ())) $ \seqNum -> do
    now <- env.clock.nowUtc
    let regVal = object ["handler" .= handlerName, "payload" .= compPayload]
    eIns <-
      runAppM env . transaction $
        insertStepLogFencedTx
          exec.wfExecId
          exec.wfExecFencingToken
          seqNum
          compKey
          1
          StepKindCompensationReg
          StepLogCompleted
          regVal
          now
    case eIns of
      Left (WorkflowFencingLost _ _) -> pure (Left StopFencingLost)
      Left err -> pure (Left (StopFailed (T.pack (show err))))
      Right () -> pure (Right ())

runDeterministicStep ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowExecution ->
  ReplayState ->
  StepKey ->
  SchemaVersion ->
  StepKind ->
  (Value -> Either Text a) ->
  (Int -> IO (Either EngineStop a)) ->
  IO (Either EngineStop (ReplayState, a))
runDeterministicStep env cfg exec st sk ver kind decodeFn runFrontier =
  let seqNum = st.rsStepSeq
   in case Map.lookup seqNum st.rsStepMap of
        Just existing ->
          case checkReplayEntry existing sk ver kind of
            Left msg -> pure (Left (StopDeterminism msg seqNum))
            Right () ->
              case decodeFn existing.wslOutput of
                Left decErr ->
                  pure
                    ( Left
                        ( StopDeterminism
                            ("Step output decode mismatch at seq " <> T.pack (show seqNum) <> ": " <> decErr)
                            seqNum
                        )
                    )
                Right val ->
                  pure (Right (st {rsStepSeq = seqNum + 1}, val))
        Nothing -> do
          overBudget <- checkPassBudget env cfg st
          if overBudget
            then pure (Left (StopYielded seqNum))
            else do
              eVal <- runFrontier seqNum
              case eVal of
                Left stop -> pure (Left stop)
                Right val -> do
                  renewed <- renewAfterStep env cfg exec
                  if renewed
                    then
                      pure
                        ( Right
                            ( st
                                { rsStepSeq = seqNum + 1
                                , rsNewStepsExecuted = st.rsNewStepsExecuted + 1
                                }
                            , val
                            )
                        )
                    else pure (Left StopFencingLost)

checkReplayEntry :: WorkflowStepLogEntry -> StepKey -> SchemaVersion -> StepKind -> Either Text ()
checkReplayEntry existing expectedKey expectedVer expectedKind
  | existing.wslStepKey /= expectedKey =
      Left
        ( "Determinism mismatch: recorded StepKey "
            <> existing.wslStepKey.unStepKey
            <> " /= expected "
            <> expectedKey.unStepKey
        )
  | existing.wslSchemaVersion /= expectedVer =
      Left
        ( "Determinism mismatch: recorded schemaVersion "
            <> T.pack (show existing.wslSchemaVersion)
            <> " /= expected "
            <> T.pack (show expectedVer)
        )
  | existing.wslKind /= expectedKind =
      Left
        ( "Determinism mismatch: recorded kind "
            <> stepKindToText existing.wslKind
            <> " /= expected "
            <> stepKindToText expectedKind
        )
  | otherwise = Right ()

checkPassBudget :: AppEnv -> WorkflowEngineConfig -> ReplayState -> IO Bool
checkPassBudget env cfg st
  | st.rsNewStepsExecuted >= max 1 cfg.wfMaxStepsPerPass = pure True
  | otherwise = do
      nowNs <- env.clock.monotonicNsec
      let elapsedNs = if nowNs >= st.rsPassStartMonoNs then nowNs - st.rsPassStartMonoNs else 0
          budgetNs = fromIntegral (max 1 cfg.wfPassBudgetSeconds) * 1_000_000_000
      pure (st.rsNewStepsExecuted > 0 && elapsedNs >= budgetNs)

renewAfterStep :: AppEnv -> WorkflowEngineConfig -> WorkflowExecution -> IO Bool
renewAfterStep env cfg exec = do
  now <- env.clock.nowUtc
  runAppM env . transaction_ $
    renewWorkflowLeaseTx exec.wfExecId exec.wfExecFencingToken now cfg.wfLeaseSeconds

commitPrimitiveStep ::
  AppEnv ->
  WorkflowExecution ->
  Int ->
  StepKey ->
  Value ->
  a ->
  IO (Either EngineStop a)
commitPrimitiveStep env exec seqNum sk jsonVal retVal = do
  now <- env.clock.nowUtc
  eIns <-
    runAppM env . transaction $
      insertStepLogFencedTx
        exec.wfExecId
        exec.wfExecFencingToken
        seqNum
        sk
        1
        StepKindPrimitive
        StepLogCompleted
        jsonVal
        now
  pure $ case eIns of
    Left (WorkflowFencingLost _ _) -> Left StopFencingLost
    Left err -> Left (StopFailed (T.pack (show err)))
    Right () -> Right retVal

decodeJsonVal :: Aeson.FromJSON a => Value -> Either Text a
decodeJsonVal v =
  case fromJSON v of
    Aeson.Success a -> Right a
    Aeson.Error err -> Left (T.pack err)

formatUuidV4 :: ByteString -> Text
formatUuidV4 raw =
  let b i = if i < BS.length raw then BS.index raw i else 0 :: Word8
      hex2 w =
        let s = showHex w ""
         in T.pack (if length s == 1 then '0' : s else s)
      bytes16 =
        [ b 0
        , b 1
        , b 2
        , b 3
        , b 4
        , b 5
        , (b 6 `mod` 16) + 0x40
        , b 7
        , (b 8 `mod` 64) + 0x80
        , b 9
        , b 10
        , b 11
        , b 12
        , b 13
        , b 14
        , b 15
        ]
      seg lo hi = T.concat [hex2 (bytes16 !! i) | i <- [lo .. hi]]
   in seg 0 3 <> "-" <> seg 4 5 <> "-" <> seg 6 7 <> "-" <> seg 8 9 <> "-" <> seg 10 15

bytesToWord64 :: ByteString -> Word64
bytesToWord64 bs =
  BS.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) 0 (BS.take 8 bs)

-- | Registers the canonical @workflow.resume@ (@payloadVersion: 1@) consumer on a 'JobRegistry'.
registerWorkflowResumeJob ::
  WorkflowEngineConfig ->
  WorkflowRegistry ->
  JobRegistry ->
  Either JobError JobRegistry
registerWorkflowResumeJob cfg registry =
  registerJob
    JobDefinition
      { jobTypeName = workflowResumeJobType
      , jobPayloadVersion = 1
      , jobDefaultQueue = "workflows"
      , jobDefaultMaxAttempts = 5
      , jobDefaultTimeout = fromIntegral (max 5 cfg.wfJobTimeoutSeconds)
      , jobEncodePayload = toJSON
      , jobDecodePayload = \ver rawVal ->
          if ver /= 1
            then Left (JobInvalidOption ("Unsupported workflow.resume payloadVersion: " <> T.pack (show ver)))
            else case fromJSON @WorkflowResumeJobV1 rawVal of
              Aeson.Success p -> Right p
              Aeson.Error err -> Left (JobInvalidOption (T.pack err))
      , jobHandler = \_ctx (payload :: WorkflowResumeJobV1) -> do
          eRes <- runWorkflowPass cfg registry payload.wrjWorkflowId
          case eRes of
            Left err -> liftIO (throwIO err)
            Right WorkflowPassNotClaimed -> do
              -- Guard against slight DB-vs-worker clock skew when job_queue pops a delayed timer job
              -- marginally before env.clock.nowUtc reaches wake_at: fail transiently so job_queue retries.
              env <- ask
              now <- liftIO env.clock.nowUtc
              mExec <- transaction_ (loadWorkflowExecutionTx payload.wrjWorkflowId)
              case mExec of
                Just ex
                  | ex.wfExecStatus == WfWaitingTimer
                  , Just wakeAt <- ex.wfExecWakeAt
                  , now < wakeAt ->
                      liftIO
                        ( throwIO
                            ( JobTransientError
                                "Delayed workflow.resume popped before worker clock reached wake_at; retrying."
                            )
                        )
                  | ex.wfExecStatus `elem` [WfPending, WfWaitingTimer, WfCompensating]
                  , Nothing <- ex.wfExecLeaseExpiresAt ->
                      liftIO
                        ( throwIO
                            ( JobTransientError
                                "Workflow execution temporarily locked by concurrent update during workflow.resume; retrying."
                            )
                        )
                _ -> pure ()
            Right _ -> pure ()
      }

isTransientDbException :: SomeException -> Bool
isTransientDbException ex
  | Just (_ :: TxInfrastructureError) <- fromException ex = True
  | Just (pgErr :: PG.SqlError) <- fromException ex =
      let code = TE.decodeUtf8Lenient pgErr.sqlState
       in code == "40001"
            || code == "40P01"
            || "08" `T.isPrefixOf` code
            || "57P" `T.isPrefixOf` code
  | Just (sqErr :: Sqlite.SqliteException) <- fromException ex =
      sqErr.seError == Sqlite.ErrorBusy || sqErr.seError == Sqlite.ErrorLocked
  | otherwise = False
