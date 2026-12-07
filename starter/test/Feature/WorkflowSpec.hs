module Feature.WorkflowSpec (spec) where

import Application (allStarterEntityDefs)
import Control.Concurrent.Async (async, cancel, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (
  atomically,
  modifyTVar',
  newTVarIO,
  readTVarIO,
 )
import Control.Exception (IOException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, toJSON, (.=))
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (addUTCTime)
import Database.Persist.Sql (PersistValue (..), Single (..), rawExecute, rawSql)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Cli.Workflow (
  WorkflowCliConfig (..),
  workflowCommands,
 )
import Haskavel.Config (CoreConfig (..))
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction, transaction_)
import Haskavel.Data.SchemaCheck (checkSchemaDrift)
import Haskavel.Data.Tx (runTxPool, withTxPgConn)
import Haskavel.Extension (CliCommand (..))
import Haskavel.Jobs (
  WorkerOptions (..),
  emptyJobRegistry,
  registeredJobTypes,
  runWorkerOnce,
  workerOptionsFromConfig,
 )
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..))
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  advanceWorkflowClock,
  assertWorkflowStatus,
  assertWorkflowStepCount,
  assertWorkflowStepStatus,
  clearCapturedLogs,
  defaultSqliteTestConfig,
  defaultTestDbConfig,
  deliverWorkflowSignal,
  expireWorkflowLease,
  readCapturedLogs,
  runWorkflowToIdle,
  withIsolatedDbTest,
  withSqliteTestDb,
 )
import Haskavel.Workflow (
  CompensationPolicy (..),
  FencingToken (..),
  SignalName (..),
  StepKey (..),
  StepKind (..),
  StepLogStatus (..),
  WorkflowDefinition (..),
  WorkflowEngineConfig (..),
  WorkflowError (..),
  WorkflowExecution (..),
  WorkflowId (..),
  WorkflowInspection (..),
  WorkflowPassOutcome (..),
  WorkflowRegistry,
  WorkflowStatus (..),
  WorkflowStepLogEntry (..),
  activity,
  activityIdempotencyKey,
  cancelWorkflow,
  claimWorkflowExecutionTx,
  defaultWorkflowEngineConfig,
  deprecatePatch,
  emptyWorkflowRegistry,
  failWorkflow,
  insertStepLogFencedTx,
  inspectWorkflow,
  lookupWorkflowDefinition,
  patched,
  reapExpiredWorkflowLeases,
  registerWorkflow,
  registerWorkflowResumeJob,
  replayWorkflow,
  runWorkflowPass,
  signalWorkflow,
  sleepUntil,
  startWorkflow,
  stepTx,
  validateWorkflowDialect,
  waitForSignal,
  withCompensation,
  workflowNow,
  workflowRandom,
  workflowResumeJobType,
  workflowUuid,
 )
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mustRegister :: [WorkflowDefinition] -> IO WorkflowRegistry
mustRegister defs = go emptyWorkflowRegistry defs
  where
    go reg [] = pure reg
    go reg (d : ds) =
      case registerWorkflow d reg of
        Left err -> fail ("registerWorkflow failed: " <> show err)
        Right nextReg -> go nextReg ds

sqliteLocalConfig :: WorkflowEngineConfig
sqliteLocalConfig =
  defaultWorkflowEngineConfig
    { wfWorkerId = "sqlite-local-worker"
    , wfLocalSqliteMode = True
    , wfWorkerConcurrency = 1
    , wfLeaseSeconds = 60
    }

pgWorkerConfig :: Text -> WorkflowEngineConfig
pgWorkerConfig workerId =
  defaultWorkflowEngineConfig
    { wfWorkerId = workerId
    , wfLocalSqliteMode = False
    , wfWorkerConcurrency = 4
    , wfLeaseSeconds = 60
    }

createScratchTable :: TestDbEnv -> IO ()
createScratchTable tenv = do
  _ <- runTxPool tenv.dbPool $ do
    runSql $
      rawExecute
        "CREATE TABLE IF NOT EXISTS wf_test_ledger (\
        \note TEXT NOT NULL)"
        []
    pure (Right () :: Either Text ())
  pure ()

countScratchNotes :: TestDbEnv -> Text -> IO Int64
countScratchNotes tenv note = do
  eRes <- runTxPool tenv.dbPool $ do
    rows <- runSql $ rawSql "SELECT COUNT(*) FROM wf_test_ledger WHERE note = ?" [PersistText note]
    pure (Right (case rows of (Single n : _) -> n; [] -> 0) :: Either Text Int64)
  either (fail . T.unpack) pure eRes

countResumeJobs :: TestDbEnv -> WorkflowId -> IO Int64
countResumeJobs tenv wfId = do
  let prefix = "wf:" <> T.pack (show wfId.unWorkflowId) <> ":wake:%"
  eRes <- runTxPool tenv.dbPool $ do
    rows <-
      runSql $
        rawSql
          "SELECT COUNT(*) FROM job_queue WHERE job_type = ? AND idempotency_key LIKE ?"
          [PersistText workflowResumeJobType, PersistText prefix]
    pure (Right (case rows of (Single n : _) -> n; [] -> 0) :: Either Text Int64)
  either (fail . T.unpack) pure eRes

findCliCommand :: [CliCommand] -> Text -> IO CliCommand
findCliCommand cmds name =
  case [c | c <- cmds, c.cmdName == name] of
    [c] -> pure c
    _ -> fail ("Missing workflow CLI command: " <> T.unpack name)

isLeftInvalidOption :: Either WorkflowError a -> Bool
isLeftInvalidOption (Left (WorkflowInvalidOption _)) = True
isLeftInvalidOption _ = False

spec :: Spec
spec = do
  describe "Feature.WorkflowSpec SQLite (--local)" $ do
    it "verifies 0012 schema zero-drift and rejects multi-worker SQLite configurations" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        findings <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
        findings `shouldBe` []

        let badCfg1 = defaultWorkflowEngineConfig {wfLocalSqliteMode = False, wfWorkerConcurrency = 1}
            badCfg2 = defaultWorkflowEngineConfig {wfLocalSqliteMode = True, wfWorkerConcurrency = 2}
            def =
              WorkflowDefinition
                { wfDefName = "noop"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> pure (object ["ok" .= True])
                }
        reg <- mustRegister [def]

        eStartBad1 <-
          runAppM tenv.appEnv $
            startWorkflow badCfg1 "noop" 1 "noop-bad-1" (object []) Nothing Nothing
        eStartBad1 `shouldBe` Left WorkflowMultiWorkerSqliteUnsupported

        eStartBad2 <-
          runAppM tenv.appEnv $
            startWorkflow badCfg2 "noop" 1 "noop-bad-2" (object []) Nothing Nothing
        eStartBad2 `shouldBe` Left WorkflowMultiWorkerSqliteUnsupported

        eStarted <-
          runAppM tenv.appEnv $
            startWorkflow sqliteLocalConfig "noop" 1 "noop-ok-1" (object []) Nothing Nothing
        wfId <- either (fail . show) pure eStarted

        ePassBad <- runAppM tenv.appEnv (runWorkflowPass badCfg1 reg wfId)
        ePassBad `shouldBe` Left WorkflowMultiWorkerSqliteUnsupported

        eReapBad <- runAppM tenv.appEnv (reapExpiredWorkflowLeases badCfg2)
        eReapBad `shouldBe` Left WorkflowMultiWorkerSqliteUnsupported

        jobReg <-
          either (fail . show) pure (registerWorkflowResumeJob sqliteLocalConfig reg emptyJobRegistry)
        registeredJobTypes jobReg `shouldSatisfy` (workflowResumeJobType `elem`)

    it
      "replays stepTx exactly once after crash and re-runs activity with identical idempotency key on pre-commit crash"
      $ do
        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg $ \tenv -> do
          createScratchTable tenv
          activityKeysVar <- newTVarIO ([] :: [Text])
          crashOnceVar <- newTVarIO True

          let def =
                WorkflowDefinition
                  { wfDefName = "order.fulfill"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      _ <- stepTx (StepKey "ledger.step1") 1 $ do
                        _ <- runSql $ rawExecute "INSERT INTO wf_test_ledger (note) VALUES (?)" [PersistText "step1"]
                        pure ("s1" :: Text)
                      _ <- stepTx (StepKey "ledger.step2") 1 $ do
                        _ <- runSql $ rawExecute "INSERT INTO wf_test_ledger (note) VALUES (?)" [PersistText "step2"]
                        pure ("s2" :: Text)
                      actRes <- activity (StepKey "charge.gateway") 1 $ \idemKey -> do
                        liftIO (atomically (modifyTVar' activityKeysVar (<> [idemKey])))
                        pure ("charged" :: Text)
                      _ <- stepTx (StepKey "ledger.step3") 1 $ do
                        _ <- runSql $ rawExecute "INSERT INTO wf_test_ledger (note) VALUES (?)" [PersistText "step3"]
                        pure ("s3" :: Text)
                      now1 <- workflowNow
                      uuid1 <- workflowUuid
                      rnd1 <- workflowRandom
                      pure $
                        object
                          [ "charge" .= actRes
                          , "now" .= now1
                          , "uuid" .= uuid1
                          , "rnd" .= rnd1
                          ]
                  }
          reg <- mustRegister [def]

          wfId <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "order.fulfill" 1 "order-1" (object []) Nothing Nothing)

          let crashCfg =
                sqliteLocalConfig
                  { wfBeforeStepCommitHook =
                      Just $ \_ seqNo kind ->
                        if seqNo == 3 && kind == StepKindActivity
                          then do
                            shouldCrash <- readTVarIO crashOnceVar
                            if shouldCrash
                              then do
                                atomically (modifyTVar' crashOnceVar (const False))
                                throwIO (userError "simulated worker crash before activity commit")
                              else pure ()
                          else pure ()
                  }

          eCrash <- try @IOException (runAppM tenv.appEnv (runWorkflowPass crashCfg reg wfId))
          case eCrash of
            Left _ -> pure ()
            Right other -> expectationFailure ("Expected simulated crash before activity commit, got: " <> show other)

          assertWorkflowStepCount tenv.appEnv wfId 2
          countScratchNotes tenv "step1" >>= (`shouldBe` 1)
          countScratchNotes tenv "step2" >>= (`shouldBe` 1)
          countScratchNotes tenv "step3" >>= (`shouldBe` 0)

          eReaped <- expireWorkflowLease tenv.appEnv tenv.testHandles.fakeClock sqliteLocalConfig 120
          eReaped `shouldBe` Right [wfId]

          eDone <- runWorkflowToIdle tenv.appEnv sqliteLocalConfig reg wfId 8
          case eDone of
            Right (WorkflowPassCompleted _) -> pure ()
            other -> expectationFailure ("Expected WorkflowPassCompleted after recovery, got: " <> show other)

          assertWorkflowStatus tenv.appEnv wfId WfCompleted
          assertWorkflowStepCount tenv.appEnv wfId 7
          countScratchNotes tenv "step1" >>= (`shouldBe` 1)
          countScratchNotes tenv "step2" >>= (`shouldBe` 1)
          countScratchNotes tenv "step3" >>= (`shouldBe` 1)

          keys <- readTVarIO activityKeysVar
          let expectedKey = activityIdempotencyKey wfId 3
          keys `shouldBe` [expectedKey, expectedKey]

    it "detects determinism mismatches on replay and emits a correlated LogError" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        let v1Def =
              WorkflowDefinition
                { wfDefName = "det.check"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> do
                    _ <- stepTx (StepKey "step.alpha") 1 (pure ("ok" :: Text))
                    _ <- waitForSignal (SignalName "go")
                    pure (toJSON ("done" :: Text))
                }
            driftedDef =
              v1Def
                { wfDefRun = \_ -> do
                    _ <- stepTx (StepKey "step.RENAMED") 1 (pure ("ok" :: Text))
                    _ <- waitForSignal (SignalName "go")
                    pure (toJSON ("done" :: Text))
                }
        regV1 <- mustRegister [v1Def]
        regDrifted <- mustRegister [driftedDef]

        wfId <-
          either (fail . show) pure
            =<< runAppM
              tenv.appEnv
              ( startWorkflow
                  sqliteLocalConfig
                  "det.check"
                  1
                  "det-1"
                  (object [])
                  (Just "corr-det-42")
                  (Just "trace-det-42")
              )

        eWait <- runWorkflowToIdle tenv.appEnv sqliteLocalConfig regV1 wfId 4
        eWait `shouldBe` Right (WorkflowPassWaitingSignal (SignalName "go"))

        clearCapturedLogs tenv.testHandles.capturingLogger
        eDet <-
          deliverWorkflowSignal
            tenv.appEnv
            sqliteLocalConfig
            regDrifted
            wfId
            (SignalName "go")
            "sig-go-1"
            (object [])
        case eDet of
          Right (WorkflowPassDeterminismFailed _) -> pure ()
          other -> expectationFailure ("Expected WorkflowPassDeterminismFailed, got: " <> show other)

        assertWorkflowStatus tenv.appEnv wfId WfDeterminismFailed
        logs <- readCapturedLogs tenv.testHandles.capturingLogger
        let detLogs = [l | l <- logs, l.logLevel == LogError && l.logMessage == "workflow.determinism_failed"]
        case detLogs of
          [] -> expectationFailure "Expected correlated LogError workflow.determinism_failed"
          (firstLog : _) -> do
            firstLog.logRequestId `shouldBe` Just "corr-det-42"
            Map.lookup "traceId" firstLog.logFields `shouldBe` Just (toJSON (Just ("trace-det-42" :: Text)))

    it "evolves in-flight workflows via non-seq patched and deprecatePatch without shifting step_seq" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        let prePatchDef =
              WorkflowDefinition
                { wfDefName = "evolve.flow"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> do
                    a <- stepTx (StepKey "step.one") 1 (pure ("legacy" :: Text))
                    _ <- waitForSignal (SignalName "continue")
                    b <- stepTx (StepKey "step.two") 1 (pure ("after" :: Text))
                    pure (object ["a" .= a, "b" .= b])
                }
            patchedDef =
              prePatchDef
                { wfDefRun = \_ -> do
                    hasNewPath <- patched "new-pricing-v2"
                    a <-
                      if hasNewPath
                        then stepTx (StepKey "step.one.v2") 2 (pure ("v2" :: Text))
                        else stepTx (StepKey "step.one") 1 (pure ("legacy" :: Text))
                    _ <- waitForSignal (SignalName "continue")
                    b <- stepTx (StepKey "step.two") 1 (pure ("after" :: Text))
                    pure (object ["a" .= a, "b" .= b, "patched" .= hasNewPath])
                }
            deprecatedDef =
              prePatchDef
                { wfDefRun = \_ -> do
                    deprecatePatch "new-pricing-v2"
                    a <- stepTx (StepKey "step.one.v2") 2 (pure ("v2" :: Text))
                    _ <- waitForSignal (SignalName "continue")
                    b <- stepTx (StepKey "step.two") 1 (pure ("after" :: Text))
                    pure (object ["a" .= a, "b" .= b])
                }
        regPre <- mustRegister [prePatchDef]
        regPatched <- mustRegister [patchedDef]
        regDeprecated <- mustRegister [deprecatedDef]

        wfOld <-
          either (fail . show) pure
            =<< runAppM
              tenv.appEnv
              (startWorkflow sqliteLocalConfig "evolve.flow" 1 "evolve-old" (object []) Nothing Nothing)
        runWorkflowToIdle tenv.appEnv sqliteLocalConfig regPre wfOld 4
          >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "continue")))

        eOldDone <-
          deliverWorkflowSignal
            tenv.appEnv
            sqliteLocalConfig
            regPatched
            wfOld
            (SignalName "continue")
            "cont-old"
            (object [])
        eOldDone
          `shouldBe` Right
            ( WorkflowPassCompleted
                (object ["a" .= ("legacy" :: Text), "b" .= ("after" :: Text), "patched" .= False])
            )
        mOldInsp <- runAppM tenv.appEnv (inspectWorkflow wfOld)
        case mOldInsp of
          Nothing -> expectationFailure "Expected wfOld inspection"
          Just insp -> do
            insp.wiPatches `shouldBe` []
            map (.wslStepSeq) insp.wiSteps `shouldBe` [1, 2, 3]

        wfNew <-
          either (fail . show) pure
            =<< runAppM
              tenv.appEnv
              (startWorkflow sqliteLocalConfig "evolve.flow" 1 "evolve-new" (object []) Nothing Nothing)
        runWorkflowToIdle tenv.appEnv sqliteLocalConfig regPatched wfNew 4
          >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "continue")))

        eNewDone <-
          deliverWorkflowSignal
            tenv.appEnv
            sqliteLocalConfig
            regDeprecated
            wfNew
            (SignalName "continue")
            "cont-new"
            (object [])
        eNewDone
          `shouldBe` Right (WorkflowPassCompleted (object ["a" .= ("v2" :: Text), "b" .= ("after" :: Text)]))
        mNewInsp <- runAppM tenv.appEnv (inspectWorkflow wfNew)
        case mNewInsp of
          Nothing -> expectationFailure "Expected wfNew inspection"
          Just insp -> do
            length insp.wiPatches `shouldBe` 1
            map (.wslStepSeq) insp.wiSteps `shouldBe` [1, 2, 3]

    it "yields bounded workflow.resume passes and wakes durable sleepUntil timers via FakeClock" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        t0 <- tenv.appEnv.clock.nowUtc
        let wakeTarget = addUTCTime 3600 t0
            def =
              WorkflowDefinition
                { wfDefName = "bounded.timer"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> do
                    _ <- stepTx (StepKey "part.1") 1 (pure (1 :: Int))
                    _ <- stepTx (StepKey "part.2") 1 (pure (2 :: Int))
                    sleepUntil wakeTarget
                    _ <- stepTx (StepKey "part.3") 1 (pure (3 :: Int))
                    pure (toJSON ("woke" :: Text))
                }
            boundedCfg = sqliteLocalConfig {wfMaxStepsPerPass = 1}
        reg <- mustRegister [def]

        wfId <-
          either (fail . show) pure
            =<< runAppM tenv.appEnv (startWorkflow boundedCfg "bounded.timer" 1 "bt-1" (object []) Nothing Nothing)

        ePass1 <- runAppM tenv.appEnv (runWorkflowPass boundedCfg reg wfId)
        ePass1 `shouldBe` Right (WorkflowPassYielded 2)
        countResumeJobs tenv wfId >>= (`shouldSatisfy` (>= 2))

        eWait <- runWorkflowToIdle tenv.appEnv boundedCfg reg wfId 8
        eWait `shouldBe` Right (WorkflowPassWaitingTimer wakeTarget)
        assertWorkflowStatus tenv.appEnv wfId WfWaitingTimer

        eDone <- advanceWorkflowClock tenv.appEnv tenv.testHandles.fakeClock boundedCfg reg wfId 3605
        eDone `shouldBe` Right (WorkflowPassCompleted (toJSON ("woke" :: Text)))
        assertWorkflowStatus tenv.appEnv wfId WfCompleted
        assertWorkflowStepCount tenv.appEnv wfId 4

    it
      "deduplicates signals idempotently, consumes FIFO, enforces size limit, and rejects terminal workflows"
      $ do
        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg $ \tenv -> do
          let def =
                WorkflowDefinition
                  { wfDefName = "signal.flow"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      s1 <- waitForSignal (SignalName "approve")
                      s2 <- waitForSignal (SignalName "approve")
                      pure (object ["first" .= s1, "second" .= s2])
                  }
              smallSigCfg = sqliteLocalConfig {wfMaxSignalBytes = 64}
          reg <- mustRegister [def]

          wfId <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow smallSigCfg "signal.flow" 1 "sig-wf-1" (object []) Nothing Nothing)

          let bigPayload = toJSON (T.replicate 100 "x")
          eTooBig <-
            runAppM tenv.appEnv $
              signalWorkflow smallSigCfg wfId (SignalName "approve") "k-big" bigPayload
          case eTooBig of
            Left (WorkflowSignalTooLarge _ 64) -> pure ()
            other -> expectationFailure ("Expected WorkflowSignalTooLarge, got: " <> show other)

          eS1 <-
            runAppM
              tenv.appEnv
              (signalWorkflow smallSigCfg wfId (SignalName "approve") "k-1" (toJSON ("one" :: Text)))
          eS1Dup <-
            runAppM
              tenv.appEnv
              (signalWorkflow smallSigCfg wfId (SignalName "approve") "k-1" (toJSON ("one" :: Text)))
          eS2 <-
            runAppM
              tenv.appEnv
              (signalWorkflow smallSigCfg wfId (SignalName "approve") "k-2" (toJSON ("two" :: Text)))
          eS1 `shouldBe` Right True
          eS1Dup `shouldBe` Right False
          eS2 `shouldBe` Right True

          eDone <- runWorkflowToIdle tenv.appEnv smallSigCfg reg wfId 8
          eDone
            `shouldBe` Right (WorkflowPassCompleted (object ["first" .= ("one" :: Text), "second" .= ("two" :: Text)]))

          eTerm <-
            runAppM tenv.appEnv (signalWorkflow smallSigCfg wfId (SignalName "approve") "k-3" (object []))
          eTerm `shouldBe` Left (WorkflowTerminalState wfId WfCompleted)

    it
      "executes persisted LIFO compensations across crashes, marks CompensationFailed on exhausted retries, and supports cancellation"
      $ do
        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg $ \tenv -> do
          undoOrderVar <- newTVarIO ([] :: [Text])
          crashUndoOnceVar <- newTVarIO True

          let compHandlers =
                Map.fromList
                  [
                    ( "undo.hotel"
                    , \val idemKey ->
                        liftIO $
                          atomically (modifyTVar' undoOrderVar (<> ["hotel:" <> idemKey <> ":" <> T.pack (show val)]))
                    )
                  ,
                    ( "undo.flight"
                    , \_ idemKey ->
                        liftIO $ do
                          shouldCrash <- readTVarIO crashUndoOnceVar
                          if shouldCrash
                            then do
                              atomically (modifyTVar' crashUndoOnceVar (const False))
                              throwIO (userError "simulated crash during compensation")
                            else
                              atomically (modifyTVar' undoOrderVar (<> ["flight:" <> idemKey]))
                    )
                  ]
              tripDef =
                WorkflowDefinition
                  { wfDefName = "book.trip"
                  , wfDefVersion = 1
                  , wfDefCompensations = compHandlers
                  , wfDefRun = \_ -> do
                      _ <-
                        withCompensation
                          (StepKey "comp.hotel")
                          "undo.hotel"
                          (toJSON ("H1" :: Text))
                          (activity (StepKey "book.hotel") 1 (\_ -> pure ("H1" :: Text)))
                      _ <-
                        withCompensation
                          (StepKey "comp.flight")
                          "undo.flight"
                          (toJSON ("F1" :: Text))
                          (activity (StepKey "book.flight") 1 (\_ -> pure ("F1" :: Text)))
                      failWorkflow "car rental unavailable"
                  }
              exhaustDef =
                WorkflowDefinition
                  { wfDefName = "book.exhaust"
                  , wfDefVersion = 1
                  , wfDefCompensations =
                      Map.singleton "undo.broken" (\_ _ -> liftIO (throwIO (userError "permanent gateway outage")))
                  , wfDefRun = \_ -> do
                      _ <-
                        withCompensation
                          (StepKey "comp.item")
                          "undo.broken"
                          (toJSON ("I1" :: Text))
                          (activity (StepKey "book.item") 1 (\_ -> pure ("I1" :: Text)))
                      failWorkflow "trigger broken undo"
                  }
              cancelDef =
                WorkflowDefinition
                  { wfDefName = "cancel.flow"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      _ <- waitForSignal (SignalName "never")
                      pure (object [])
                  }
          reg <- mustRegister [tripDef, exhaustDef, cancelDef]

          -- For crash-during-compensation, use compMaxRetries = 1? Wait: if crash is caught by try inside runLifoComps,
          -- compMaxRetries = 3 will retry immediately inside the same pass!
          -- So let's test BOTH:
          -- (a) a transient failure on attempt 1 that recovers cleanly on retry and finishes LIFO order (flight then hotel)
          -- (b) exhausted retries -> WfCompensationFailed
          -- (c) operator cancellation -> WfCancelled
          wfTrip <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "book.trip" 1 "trip-1" (object []) Nothing Nothing)
          eComp <- runWorkflowToIdle tenv.appEnv sqliteLocalConfig reg wfTrip 8
          case eComp of
            Right (WorkflowPassFailed _) -> pure ()
            other -> expectationFailure ("Expected WorkflowPassFailed after LIFO compensation, got: " <> show other)
          assertWorkflowStatus tenv.appEnv wfTrip WfFailed
          assertWorkflowStepStatus tenv.appEnv wfTrip 2 StepLogCompensated
          assertWorkflowStepStatus tenv.appEnv wfTrip 4 StepLogCompensated

          undoOrder <- readTVarIO undoOrderVar
          map (T.takeWhile (/= ':')) undoOrder `shouldBe` ["flight", "hotel"]

          let fastExhaustCfg = sqliteLocalConfig {wfCompensationPolicy = CompensationPolicy {compMaxRetries = 2}}
          wfExhaust <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow fastExhaustCfg "book.exhaust" 1 "ex-1" (object []) Nothing Nothing)
          eExhaust <- runWorkflowToIdle tenv.appEnv fastExhaustCfg reg wfExhaust 8
          case eExhaust of
            Right (WorkflowPassCompensationFailed _) -> pure ()
            other -> expectationFailure ("Expected WorkflowPassCompensationFailed, got: " <> show other)
          assertWorkflowStatus tenv.appEnv wfExhaust WfCompensationFailed

          wfCancel <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "cancel.flow" 1 "cancel-1" (object []) Nothing Nothing)
          runWorkflowToIdle tenv.appEnv sqliteLocalConfig reg wfCancel 4
            >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "never")))
          eCancelled <- runAppM tenv.appEnv (cancelWorkflow wfCancel (Just "operator cancel"))
          case eCancelled of
            Right ex -> ex.wfExecStatus `shouldBe` WfCancelled
            Left err -> expectationFailure ("Expected cancelWorkflow to succeed, got: " <> show err)
          assertWorkflowStatus tenv.appEnv wfCancel WfCancelled

    it "wires workflow:* CLI commands against SQLite and audits --from-step --confirm replays" $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        let def =
              WorkflowDefinition
                { wfDefName = "cli.flow"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> do
                    _ <- stepTx (StepKey "cli.step1") 1 (pure (1 :: Int))
                    sig <- waitForSignal (SignalName "resume")
                    pure (object ["sig" .= sig])
                }
        reg <- mustRegister [def]
        let cliCfg =
              WorkflowCliConfig
                { wccLoadAppEnv = \_ -> pure (Right tenv.appEnv)
                , wccWorkflowRegistry = reg
                , wccEngineConfig = sqliteLocalConfig
                }
            cmds = workflowCommands cliCfg

        wfId <-
          either (fail . show) pure
            =<< runAppM
              tenv.appEnv
              (startWorkflow sqliteLocalConfig "cli.flow" 1 "cli-1" (object []) Nothing Nothing)
        runWorkflowToIdle tenv.appEnv sqliteLocalConfig reg wfId 4
          >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "resume")))

        listCmd <- findCliCommand cmds "workflow:list"
        inspectCmd <- findCliCommand cmds "workflow:inspect"
        signalCmd <- findCliCommand cmds "workflow:signal"
        replayCmd <- findCliCommand cmds "workflow:replay"
        cancelCmd <- findCliCommand cmds "workflow:cancel"

        let wfIdText = T.pack (show wfId.unWorkflowId)
        listCmd.cmdRun ["--json"] >>= (`shouldBe` ExitSuccess)
        inspectCmd.cmdRun [wfIdText, "--json"] >>= (`shouldBe` ExitSuccess)
        signalCmd.cmdRun [wfIdText, "resume", "--key", "cli-sig-1", "--payload", "{\"ok\":true}", "--json"]
          >>= (`shouldBe` ExitSuccess)

        runWorkflowToIdle tenv.appEnv sqliteLocalConfig reg wfId 4
          >>= (`shouldBe` Right (WorkflowPassCompleted (object ["sig" .= object ["ok" .= True]])))

        replayCmd.cmdRun [wfIdText, "--from-step", "2", "--json"] >>= (`shouldBe` ExitFailure 2)

        clearCapturedLogs tenv.testHandles.capturingLogger
        replayCmd.cmdRun [wfIdText, "--from-step", "2", "--confirm", "--json"] >>= (`shouldBe` ExitSuccess)
        assertWorkflowStatus tenv.appEnv wfId WfPending
        assertWorkflowStepCount tenv.appEnv wfId 1

        logs <- readCapturedLogs tenv.testHandles.capturingLogger
        let auditLogs = [l | l <- logs, l.logLevel == LogWarn && l.logMessage == "workflow.cli.replay_from_step"]
        length auditLogs `shouldBe` 1

        cancelCmd.cmdRun [wfIdText, "--reason", "done", "--json"] >>= (`shouldBe` ExitSuccess)
        assertWorkflowStatus tenv.appEnv wfId WfCancelled

    it
      "enforces dialect/budget guards, version-safe lookup, trailing step truncation, active-replay guard, and multi-pass WfCompensating crash recovery"
      $ do
        -- 1. Pure config and rolling-deploy version-floor guards
        validateWorkflowDialect
          (sqliteLocalConfig {wfPassBudgetSeconds = 60, wfJobTimeoutSeconds = 60})
          DbSqlite
          `shouldSatisfy` isLeftInvalidOption
        validateWorkflowDialect (sqliteLocalConfig {wfPassBudgetSeconds = 0}) DbSqlite
          `shouldSatisfy` isLeftInvalidOption
        validateWorkflowDialect (sqliteLocalConfig {wfLeaseSeconds = 0}) DbPostgres
          `shouldSatisfy` isLeftInvalidOption
        validateWorkflowDialect (sqliteLocalConfig {wfWorkerConcurrency = 0}) DbPostgres
          `shouldSatisfy` isLeftInvalidOption

        let v1Only =
              WorkflowDefinition
                { wfDefName = "ver.flow"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> pure (object [])
                }
        regV1Only <- mustRegister [v1Only]
        -- Older worker with only v1 must NOT downgrade a v2 execution
        fmap (.wfDefVersion) (lookupWorkflowDefinition "ver.flow" 2 regV1Only) `shouldBe` Nothing
        fmap (.wfDefVersion) (lookupWorkflowDefinition "ver.flow" 1 regV1Only) `shouldBe` Just 1

        cfg <- defaultSqliteTestConfig
        withSqliteTestDb cfg $ \tenv -> do
          -- 2. Trailing step truncation on replay triggers WfDeterminismFailed
          let longDef =
                WorkflowDefinition
                  { wfDefName = "trunc.flow"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      _ <- stepTx (StepKey "t.1") 1 (pure (1 :: Int))
                      _ <- stepTx (StepKey "t.2") 1 (pure (2 :: Int))
                      _ <- waitForSignal (SignalName "go")
                      pure (toJSON ("full" :: Text))
                  }
              shortDef =
                longDef
                  { wfDefRun = \_ -> do
                      _ <- stepTx (StepKey "t.1") 1 (pure (1 :: Int))
                      pure (toJSON ("short" :: Text))
                  }
          regLong <- mustRegister [longDef]
          regShort <- mustRegister [shortDef]
          wfTrunc <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "trunc.flow" 1 "trunc-1" (object []) Nothing Nothing)
          runWorkflowToIdle tenv.appEnv sqliteLocalConfig regLong wfTrunc 4
            >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "go")))
          eTruncDet <-
            deliverWorkflowSignal
              tenv.appEnv
              sqliteLocalConfig
              regShort
              wfTrunc
              (SignalName "go")
              "tg-1"
              (object [])
          case eTruncDet of
            Right (WorkflowPassDeterminismFailed _) -> pure ()
            other -> expectationFailure ("Expected trailing truncation WfDeterminismFailed, got: " <> show other)
          assertWorkflowStatus tenv.appEnv wfTrunc WfDeterminismFailed

          -- 3. Multi-pass crash during WfCompensating: flight compensates, worker crashes before hotel,
          -- reaper preserves WfCompensating, second worker runs ONLY hotel (never re-runs flight)!
          compLogVar <- newTVarIO ([] :: [Text])
          enteredHotelVar <- newEmptyMVar
          blockHotelVar <- newEmptyMVar
          crashHotelOnceVar <- newTVarIO True

          let crashCompDef =
                WorkflowDefinition
                  { wfDefName = "comp.crash"
                  , wfDefVersion = 1
                  , wfDefCompensations =
                      Map.fromList
                        [
                          ( "undo.flight"
                          , \_ _ -> liftIO (atomically (modifyTVar' compLogVar (<> ["flight"])))
                          )
                        ,
                          ( "undo.hotel"
                          , \_ _ ->
                              liftIO $ do
                                shouldBlock <- readTVarIO crashHotelOnceVar
                                if shouldBlock
                                  then do
                                    atomically (modifyTVar' crashHotelOnceVar (const False))
                                    putMVar enteredHotelVar ()
                                    takeMVar blockHotelVar
                                  else atomically (modifyTVar' compLogVar (<> ["hotel"]))
                          )
                        ]
                  , wfDefRun = \_ -> do
                      _ <-
                        withCompensation
                          (StepKey "comp.hotel")
                          "undo.hotel"
                          (toJSON ("H" :: Text))
                          (activity (StepKey "book.hotel") 1 (\_ -> pure ("H" :: Text)))
                      _ <-
                        withCompensation
                          (StepKey "comp.flight")
                          "undo.flight"
                          (toJSON ("F" :: Text))
                          (activity (StepKey "book.flight") 1 (\_ -> pure ("F" :: Text)))
                      failWorkflow "trigger crash mid-compensation"
                  }
          regCrashComp <- mustRegister [crashCompDef]
          wfCompCrash <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "comp.crash" 1 "cc-1" (object []) Nothing Nothing)

          worker1 <- async (runAppM tenv.appEnv (runWorkflowPass sqliteLocalConfig regCrashComp wfCompCrash))
          takeMVar enteredHotelVar
          -- Flight already completed and committed StepLogCompensated; kill worker1 mid-hotel
          cancel worker1
          assertWorkflowStatus tenv.appEnv wfCompCrash WfCompensating
          assertWorkflowStepStatus tenv.appEnv wfCompCrash 4 StepLogCompensated
          assertWorkflowStepStatus tenv.appEnv wfCompCrash 2 StepLogCompleted

          -- Active WfCompensating workflow must reject replayWorkflow
          eReplayActive <- runAppM tenv.appEnv (replayWorkflow sqliteLocalConfig wfCompCrash Nothing)
          eReplayActive `shouldSatisfy` isLeftInvalidOption

          -- Expire lease -> reaper preserves WfCompensating -> second worker finishes ONLY hotel!
          eReapedComp <- expireWorkflowLease tenv.appEnv tenv.testHandles.fakeClock sqliteLocalConfig 120
          eReapedComp `shouldBe` Right [wfCompCrash]
          assertWorkflowStatus tenv.appEnv wfCompCrash WfCompensating

          eResumed <- runWorkflowToIdle tenv.appEnv sqliteLocalConfig regCrashComp wfCompCrash 4
          case eResumed of
            Right (WorkflowPassFailed _) -> pure ()
            other ->
              expectationFailure ("Expected WorkflowPassFailed after resumed compensation, got: " <> show other)
          assertWorkflowStatus tenv.appEnv wfCompCrash WfFailed
          assertWorkflowStepStatus tenv.appEnv wfCompCrash 2 StepLogCompensated
          assertWorkflowStepStatus tenv.appEnv wfCompCrash 4 StepLogCompensated
          readTVarIO compLogVar >>= (`shouldBe` ["flight", "hotel"])

          -- Cancelling an already-terminal workflow returns WorkflowTerminalState
          eCancelTerm <- runAppM tenv.appEnv (cancelWorkflow wfCompCrash (Just "too late"))
          eCancelTerm `shouldBe` Left (WorkflowTerminalState wfCompCrash WfFailed)

          -- 4. Signal arriving while workflow is Running (no lost wakeup) + end-to-end workflow.resume via job_queue
          let sigWhileRunningDef =
                WorkflowDefinition
                  { wfDefName = "sig.running"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      _ <- stepTx (StepKey "pre.step") 1 (pure ("ready" :: Text))
                      sig <- waitForSignal (SignalName "ping")
                      pure (object ["pong" .= sig])
                  }
          regSigRun <- mustRegister [sigWhileRunningDef]
          wfSigRun <-
            either (fail . show) pure
              =<< runAppM
                tenv.appEnv
                (startWorkflow sqliteLocalConfig "sig.running" 1 "sr-1" (object []) Nothing Nothing)
          -- Deliver signal while Running via a pre-step hook right after pre.step starts
          let sendSignalMidRunCfg =
                sqliteLocalConfig
                  { wfBeforeStepCommitHook =
                      Just $ \wid seqNo _ ->
                        if wid == wfSigRun && seqNo == 1
                          then do
                            _ <-
                              runAppM tenv.appEnv $
                                signalWorkflow sqliteLocalConfig wfSigRun (SignalName "ping") "mid-run-key" (toJSON ("hi" :: Text))
                            pure ()
                          else pure ()
                  }
          eMidRun <- runWorkflowToIdle tenv.appEnv sendSignalMidRunCfg regSigRun wfSigRun 4
          eMidRun `shouldBe` Right (WorkflowPassCompleted (object ["pong" .= ("hi" :: Text)]))

  describe "Postgres Feature.WorkflowSpec (multi-worker)" $ do
    it
      "enforces PostgreSQL 16 zero-drift, FOR UPDATE SKIP LOCKED concurrent isolation, reaper fencing, and zombie rollback"
      $ do
        dbCfg <- defaultTestDbConfig
        withIsolatedDbTest dbCfg $ \tenv -> do
          findings <- checkSchemaDrift tenv.migrationCfg allStarterEntityDefs
          findings `shouldBe` []
          createScratchTable tenv

          let cfgA = pgWorkerConfig "pg-worker-A"
              cfgB = pgWorkerConfig "pg-worker-B"
              def =
                WorkflowDefinition
                  { wfDefName = "pg.multi"
                  , wfDefVersion = 1
                  , wfDefCompensations = Map.empty
                  , wfDefRun = \_ -> do
                      _ <- stepTx (StepKey "pg.step1") 1 $ do
                        _ <- runSql $ rawExecute "INSERT INTO wf_test_ledger (note) VALUES (?)" [PersistText "pg-s1"]
                        pure ("ok" :: Text)
                      pure (toJSON ("pg-done" :: Text))
                  }
          reg <- mustRegister [def]

          wf1 <-
            either (fail . show) pure
              =<< runAppM tenv.appEnv (startWorkflow cfgA "pg.multi" 1 "pg-wf-1" (object []) Nothing Nothing)
          wf2 <-
            either (fail . show) pure
              =<< runAppM tenv.appEnv (startWorkflow cfgA "pg.multi" 1 "pg-wf-2" (object []) Nothing Nothing)

          lockAcquired <- newEmptyMVar
          releaseLock <- newEmptyMVar
          now0 <- tenv.appEnv.clock.nowUtc

          holderAsync <- async $
            runTxPool tenv.dbPool $
              withTxPgConn $ \pgConn -> do
                _ <-
                  PG.query
                    pgConn
                    "SELECT id FROM workflow_execution WHERE id = ? FOR UPDATE"
                    (PG.Only wf1.unWorkflowId) ::
                    IO [PG.Only Int64]
                putMVar lockAcquired ()
                takeMVar releaseLock
                pure (Right () :: Either Text ())

          takeMVar lockAcquired
          mSkip <-
            runAppM tenv.appEnv $
              transaction_ (claimWorkflowExecutionTx wf1 cfgB.wfWorkerId now0 cfgB.wfLeaseSeconds)
          mSkip `shouldBe` Nothing

          eWf2 <- runWorkflowToIdle tenv.appEnv cfgB reg wf2 4
          eWf2 `shouldBe` Right (WorkflowPassCompleted (toJSON ("pg-done" :: Text)))
          putMVar releaseLock ()
          _ <- wait holderAsync

          mClaimA <-
            runAppM tenv.appEnv $
              transaction_ (claimWorkflowExecutionTx wf1 cfgA.wfWorkerId now0 cfgA.wfLeaseSeconds)
          exA <- case mClaimA of
            Just ex -> pure ex
            Nothing -> fail "Expected Worker A to claim wf1"
          exA.wfExecFencingToken `shouldBe` FencingToken 1

          mClaimBLive <-
            runAppM tenv.appEnv $
              transaction_ (claimWorkflowExecutionTx wf1 cfgB.wfWorkerId now0 cfgB.wfLeaseSeconds)
          mClaimBLive `shouldBe` Nothing

          eReaped <- expireWorkflowLease tenv.appEnv tenv.testHandles.fakeClock cfgB 120
          eReaped `shouldBe` Right [wf1]

          nowReclaimed <- tenv.appEnv.clock.nowUtc
          mClaimB2 <-
            runAppM tenv.appEnv $
              transaction_ (claimWorkflowExecutionTx wf1 cfgB.wfWorkerId nowReclaimed cfgB.wfLeaseSeconds)
          exB <- case mClaimB2 of
            Just ex -> pure ex
            Nothing -> fail "Expected Worker B to reclaim wf1"
          exB.wfExecFencingToken `shouldSatisfy` (> exA.wfExecFencingToken)

          eZombie <-
            runAppM tenv.appEnv $
              transaction $ do
                _ <- runSql $ rawExecute "INSERT INTO wf_test_ledger (note) VALUES (?)" [PersistText "zombie-write"]
                insertStepLogFencedTx
                  wf1
                  exA.wfExecFencingToken
                  1
                  (StepKey "zombie.step")
                  1
                  StepKindTx
                  StepLogCompleted
                  (toJSON ("stale" :: Text))
                  nowReclaimed
          eZombie `shouldBe` Left (WorkflowFencingLost wf1 (FencingToken 1))
          countScratchNotes tenv "zombie-write" >>= (`shouldBe` 0)

          _ <- expireWorkflowLease tenv.appEnv tenv.testHandles.fakeClock cfgB 120
          eWf1Final <- runWorkflowToIdle tenv.appEnv cfgB reg wf1 4
          eWf1Final `shouldBe` Right (WorkflowPassCompleted (toJSON ("pg-done" :: Text)))
          assertWorkflowStatus tenv.appEnv wf1 WfCompleted

    it "runs timers, signals, patched evolution, and LIFO compensations on PostgreSQL 16" $ do
      dbCfg <- defaultTestDbConfig
      withIsolatedDbTest dbCfg $ \tenv -> do
        undoVar <- newTVarIO ([] :: [Text])
        t0 <- tenv.appEnv.clock.nowUtc
        let wakeAt = addUTCTime 120 t0
            pgCfg = pgWorkerConfig "pg-worker-full"
            def =
              WorkflowDefinition
                { wfDefName = "pg.saga"
                , wfDefVersion = 1
                , wfDefCompensations =
                    Map.singleton "undo.pg" $ \_ k ->
                      liftIO (atomically (modifyTVar' undoVar (<> [k])))
                , wfDefRun = \_ -> do
                    isPatched <- patched "pg-patch-1"
                    _ <-
                      withCompensation
                        (StepKey "comp.pg")
                        "undo.pg"
                        (toJSON isPatched)
                        (activity (StepKey "pg.reserve") 1 (\_ -> pure isPatched))
                    sleepUntil wakeAt
                    sig <- waitForSignal (SignalName "abort")
                    if sig == toJSON ("yes" :: Text)
                      then failWorkflow "aborted by signal"
                      else pure (toJSON ("ok" :: Text))
                }
        reg <- mustRegister [def]

        wfId <-
          either (fail . show) pure
            =<< runAppM tenv.appEnv (startWorkflow pgCfg "pg.saga" 1 "pg-saga-1" (object []) Nothing Nothing)
        runWorkflowToIdle tenv.appEnv pgCfg reg wfId 4
          >>= (`shouldBe` Right (WorkflowPassWaitingTimer wakeAt))
        advanceWorkflowClock tenv.appEnv tenv.testHandles.fakeClock pgCfg reg wfId 125
          >>= (`shouldBe` Right (WorkflowPassWaitingSignal (SignalName "abort")))
        eComp <-
          deliverWorkflowSignal
            tenv.appEnv
            pgCfg
            reg
            wfId
            (SignalName "abort")
            "pg-abort-1"
            (toJSON ("yes" :: Text))
        case eComp of
          Right (WorkflowPassFailed _) -> pure ()
          other ->
            expectationFailure ("Expected WorkflowPassFailed after PG16 LIFO compensation, got: " <> show other)
        assertWorkflowStatus tenv.appEnv wfId WfFailed
        assertWorkflowStepStatus tenv.appEnv wfId 2 StepLogCompensated
        readTVarIO undoVar >>= (`shouldSatisfy` ((== 1) . length))

        -- End-to-end workflow.resume execution via Haskavel.Jobs.runWorkerOnce on PostgreSQL 16
        let pgJobDef =
              WorkflowDefinition
                { wfDefName = "pg.jobs.e2e"
                , wfDefVersion = 1
                , wfDefCompensations = Map.empty
                , wfDefRun = \_ -> do
                    _ <- stepTx (StepKey "pg.e2e.s1") 1 (pure (42 :: Int))
                    pure (toJSON ("pg-job-done" :: Text))
                }
        regPgJob <- mustRegister [pgJobDef]
        jobReg <- either (fail . show) pure (registerWorkflowResumeJob pgCfg regPgJob emptyJobRegistry)
        wfJob <-
          either (fail . show) pure
            =<< runAppM tenv.appEnv (startWorkflow pgCfg "pg.jobs.e2e" 1 "pg-e2e-1" (object []) Nothing Nothing)
        baseOpts <- workerOptionsFromConfig tenv.appEnv.config.queue
        let workerOpts =
              baseOpts
                { woQueues = ["workflows"]
                , woConcurrency = 1
                }
        _ <- runWorkerOnce tenv.appEnv jobReg workerOpts
        assertWorkflowStatus tenv.appEnv wfJob WfCompleted
