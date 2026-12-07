{- |
Module      : Haskavel.Test.Workflow
Description : Deterministic test helpers for driving durable workflows without wall-clock sleeps.
License     : MIT

Provides controllable-clock workflow test drivers ('runWorkflowToIdle',
'advanceWorkflowClock', 'deliverWorkflowSignal', 'expireWorkflowLease') and
Hspec assertions over 'WorkflowStatus' and 'WorkflowStepLogEntry' records.
-}
module Haskavel.Test.Workflow (
  runWorkflowToIdle,
  advanceWorkflowClock,
  deliverWorkflowSignal,
  expireWorkflowLease,
  assertWorkflowStatus,
  assertWorkflowStepCount,
  assertWorkflowStepStatus,
) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Haskavel.Core.App (AppEnv, runAppM)
import Haskavel.Test.Fakes (FakeClock, advanceFakeClock)
import Haskavel.Workflow (
  SignalName,
  StepLogStatus,
  WorkflowEngineConfig,
  WorkflowError,
  WorkflowExecution (..),
  WorkflowId,
  WorkflowInspection (..),
  WorkflowPassOutcome (..),
  WorkflowRegistry,
  WorkflowStatus,
  WorkflowStepLogEntry (..),
  inspectWorkflow,
  reapExpiredWorkflowLeases,
  runWorkflowPass,
  signalWorkflow,
 )
import Test.Hspec (expectationFailure, shouldBe)

{- | Drives a workflow execution through bounded continuation passes until it
completes, waits on a timer/signal, fails, or hits @maxPasses@.
-}
runWorkflowToIdle ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowRegistry ->
  WorkflowId ->
  Int ->
  IO (Either WorkflowError WorkflowPassOutcome)
runWorkflowToIdle env cfg reg wfId maxPasses = go (max 1 maxPasses)
  where
    go 0 = pure (Right WorkflowPassNotClaimed)
    go remaining = do
      eOut <- runAppM env (runWorkflowPass cfg reg wfId)
      case eOut of
        Left err -> pure (Left err)
        Right (WorkflowPassYielded _) -> go (remaining - 1)
        Right terminalOrWait -> pure (Right terminalOrWait)

{- | Advances a deterministic 'FakeClock', reaps due timers/expired leases,
and drives the target workflow to idle without wall-clock sleeps.
-}
advanceWorkflowClock ::
  AppEnv ->
  FakeClock ->
  WorkflowEngineConfig ->
  WorkflowRegistry ->
  WorkflowId ->
  NominalDiffTime ->
  IO (Either WorkflowError WorkflowPassOutcome)
advanceWorkflowClock env fc cfg reg wfId delta = do
  advanceFakeClock fc delta
  eReap <- runAppM env (reapExpiredWorkflowLeases cfg)
  case eReap of
    Left err -> pure (Left err)
    Right _ -> runWorkflowToIdle env cfg reg wfId 16

{- | Delivers an idempotent external signal and immediately drives the target
workflow execution to idle.
-}
deliverWorkflowSignal ::
  AppEnv ->
  WorkflowEngineConfig ->
  WorkflowRegistry ->
  WorkflowId ->
  SignalName ->
  Text ->
  Value ->
  IO (Either WorkflowError WorkflowPassOutcome)
deliverWorkflowSignal env cfg reg wfId sigName idemKey payload = do
  eSig <- runAppM env (signalWorkflow cfg wfId sigName idemKey payload)
  case eSig of
    Left err -> pure (Left err)
    Right _ -> runWorkflowToIdle env cfg reg wfId 16

{- | Advances a deterministic 'FakeClock' past the active lease duration and
runs the global expired-lease reaper.
-}
expireWorkflowLease ::
  AppEnv ->
  FakeClock ->
  WorkflowEngineConfig ->
  NominalDiffTime ->
  IO (Either WorkflowError [WorkflowId])
expireWorkflowLease env fc cfg delta = do
  advanceFakeClock fc delta
  runAppM env (reapExpiredWorkflowLeases cfg)

assertWorkflowStatus :: AppEnv -> WorkflowId -> WorkflowStatus -> IO ()
assertWorkflowStatus env wfId expected = do
  mInsp <- runAppM env (inspectWorkflow wfId)
  case mInsp of
    Nothing -> expectationFailure ("Expected workflow " <> show wfId <> " to exist")
    Just insp -> insp.wiExecution.wfExecStatus `shouldBe` expected

assertWorkflowStepCount :: AppEnv -> WorkflowId -> Int -> IO ()
assertWorkflowStepCount env wfId expected = do
  mInsp <- runAppM env (inspectWorkflow wfId)
  case mInsp of
    Nothing -> expectationFailure ("Expected workflow " <> show wfId <> " to exist")
    Just insp -> length insp.wiSteps `shouldBe` expected

assertWorkflowStepStatus :: AppEnv -> WorkflowId -> Int -> StepLogStatus -> IO ()
assertWorkflowStepStatus env wfId stepSeq expected = do
  mInsp <- runAppM env (inspectWorkflow wfId)
  case mInsp of
    Nothing -> expectationFailure ("Expected workflow " <> show wfId <> " to exist")
    Just insp ->
      case [s | s <- insp.wiSteps, s.wslStepSeq == stepSeq] of
        [entry] -> entry.wslStatus `shouldBe` expected
        [] -> expectationFailure ("Step seq " <> show stepSeq <> " not found in workflow " <> show wfId)
        other -> expectationFailure ("Multiple entries for step seq " <> show stepSeq <> ": " <> show other)
