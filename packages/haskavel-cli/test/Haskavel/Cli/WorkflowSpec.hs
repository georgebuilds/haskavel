module Haskavel.Cli.WorkflowSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text qualified as T
import Haskavel.Cli.Workflow (
  WorkflowCancelOptions (..),
  WorkflowCliConfig (..),
  WorkflowInspectOptions (..),
  WorkflowListOptions (..),
  WorkflowReplayOptions (..),
  WorkflowSignalOptions (..),
  parseWorkflowCancelOptions,
  parseWorkflowInspectOptions,
  parseWorkflowListOptions,
  parseWorkflowReplayOptions,
  parseWorkflowSignalOptions,
  workflowCommands,
 )
import Haskavel.Extension (CliCommand (..))
import Haskavel.Workflow (
  SignalName (..),
  WorkflowId (..),
  WorkflowStatus (..),
  defaultWorkflowEngineConfig,
  emptyWorkflowRegistry,
 )
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.Workflow (S5.4-10)" $ do
  describe "flag parsers" $ do
    it "parses workflow:list options and rejects invalid status or out-of-range limit" $ do
      parseWorkflowListOptions
        ["--status", "WaitingSignal", "--name", "order.fulfill", "--limit", "25", "--json"]
        `shouldBe` Right
          WorkflowListOptions
            { wloStatus = Just WfWaitingSignal
            , wloName = Just "order.fulfill"
            , wloLimit = 25
            , wloJson = True
            , wloHelp = False
            }
      case parseWorkflowListOptions ["--status", "Bogus"] of
        Left _ -> pure ()
        Right ok -> expectationFailure ("Expected invalid status rejection, got " <> show ok)
      case parseWorkflowListOptions ["--limit", "0"] of
        Left _ -> pure ()
        Right ok -> expectationFailure ("Expected invalid limit rejection, got " <> show ok)

    it "parses workflow:inspect, workflow:signal, and workflow:cancel options" $ do
      parseWorkflowInspectOptions ["42", "--json"]
        `shouldBe` Right WorkflowInspectOptions {wioWorkflowId = Just (WorkflowId 42), wioJson = True, wioHelp = False}

      parseWorkflowSignalOptions
        ["42", "manager.approved", "--key", "approval:42", "--payload", "{\"approvedBy\":7}", "--json"]
        `shouldBe` Right
          WorkflowSignalOptions
            { wsoWorkflowId = Just (WorkflowId 42)
            , wsoSignalName = Just (SignalName "manager.approved")
            , wsoIdempotencyKey = Just "approval:42"
            , wsoPayload = object ["approvedBy" .= (7 :: Int)]
            , wsoJson = True
            , wsoHelp = False
            }

      parseWorkflowCancelOptions ["42", "--reason", "customer stop", "--json"]
        `shouldBe` Right
          WorkflowCancelOptions
            { wcoWorkflowId = Just (WorkflowId 42)
            , wcoReason = Just "customer stop"
            , wcoJson = True
            , wcoHelp = False
            }

    it "rejects workflow:replay --from-step without --confirm and accepts it with --confirm" $ do
      parseWorkflowReplayOptions ["42", "--json"]
        `shouldBe` Right
          WorkflowReplayOptions
            { wroWorkflowId = Just (WorkflowId 42)
            , wroFromStep = Nothing
            , wroConfirm = False
            , wroJson = True
            , wroHelp = False
            }

      case parseWorkflowReplayOptions ["42", "--from-step", "3", "--json"] of
        Left err -> err `shouldSatisfy` T.isInfixOf "--confirm"
        Right ok -> expectationFailure ("Expected --confirm guard failure, got " <> show ok)

      parseWorkflowReplayOptions ["42", "--from-step", "3", "--confirm", "--json"]
        `shouldBe` Right
          WorkflowReplayOptions
            { wroWorkflowId = Just (WorkflowId 42)
            , wroFromStep = Just 3
            , wroConfirm = True
            , wroJson = True
            , wroHelp = False
            }

  describe "workflowCommands registration and exit codes" $ do
    it "registers all five workflow:* commands and exits 2 when --from-step lacks --confirm" $ do
      let cfg =
            WorkflowCliConfig
              { wccLoadAppEnv = \_ -> pure (Left "Not loaded in unit test")
              , wccWorkflowRegistry = emptyWorkflowRegistry
              , wccEngineConfig = defaultWorkflowEngineConfig
              }
          cmds = workflowCommands cfg
      map (.cmdName) cmds
        `shouldBe` [ "workflow:list"
                   , "workflow:inspect"
                   , "workflow:signal"
                   , "workflow:cancel"
                   , "workflow:replay"
                   ]
      case [c | c <- cmds, c.cmdName == "workflow:replay"] of
        [replayCmd] -> do
          rc <- replayCmd.cmdRun ["42", "--from-step", "3", "--json"]
          rc `shouldBe` ExitFailure 2
        other -> expectationFailure ("Expected single workflow:replay command, got " <> show (length other))
