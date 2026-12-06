module Haskavel.Cli.ScheduleSpec (spec) where

import Data.Text qualified as T
import Haskavel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  commandRegistryEntries,
  dispatchCli,
  emptyCommandRegistry,
  registerCommand,
  scheduleCommands,
 )
import Haskavel.Cli.Schedule (
  CachePruneOptions (..),
  ScheduleCliConfig (..),
  ScheduleListOptions (..),
  ScheduleRunOptions (..),
  ScheduleWorkOptions (..),
  parseCachePruneOptions,
  parseScheduleListOptions,
  parseScheduleRunOptions,
  parseScheduleWorkOptions,
 )
import Haskavel.Schedule (emptyScheduleRegistry)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.Schedule" $ do
  describe "flag parsers" $ do
    it "parses schedule:list, schedule:run, schedule:work, and cache:prune flags" $ do
      parseScheduleListOptions [] `shouldBe` Right (ScheduleListOptions False False)
      parseScheduleListOptions ["--json"] `shouldBe` Right (ScheduleListOptions True False)
      parseScheduleListOptions ["--bogus"] `shouldSatisfy` isLeft

      parseScheduleRunOptions [] `shouldBe` Right (ScheduleRunOptions False False False)
      parseScheduleRunOptions ["--local", "--json"] `shouldBe` Right (ScheduleRunOptions True True False)
      parseScheduleRunOptions ["--bogus"] `shouldSatisfy` isLeft

      parseScheduleWorkOptions [] `shouldBe` Right (ScheduleWorkOptions Nothing False False)
      parseScheduleWorkOptions ["--tick-seconds", "10", "--json"]
        `shouldBe` Right (ScheduleWorkOptions (Just 10) True False)
      parseScheduleWorkOptions ["--tick-seconds=5"]
        `shouldBe` Right (ScheduleWorkOptions (Just 5) False False)
      parseScheduleWorkOptions ["--tick-seconds", "0"] `shouldSatisfy` isLeft
      parseScheduleWorkOptions ["--tick-seconds", "9999"] `shouldSatisfy` isLeft
      parseScheduleWorkOptions ["--bogus"] `shouldSatisfy` isLeft

      parseCachePruneOptions [] `shouldBe` Right (CachePruneOptions False False)
      parseCachePruneOptions ["--json"] `shouldBe` Right (CachePruneOptions True False)
      parseCachePruneOptions ["--bogus"] `shouldSatisfy` isLeft

  describe "command registration and exit codes" $ do
    it
      "registers schedule:list, schedule:run, schedule:work, and cache:prune with exit 2 on invalid args"
      $ do
        let cfg =
              ScheduleCliConfig
                { sccLoadAppEnv = \_ -> pure (Left "Invalid schedule config")
                , sccRegistry = emptyScheduleRegistry
                }
            cmds = scheduleCommands cfg
        reg <-
          either
            (fail . T.unpack)
            pure
            (foldl (\acc c -> acc >>= registerCommand c) (Right emptyCommandRegistry) cmds)
        map (.entryName) (commandRegistryEntries ScopeProject reg)
          `shouldBe` ["cache:prune", "schedule:list", "schedule:run", "schedule:work"]

        dispatchCli reg ["schedule:list", "--bogus"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["schedule:run", "--bogus"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["schedule:work", "--tick-seconds", "0"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["cache:prune", "--bogus"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["schedule:run"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["cache:prune"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["schedule:list", "--help"] >>= (`shouldBe` ExitSuccess)
        dispatchCli reg ["schedule:run", "--help"] >>= (`shouldBe` ExitSuccess)
        dispatchCli reg ["schedule:work", "--help"] >>= (`shouldBe` ExitSuccess)
        dispatchCli reg ["cache:prune", "--help"] >>= (`shouldBe` ExitSuccess)
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
