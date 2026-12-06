module Haskavel.Cli.QueueSpec (spec) where

import Data.Text qualified as T
import Haskavel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  commandRegistryEntries,
  dispatchCli,
  emptyCommandRegistry,
  queueCommands,
  registerCommand,
 )
import Haskavel.Cli.Queue (
  FailedCliOptions (..),
  QueueCliConfig (..),
  RetryCliOptions (..),
  RetryTarget (..),
  WorkCliOptions (..),
  parseFailedCliOptions,
  parseRetryCliOptions,
  parseWorkCliOptions,
 )
import Haskavel.Jobs (JobId (..), emptyJobRegistry)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.Queue" $ do
  describe "queue:work flag parsing" $ do
    it "parses defaults and all supported overrides" $ do
      parseWorkCliOptions []
        `shouldBe` Right (WorkCliOptions Nothing Nothing False Nothing Nothing Nothing False False)
      parseWorkCliOptions
        [ "--queue"
        , "default,mail"
        , "--concurrency"
        , "8"
        , "--once"
        , "--poll-ms=250"
        , "--lease-seconds"
        , "15"
        , "--drain-seconds=10"
        , "--json"
        ]
        `shouldBe` Right
          ( WorkCliOptions
              { wcoQueues = Just ["default", "mail"]
              , wcoConcurrency = Just 8
              , wcoOnce = True
              , wcoPollMs = Just 250
              , wcoLeaseSeconds = Just 15
              , wcoDrainSeconds = Just 10
              , wcoJson = True
              , wcoHelp = False
              }
          )

    it "rejects invalid queue names, out-of-range concurrency, and unknown flags" $ do
      parseWorkCliOptions ["--queue", "BAD NAME"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--concurrency", "0"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--concurrency", "99"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--poll-ms", "10"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--lease-seconds", "0"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--drain-seconds", "-5"] `shouldSatisfy` isLeft
      parseWorkCliOptions ["--bogus"] `shouldSatisfy` isLeft

  describe "queue:failed flag parsing" $ do
    it "parses defaults, --queue, --limit, and --json" $ do
      parseFailedCliOptions [] `shouldBe` Right (FailedCliOptions Nothing 50 False False)
      parseFailedCliOptions ["--queue", "mail", "--limit=25", "--json"]
        `shouldBe` Right (FailedCliOptions (Just "mail") 25 True False)

    it "rejects invalid limit or queue" $ do
      parseFailedCliOptions ["--limit", "0"] `shouldSatisfy` isLeft
      parseFailedCliOptions ["--limit", "501"] `shouldSatisfy` isLeft
      parseFailedCliOptions ["--queue", "BAD!"] `shouldSatisfy` isLeft

  describe "queue:retry argument parsing" $ do
    it "accepts either a numeric job ID or --all, and rejects both or neither" $ do
      parseRetryCliOptions ["42", "--json"]
        `shouldBe` Right (RetryCliOptions (Just (RetrySingle (JobId "42"))) True False)
      parseRetryCliOptions ["--all"]
        `shouldBe` Right (RetryCliOptions (Just RetryAll) False False)
      parseRetryCliOptions [] `shouldSatisfy` isLeft
      parseRetryCliOptions ["42", "--all"] `shouldSatisfy` isLeft
      parseRetryCliOptions ["abc"] `shouldSatisfy` isLeft
      parseRetryCliOptions ["0"] `shouldSatisfy` isLeft

  describe "command registration and exit codes" $ do
    it
      "registers queue:work, queue:failed, and queue:retry and exits 2 on invalid args or config errors"
      $ do
        let cfg =
              QueueCliConfig
                { qccLoadAppEnv = \_ -> pure (Left "Invalid queue config")
                , qccJobRegistry = emptyJobRegistry
                }
            cmds = queueCommands cfg
        reg <-
          either
            (fail . T.unpack)
            pure
            (foldl (\acc c -> acc >>= registerCommand c) (Right emptyCommandRegistry) cmds)
        map (.entryName) (commandRegistryEntries ScopeProject reg)
          `shouldBe` ["queue:failed", "queue:retry", "queue:work"]

        dispatchCli reg ["queue:work", "--bogus"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["queue:failed", "--limit", "0"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["queue:retry"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["queue:work", "--once"] >>= (`shouldBe` ExitFailure 2)
        dispatchCli reg ["queue:work", "--help"] >>= (`shouldBe` ExitSuccess)
        dispatchCli reg ["queue:failed", "--help"] >>= (`shouldBe` ExitSuccess)
        dispatchCli reg ["queue:retry", "--help"] >>= (`shouldBe` ExitSuccess)
  where
    isLeft (Left _) = True
    isLeft (Right _) = False
