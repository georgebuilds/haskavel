module Laravel.Cli.CommandSpec (spec) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Laravel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  commandRegistryEntries,
  dispatchCli,
  emptyCommandRegistry,
  registerCommand,
  registerExtensionCommands,
 )
import Laravel.Extension (CliCommand (..), Extension (..), emptyExtension)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "Laravel.Cli.Command" $ do
  it "rejects empty and duplicate command names" $ do
    let blankCmd = CliCommand {cmdName = "  ", cmdSummary = "blank", cmdRun = \_ -> pure ExitSuccess}
        pingCmd = CliCommand {cmdName = "app:ping", cmdSummary = "Ping", cmdRun = \_ -> pure ExitSuccess}
    case registerCommand blankCmd emptyCommandRegistry of
      Left msg -> msg `shouldBe` "CLI command name must not be empty"
      Right _ -> expectationFailure "Expected blank command rejection"
    case registerCommand pingCmd emptyCommandRegistry >>= registerCommand pingCmd of
      Left msg -> msg `shouldBe` "Duplicate CLI command registered: app:ping"
      Right _ -> expectationFailure "Expected duplicate command rejection"

  it "registers extension commands and dispatches arguments" $ do
    captured <- newIORef ([] :: [Text])
    let ext =
          (emptyExtension "sample")
            { extCommands =
                [ CliCommand
                    { cmdName = "sample:echo"
                    , cmdSummary = "Record CLI args"
                    , cmdRun = \args -> do
                        writeIORef captured args
                        pure ExitSuccess
                    }
                ]
            }
    case registerExtensionCommands [ext] emptyCommandRegistry of
      Left err -> expectationFailure ("Unexpected registration failure: " <> show err)
      Right reg -> do
        let entries = commandRegistryEntries ScopeExtension reg
        map (.entryName) entries `shouldBe` ["sample:echo"]
        rc <- dispatchCli reg ["sample:echo", "--flag", "value"]
        rc `shouldBe` ExitSuccess
        readIORef captured >>= (`shouldBe` ["--flag", "value"])

  it "returns exit code 2 on unknown command" $ do
    rc <- dispatchCli emptyCommandRegistry ["unknown:command"]
    rc `shouldBe` ExitFailure 2
