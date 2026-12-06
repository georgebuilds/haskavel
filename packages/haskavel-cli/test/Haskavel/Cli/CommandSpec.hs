module Haskavel.Cli.CommandSpec (spec) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  ContractGenConfig (..),
  commandRegistryEntries,
  contractGenerateCommand,
  dispatchCli,
  emptyCommandRegistry,
  registerCommand,
  registerExtensionCommands,
  routeListCommand,
 )
import Haskavel.Contract (TsDecl (..))
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.Inertia (PageRegistryError (..), emptyPageRegistry)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "Haskavel.Cli.Command" $ do
  it "rejects empty and duplicate command names" $ do
    let blankCmd = CliCommand {cmdName = "  ", cmdSummary = "blank", cmdRun = \_ -> pure ExitSuccess}
        pingCmd = CliCommand {cmdName = "app:ping", cmdSummary = "Ping", cmdRun = \_ -> pure ExitSuccess}
    case registerCommand blankCmd emptyCommandRegistry of
      Left msg -> msg `shouldBe` "CLI command name must not be empty"
      Right _ -> expectationFailure "Expected blank command rejection"
    case registerCommand pingCmd emptyCommandRegistry >>= registerCommand pingCmd of
      Left msg -> msg `shouldBe` "Duplicate CLI command registered: app:ping"
      Right _ -> expectationFailure "Expected duplicate command rejection"

  it "registers extension commands and preserves per-command scopes alongside project commands" $ do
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
        rListCmd = routeListCommand [] []
    case registerCommand rListCmd emptyCommandRegistry >>= registerExtensionCommands [ext] of
      Left err -> expectationFailure ("Unexpected registration failure: " <> show err)
      Right reg -> do
        let entries = commandRegistryEntries ScopeProject reg
        map (\e -> (e.entryName, e.entryScope)) entries
          `shouldBe` [("route:list", ScopeProject), ("sample:echo", ScopeExtension)]
        rc <- dispatchCli reg ["sample:echo", "--flag", "value"]
        rc `shouldBe` ExitSuccess
        readIORef captured >>= (`shouldBe` ["--flag", "value"])

  it "returns exit code 2 on unknown command" $ do
    rc <- dispatchCli emptyCommandRegistry ["unknown:command"]
    rc `shouldBe` ExitFailure 2

  it "returns exit code 1 on unknown flags for route:list and contract:generate" $ do
    let rCmd = routeListCommand [] []
        cCmd =
          contractGenerateCommand
            ContractGenConfig
              { cgProjectRoot = "."
              , cgDefaultOutDir = "out"
              , cgRoutes = []
              , cgPageRegistry = Right emptyPageRegistry
              , cgExtraDecls = []
              , cgManualContracts = []
              }
    rCmd.cmdRun ["--bogus"] >>= (`shouldBe` ExitFailure 1)
    cCmd.cmdRun ["--bogus"] >>= (`shouldBe` ExitFailure 1)
    cCmd.cmdRun ["--out"] >>= (`shouldBe` ExitFailure 1)

  it "writes generated contracts, checks drift (exit 3), and fails validation (exit 2)" $ do
    withSystemTempDirectory "lh-cli-gen" $ \tmpDir -> do
      let outDir = tmpDir </> "generated"
          baseCfg =
            ContractGenConfig
              { cgProjectRoot = tmpDir
              , cgDefaultOutDir = outDir
              , cgRoutes = []
              , cgPageRegistry = Right emptyPageRegistry
              , cgExtraDecls = [TsBrandedId "SampleId"]
              , cgManualContracts = []
              }
          cCmd = contractGenerateCommand baseCfg
      -- Missing files -> drift exit 3
      cCmd.cmdRun ["--check", "--out", T.pack outDir] >>= (`shouldBe` ExitFailure 3)
      -- Generate -> exit 0
      cCmd.cmdRun ["--out", T.pack outDir] >>= (`shouldBe` ExitSuccess)
      -- Clean check -> exit 0
      cCmd.cmdRun ["--check", "--out", T.pack outDir] >>= (`shouldBe` ExitSuccess)
      -- Clean check with --json -> exit 0
      cCmd.cmdRun ["--check", "--json", "--out", T.pack outDir] >>= (`shouldBe` ExitSuccess)
      -- Mutate one file -> drift exit 3
      appendFile (outDir </> "types.ts") "\n// drift\n"
      cCmd.cmdRun ["--check", "--out", T.pack outDir] >>= (`shouldBe` ExitFailure 3)
      cCmd.cmdRun ["--check", "--json", "--out", T.pack outDir] >>= (`shouldBe` ExitFailure 3)
      -- Validation error (duplicate page component) -> exit 2
      let badCmd =
            contractGenerateCommand
              baseCfg {cgPageRegistry = Left (DuplicatePageComponent "Posts/Edit" "A" "B")}
      badCmd.cmdRun ["--check"] >>= (`shouldBe` ExitFailure 2)
      badCmd.cmdRun ["--check", "--json"] >>= (`shouldBe` ExitFailure 2)
