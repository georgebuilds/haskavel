module Main (main) where

import Application (starterAppMounts, starterExtensionList)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)
import Laravel.Cli.Command (
  ContractGenConfig (..),
  contractGenerateCommand,
  dispatchCli,
  emptyCommandRegistry,
  registerCommand,
  registerExtensionCommands,
  routeListCommand,
 )
import Laravel.Extension (Extension (..))
import Routes.Api (apiRouteInventory)
import Routes.Web (starterPageRegistry, webRouteInventory)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (stderr)

resolveStarterRoot :: IO FilePath
resolveStarterRoot = do
  inStarter <- doesFileExist "application.cabal"
  if inStarter
    then pure "."
    else do
      hasStarterSubdir <- doesFileExist ("starter" </> "application.cabal")
      if hasStarterSubdir then pure "starter" else pure "."

main :: IO ()
main = do
  args <- map T.pack <$> getArgs
  starterRoot <- resolveStarterRoot
  let allRoutes = webRouteInventory <> apiRouteInventory
      allMounts = concatMap (.extRoutes) starterExtensionList <> starterAppMounts
      genCfg =
        ContractGenConfig
          { cgProjectRoot = starterRoot
          , cgDefaultOutDir = starterRoot </> "resources" </> "js" </> "generated"
          , cgRoutes = allRoutes
          , cgPageRegistry = starterPageRegistry
          , cgExtraDecls = starterExtraDecls
          , cgManualContracts = starterManualContracts
          }
      regResult =
        registerCommand (routeListCommand allRoutes allMounts) emptyCommandRegistry
          >>= registerCommand (contractGenerateCommand genCfg)
          >>= registerExtensionCommands starterExtensionList
  case regResult of
    Left err -> do
      TIO.hPutStrLn stderr ("Failed to build starter CLI command registry: " <> err)
      exitWith (ExitFailure 1)
    Right registry -> do
      rc <- dispatchCli registry args
      exitWith rc
