module Main (main) where

import Application (
  allStarterEntityDefs,
  starterAppMounts,
  starterExtensionList,
  starterExtensions,
 )
import Config (StarterConfig (..), loadStarterConfig)
import Control.Exception (throwIO)
import Data.Foldable (foldlM)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Http.Requests.Auth (authExtraDecls)
import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)
import Laravel.Cli.Command (
  ContractGenConfig (..),
  MigrateCliConfig (..),
  contractGenerateCommand,
  dispatchCli,
  emptyCommandRegistry,
  migrationCommands,
  registerCommand,
  registerExtensionCommands,
  routeListCommand,
 )
import Laravel.Config (CoreConfig (..), renderConfigErrors)
import Laravel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  MigrationSource (..),
  defaultMigrationConfig,
  withExtensionMigrations,
 )
import Laravel.Extension (Extension (..))
import Routes.Api (apiRouteInventory)
import Routes.Web (starterPageRegistry, webRouteInventory)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (normalise, (</>))
import System.IO (stderr)

resolveStarterRoot :: IO FilePath
resolveStarterRoot = do
  inStarter <- doesFileExist "application.cabal"
  if inStarter
    then pure "."
    else do
      hasStarterSubdir <- doesFileExist ("starter" </> "application.cabal")
      if hasStarterSubdir then pure "starter" else pure "."

{- | Loads the starter configuration and binds it to the application migrations directory
plus every 'MigrationSource' registered by the starter's extensions. Configuration errors
surface as 'InvalidMigrationConfig' so migration commands exit 1.
-}
loadStarterMigrationConfig :: FilePath -> IO MigrationConfig
loadStarterMigrationConfig migrationsDir = do
  loaded <- loadStarterConfig starterExtensions
  case loaded of
    Left errs -> throwIO (InvalidMigrationConfig (renderConfigErrors errs))
    Right cfg -> do
      let base = defaultMigrationConfig cfg.core.databaseUrl
      pure $
        withExtensionMigrations
          starterExtensions
          MigrationConfig
            { databaseUrl = base.databaseUrl
            , migrationSources = [MigrationDirectory migrationsDir]
            , targetSchema = base.targetSchema
            , lockTimeoutMs = base.lockTimeoutMs
            }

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
          , cgExtraDecls = starterExtraDecls <> authExtraDecls
          , cgManualContracts = starterManualContracts
          }
      migrationsDir = normalise (starterRoot </> "database" </> "migrations")
      migCliCfg =
        MigrateCliConfig
          { loadMigrationConfig = loadStarterMigrationConfig migrationsDir
          , appEntityDefs = allStarterEntityDefs
          , extraFrameworkTables = []
          , defaultMigrationsDir = migrationsDir
          }
      builtIns =
        [ routeListCommand allRoutes allMounts
        , contractGenerateCommand genCfg
        ]
          <> migrationCommands migCliCfg
      regResult =
        foldlM (flip registerCommand) emptyCommandRegistry builtIns
          >>= registerExtensionCommands starterExtensionList
  case regResult of
    Left err -> do
      TIO.hPutStrLn stderr ("Failed to build starter CLI command registry: " <> err)
      exitWith (ExitFailure 1)
    Right registry -> do
      rc <- dispatchCli registry args
      exitWith rc
