module Main (main) where

import Application (
  acquireStarterWorkerAppEnvOrExit,
  allStarterEntityDefs,
  healthRoutesMeta,
  starterAppMounts,
  starterExtensionList,
  starterExtensions,
  starterJobRegistry,
 )
import Config (StarterConfig (..), loadStarterConfig)
import Control.Concurrent (threadDelay)
import Control.Exception (throwIO)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.Foldable (foldlM, for_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Command (
  ContractGenConfig (..),
  MigrateCliConfig (..),
  QueueCliConfig (..),
  ScheduleCliConfig (..),
  contractGenerateCommand,
  dispatchCli,
  emptyCommandRegistry,
  migrationCommands,
  queueCommands,
  registerCommand,
  registerExtensionCommands,
  routeListCommand,
  scheduleCommands,
 )
import Haskavel.Config (CoreConfig (..), renderConfigErrors)
import Haskavel.Core.App (AppEnv)
import Haskavel.Core.Lifecycle (ResourceScope)
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  MigrationSource (..),
  defaultMigrationConfig,
  withExtensionMigrations,
 )
import Haskavel.Extension (Extension (..))
import Haskavel.Jobs (
  JobContext (..),
  JobDefinition (..),
  JobError (..),
  JobRegistry,
  registerJob,
 )
import Http.Requests.Auth (authExtraDecls)
import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)
import Routes.Api (apiRouteInventory)
import Routes.Web (starterPageRegistry, webRouteInventory)
import Schedule.Tasks (starterScheduleRegistry)
import System.Directory (doesFileExist)
import System.Environment (getArgs, lookupEnv)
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

loadStarterWorkerAppEnv :: ResourceScope -> IO (Either Text AppEnv)
loadStarterWorkerAppEnv scope = do
  loaded <- loadStarterConfig starterExtensions
  case loaded of
    Left errs -> pure (Left (renderConfigErrors errs))
    Right cfg -> Right <$> acquireStarterWorkerAppEnvOrExit scope cfg

data TestSleepDrillPayload = TestSleepDrillPayload
  { tsdSleepMs :: !Int
  , tsdAttempt1SleepMs :: !(Maybe Int)
  , tsdReadyFile :: !(Maybe FilePath)
  , tsdFailIfFile :: !(Maybe FilePath)
  }

testSleepDrillJob :: JobDefinition TestSleepDrillPayload
testSleepDrillJob =
  JobDefinition
    { jobTypeName = "test.sleep_drill"
    , jobPayloadVersion = 1
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 3
    , jobDefaultTimeout = 30
    , jobEncodePayload = \p ->
        object
          [ "attempt1SleepMs" .= p.tsdAttempt1SleepMs
          , "failIfFile" .= p.tsdFailIfFile
          , "readyFile" .= p.tsdReadyFile
          , "sleepMs" .= p.tsdSleepMs
          ]
    , jobDecodePayload = \ver val ->
        if ver /= 1
          then Left (JobUnsupportedPayloadVersion "test.sleep_drill" ver [1])
          else
            either (Left . JobDecodeError 1 . T.pack) Right $
              parseEither
                ( withObject "TestSleepDrillPayload" $ \o ->
                    TestSleepDrillPayload
                      <$> o .: "sleepMs"
                      <*> o .:? "attempt1SleepMs"
                      <*> o .:? "readyFile"
                      <*> o .:? "failIfFile"
                )
                val
    , jobHandler = \ctx payload -> liftIO $ do
        for_ payload.tsdReadyFile $ \fp -> writeFile fp ("attempt:" <> show ctx.jobCtxAttempt)
        for_ payload.tsdFailIfFile $ \fp -> do
          shouldFail <- doesFileExist fp
          when shouldFail (throwIO (JobTransientError ("Injected fault file present: " <> T.pack fp)))
        let waitMs =
              case (ctx.jobCtxAttempt, payload.tsdAttempt1SleepMs) of
                (1, Just firstMs) -> firstMs
                _ -> payload.tsdSleepMs
        threadDelay (max 1 waitMs * 1000)
    }

resolveCliJobRegistry :: IO JobRegistry
resolveCliJobRegistry = do
  mEnv <- lookupEnv "APP_ENV"
  let isTestEnv = maybe False (\raw -> T.toLower (T.strip (T.pack raw)) == "test") mEnv
  if isTestEnv
    then case registerJob testSleepDrillJob starterJobRegistry of
      Right reg -> pure reg
      Left err -> error ("Failed to register test drill job: " <> show err)
    else pure starterJobRegistry

main :: IO ()
main = do
  args <- map T.pack <$> getArgs
  starterRoot <- resolveStarterRoot
  cliJobReg <- resolveCliJobRegistry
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
      queueCliCfg =
        QueueCliConfig
          { qccLoadAppEnv = loadStarterWorkerAppEnv
          , qccJobRegistry = cliJobReg
          }
      scheduleCliCfg =
        ScheduleCliConfig
          { sccLoadAppEnv = loadStarterWorkerAppEnv
          , sccRegistry = starterScheduleRegistry
          }
      builtIns =
        [ routeListCommand (healthRoutesMeta <> allRoutes) allMounts
        , contractGenerateCommand genCfg
        ]
          <> migrationCommands migCliCfg
          <> queueCommands queueCliCfg
          <> scheduleCommands scheduleCliCfg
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
