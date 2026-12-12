module Main (main) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  formatCommandTable,
 )
import Haskavel.Cli.Dev (
  DevOptions (..),
  devUsageText,
  parseDevOptions,
  runDevCommand,
 )
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Cli.Make (
  parseMakeControllerOptions,
  parseMakeJobOptions,
  parseMakeModelOptions,
  parseMakeRequestOptions,
  runMakeController,
  runMakeJob,
  runMakeModel,
  runMakeRequest,
 )
import Haskavel.Cli.New (
  NewOptions (..),
  newUsageText,
  parseNewOptionsWithProfile,
  runNewCommandWithProfile,
 )
import Haskavel.Cli.Project (
  ProjectContext (..),
  ProjectDiscoveryError (..),
  delegateToProjectCli,
  discoverProject,
  runProjectCliCaptureJson,
 )
import Haskavel.Cli.Skills (
  SkillsCheckOptions (..),
  parseSkillsCheckOptions,
  runSkillsCheckCommand,
 )
import Haskavel.Cli.Tinker (
  TinkerOptions (..),
  parseTinkerOptions,
  runTinkerCommand,
  tinkerUsageText,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

cliVersion :: Text
cliVersion = "haskavel 0.3.0.0"

newtype ProjectListPayload = ProjectListPayload
  { projectCommands :: [CommandListEntry]
  }

instance FromJSON ProjectListPayload where
  parseJSON = withObject "ProjectListPayload" $ \obj ->
    ProjectListPayload <$> obj .: "commands"

workspaceEntries :: [CommandListEntry]
workspaceEntries =
  [ CommandListEntry
      { entryName = "dev"
      , entryScope = ScopeWorkspace
      , entrySummary = "Run supervised GHCi reload server and Vite 6 HMR"
      }
  , CommandListEntry
      { entryName = "list"
      , entryScope = ScopeWorkspace
      , entrySummary = "List available workspace, project, and extension commands"
      }
  , CommandListEntry
      { entryName = "make:controller"
      , entryScope = ScopeWorkspace
      , entrySummary = "Generate a typed controller module under app/Http/Controllers/"
      }
  , CommandListEntry
      { entryName = "make:job"
      , entryScope = ScopeWorkspace
      , entrySummary = "Generate a versioned background job module under app/Jobs/"
      }
  , CommandListEntry
      { entryName = "make:model"
      , entryScope = ScopeWorkspace
      , entrySummary =
          "Generate a cohesive Persistent model (or non-destructive group draft) and optional migration"
      }
  , CommandListEntry
      { entryName = "make:request"
      , entryScope = ScopeWorkspace
      , entrySummary = "Generate a ViaContract request DTO and validation stub under app/Http/Requests/"
      }
  , CommandListEntry
      { entryName = "new"
      , entryScope = ScopeWorkspace
      , entrySummary = "Scaffold a new Haskavel full-stack project"
      }
  , CommandListEntry
      { entryName = "skills:check"
      , entryScope = ScopeWorkspace
      , entrySummary = "Validate .agents/skills/*/SKILL.md against real files, modules, and CLI commands"
      }
  , CommandListEntry
      { entryName = "tinker"
      , entryScope = ScopeWorkspace
      , entrySummary = "Start cabal repl over the project library with scoped DB helpers"
      }
  , CommandListEntry
      { entryName = "version"
      , entryScope = ScopeWorkspace
      , entrySummary = "Print the haskavel CLI version"
      }
  ]

defaultProjectCommandNames :: [Text]
defaultProjectCommandNames =
  [ "cache:prune"
  , "contract:generate"
  , "mail:smtp-check"
  , "mail:smtp-status"
  , "migrate"
  , "migrate:check-drift"
  , "migrate:draft"
  , "migrate:status"
  , "queue:failed"
  , "queue:retry"
  , "queue:work"
  , "redis:check"
  , "redis:status"
  , "route:list"
  , "schedule:list"
  , "schedule:run"
  , "schedule:work"
  , "storage:s3-check"
  , "storage:s3-status"
  , "workflow:cancel"
  , "workflow:inspect"
  , "workflow:list"
  , "workflow:replay"
  , "workflow:signal"
  ]

main :: IO ()
main = do
  rawArgs <- map T.pack <$> getArgs
  let (mProjectDir, remaining) = extractProjectFlag rawArgs
  exitCode <- runCli mProjectDir remaining
  exitWith exitCode

extractProjectFlag :: [Text] -> (Maybe FilePath, [Text])
extractProjectFlag = go Nothing []
  where
    go mProj acc [] = (mProj, reverse acc)
    go _ acc ("--project" : dir : rest) = go (Just (T.unpack dir)) acc rest
    go mProj acc (arg : rest)
      | Just dir <- T.stripPrefix "--project=" arg =
          go (Just (T.unpack dir)) acc rest
      | otherwise =
          go mProj (arg : acc) rest

runCli :: Maybe FilePath -> [Text] -> IO ExitCode
runCli mProjectDir args =
  case args of
    [] -> runList mProjectDir False
    ["--help"] -> runList mProjectDir False
    ["-h"] -> runList mProjectDir False
    ("list" : rest) ->
      case rest of
        [] -> runList mProjectDir False
        ["--json"] -> runList mProjectDir True
        _ -> reportInvalidUsage ("Unsupported arguments for list: " <> T.unwords rest) ("--json" `elem` rest)
    ("new" : rest) ->
      case parseNewOptionsWithProfile rest of
        Left errMsg ->
          reportInvalidUsage errMsg ("--json" `elem` rest)
        Right (opts, profile)
          | opts.newHelp -> do
              TIO.putStr newUsageText
              pure ExitSuccess
          | otherwise -> runNewCommandWithProfile profile opts
    ("make:controller" : rest) ->
      withParsedMake mProjectDir rest parseMakeControllerOptions runMakeController
    ("make:request" : rest) ->
      withParsedMake mProjectDir rest parseMakeRequestOptions runMakeRequest
    ("make:model" : rest) ->
      withParsedMake mProjectDir rest parseMakeModelOptions runMakeModel
    ("make:job" : rest) ->
      withParsedMake mProjectDir rest parseMakeJobOptions runMakeJob
    ("skills:check" : rest) ->
      case parseSkillsCheckOptions rest of
        Left errMsg ->
          reportInvalidUsage errMsg ("--json" `elem` rest)
        Right opts -> runSkillsCheck mProjectDir opts
    ("dev" : rest) ->
      case parseDevOptions rest of
        Left errMsg ->
          reportInvalidUsage errMsg ("--json" `elem` rest)
        Right opts
          | opts.devHelp -> do
              TIO.putStr devUsageText
              pure ExitSuccess
          | otherwise -> do
              discovered <- discoverProject mProjectDir
              case discovered of
                Right ctx -> runDevCommand ctx opts
                Left discErr -> do
                  TIO.hPutStrLn stderr ("Project discovery failed: " <> renderDiscoveryError discErr)
                  pure (ExitFailure 1)
    ("tinker" : rest) ->
      case parseTinkerOptions rest of
        Left errMsg ->
          reportInvalidUsage errMsg ("--json" `elem` rest)
        Right opts
          | opts.tinkerHelp -> do
              TIO.putStr tinkerUsageText
              pure ExitSuccess
          | otherwise -> do
              discovered <- discoverProject mProjectDir
              case discovered of
                Right ctx -> runTinkerCommand ctx opts
                Left discErr -> do
                  TIO.hPutStrLn stderr ("Project discovery failed: " <> renderDiscoveryError discErr)
                  pure (ExitFailure 1)
    ("version" : rest) ->
      case rest of
        [] -> do
          TIO.putStrLn cliVersion
          pure ExitSuccess
        ["--json"] -> do
          writeCanonicalJson
            ( Aeson.object
                [ "schemaVersion" .= schemaVersion
                , "version" .= cliVersion
                ]
            )
          pure ExitSuccess
        _ ->
          reportInvalidUsage ("Unsupported arguments for version: " <> T.unwords rest) ("--json" `elem` rest)
    (cmdName : rest) -> do
      let wantsJson = "--json" `elem` rest
      discovered <- discoverProject mProjectDir
      case discovered of
        Right ctx -> delegateToProjectCli ctx (cmdName : rest)
        Left discErr ->
          if wantsJson
            then do
              writeCliJsonError
                "UnknownCommand"
                ( Aeson.object
                    [ "command" .= cmdName
                    , "message" .= ("Unknown command: " <> cmdName)
                    , "projectDiscovery" .= renderDiscoveryError discErr
                    ]
                )
              pure (ExitFailure 2)
            else do
              TIO.hPutStrLn stderr ("Unknown command: " <> cmdName)
              TIO.hPutStrLn stderr ("Project discovery: " <> renderDiscoveryError discErr)
              pure (ExitFailure 2)

withParsedMake ::
  Maybe FilePath ->
  [Text] ->
  ([Text] -> Either Text opts) ->
  (ProjectContext -> opts -> IO ExitCode) ->
  IO ExitCode
withParsedMake mProjectDir rest parser runner =
  let wantsJson = "--json" `elem` rest
   in case parser rest of
        Left errMsg -> reportInvalidUsage errMsg wantsJson
        Right opts -> do
          discovered <- discoverProject mProjectDir
          case discovered of
            Right ctx -> runner ctx opts
            Left discErr -> reportDiscoveryFailure wantsJson discErr

runSkillsCheck :: Maybe FilePath -> SkillsCheckOptions -> IO ExitCode
runSkillsCheck mProjectDir opts = do
  let discoveryHint = maybe mProjectDir Just opts.scRoot
  discovered <- discoverProject discoveryHint
  case (opts.scRoot, discovered) of
    (Just explicitRoot, Right ctx) -> do
      knownCmds <- resolveKnownCommands (Just ctx)
      runSkillsCheckCommand explicitRoot knownCmds opts
    (Just explicitRoot, Left _) -> do
      knownCmds <- resolveKnownCommands Nothing
      runSkillsCheckCommand explicitRoot knownCmds opts
    (Nothing, Right ctx) -> do
      knownCmds <- resolveKnownCommands (Just ctx)
      runSkillsCheckCommand ctx.projRoot knownCmds opts
    (Nothing, Left discErr) ->
      reportDiscoveryFailure opts.scJson discErr

resolveKnownCommands :: Maybe ProjectContext -> IO (Set Text)
resolveKnownCommands mCtx = do
  let baseNames = Set.fromList (map (.entryName) workspaceEntries)
  case mCtx of
    Nothing ->
      pure (Set.union baseNames (Set.fromList defaultProjectCommandNames))
    Just ctx -> do
      captured <- runProjectCliCaptureJson ctx ["list", "--json"]
      case captured of
        Right rawJson ->
          case Aeson.eitherDecode @ProjectListPayload rawJson of
            Right payload ->
              pure (Set.union baseNames (Set.fromList (map (.entryName) payload.projectCommands)))
            Left _ ->
              pure (Set.union baseNames (Set.fromList defaultProjectCommandNames))
        Left _ ->
          pure (Set.union baseNames (Set.fromList defaultProjectCommandNames))

runList :: Maybe FilePath -> Bool -> IO ExitCode
runList mProjectDir asJson = do
  discovered <- discoverProject mProjectDir
  (projDetected, projPkg, projEntries, mWarn) <-
    case discovered of
      Left _ -> pure (False, Nothing, [], Nothing)
      Right ctx -> do
        captured <- runProjectCliCaptureJson ctx ["list", "--json"]
        case captured of
          Left errMsg ->
            pure (True, Just ctx.projPackageName, [], Just errMsg)
          Right rawJson ->
            case Aeson.eitherDecode @ProjectListPayload rawJson of
              Left parseErr ->
                pure (True, Just ctx.projPackageName, [], Just (T.pack parseErr))
              Right payload ->
                pure (True, Just ctx.projPackageName, payload.projectCommands, Nothing)
  let merged = mergeEntries workspaceEntries projEntries
  case mWarn of
    Just warnMsg | not asJson -> TIO.hPutStrLn stderr ("Warning: " <> warnMsg)
    _ -> pure ()
  if asJson
    then do
      let pkgVal :: Value
          pkgVal = maybe Null Aeson.toJSON projPkg
      writeCanonicalJson
        ( Aeson.object
            [ "commands" .= merged
            , "projectDetected" .= projDetected
            , "projectPackage" .= pkgVal
            , "schemaVersion" .= schemaVersion
            ]
        )
      pure ExitSuccess
    else do
      TIO.putStrLn cliVersion
      case projPkg of
        Just pkg -> TIO.putStrLn ("Project: " <> pkg)
        Nothing -> pure ()
      TIO.putStr (formatCommandTable merged)
      pure ExitSuccess

mergeEntries :: [CommandListEntry] -> [CommandListEntry] -> [CommandListEntry]
mergeEntries wsEntries projEntries =
  let wsMap = Map.fromList [(e.entryName, e) | e <- wsEntries]
      projMap = Map.fromList [(e.entryName, e) | e <- projEntries]
      -- Workspace commands take precedence for shared names such as "list".
      combined = Map.union wsMap projMap
   in sortOn (.entryName) (Map.elems combined)

reportInvalidUsage :: Text -> Bool -> IO ExitCode
reportInvalidUsage msg asJson =
  if asJson
    then do
      writeCliJsonError
        "InvalidUsage"
        (Aeson.object ["message" .= msg])
      pure (ExitFailure 2)
    else do
      TIO.hPutStrLn stderr msg
      pure (ExitFailure 2)

reportDiscoveryFailure :: Bool -> ProjectDiscoveryError -> IO ExitCode
reportDiscoveryFailure asJson discErr =
  if asJson
    then do
      writeCliJsonError
        "ProjectNotFound"
        (Aeson.object ["message" .= renderDiscoveryError discErr])
      pure (ExitFailure 1)
    else do
      TIO.hPutStrLn stderr ("Project discovery failed: " <> renderDiscoveryError discErr)
      pure (ExitFailure 1)

renderDiscoveryError :: ProjectDiscoveryError -> Text
renderDiscoveryError err =
  case err of
    ProjectNotFound p -> "No Haskavel project found from " <> T.pack p
    MissingCliExecutable p -> "No *-cli executable declared in " <> T.pack p
    InvalidCabalManifest p reason -> "Invalid Cabal manifest " <> T.pack p <> ": " <> reason
