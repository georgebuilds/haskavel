module Main (main) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Cli.Command (
  CommandListEntry (..),
  CommandScope (..),
  formatCommandTable,
 )
import Laravel.Cli.Dev (
  DevOptions (..),
  devUsageText,
  parseDevOptions,
  runDevCommand,
 )
import Laravel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Laravel.Cli.Project (
  ProjectContext (..),
  ProjectDiscoveryError (..),
  delegateToProjectCli,
  discoverProject,
  runProjectCliCaptureJson,
 )
import Laravel.Cli.Tinker (
  TinkerOptions (..),
  parseTinkerOptions,
  runTinkerCommand,
  tinkerUsageText,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

cliVersion :: Text
cliVersion = "laravel-hs 0.1.0.0"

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
      { entryName = "tinker"
      , entryScope = ScopeWorkspace
      , entrySummary = "Start cabal repl over the project library with scoped DB helpers"
      }
  , CommandListEntry
      { entryName = "version"
      , entryScope = ScopeWorkspace
      , entrySummary = "Print the laravel-hs CLI version"
      }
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

renderDiscoveryError :: ProjectDiscoveryError -> Text
renderDiscoveryError err =
  case err of
    ProjectNotFound p -> "No Laravel Haskell project found from " <> T.pack p
    MissingCliExecutable p -> "No *-cli executable declared in " <> T.pack p
    InvalidCabalManifest p reason -> "Invalid Cabal manifest " <> T.pack p <> ": " <> reason
