{- |
Module      : Haskavel.Cli.Command
Description : Unified Haskavel CLI command registry, dispatcher, and core built-in commands.
License     : MIT

Implements scoped command registration, extension command wiring, canonical
table and JSON dispatch, and built-in @route:list@ and @contract:generate@
commands.
-}
module Haskavel.Cli.Command (
  CommandRegistry (..),
  CommandScope (..),
  CommandListEntry (..),
  ContractGenConfig (..),
  emptyCommandRegistry,
  registerCommand,
  registerCommandWithScope,
  registerExtensionCommands,
  commandRegistryEntries,
  formatCommandTable,
  dispatchCli,
  dispatchCliWithScope,
  routeListCommand,
  contractGenerateCommand,

  -- * Migration command builders (re-exported from "Haskavel.Cli.Migrate")
  MigrateCliConfig (..),
  migrateCommand,
  migrateStatusCommand,
  migrateCheckDriftCommand,
  migrateDraftCommand,
  migrationCommands,

  -- * Queue command builders (re-exported from "Haskavel.Cli.Queue")
  QueueCliConfig (..),
  queueWorkCommand,
  queueFailedCommand,
  queueRetryCommand,
  queueCommands,

  -- * Schedule and cache command builders (re-exported from "Haskavel.Cli.Schedule")
  ScheduleCliConfig (..),
  scheduleListCommand,
  scheduleRunCommand,
  scheduleWorkCommand,
  cachePruneCommand,
  scheduleCommands,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.List (sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Cli.Migrate (
  MigrateCliConfig (..),
  migrateCheckDriftCommand,
  migrateCommand,
  migrateDraftCommand,
  migrateStatusCommand,
  migrationCommands,
 )
import Haskavel.Cli.Queue (
  QueueCliConfig (..),
  queueCommands,
  queueFailedCommand,
  queueRetryCommand,
  queueWorkCommand,
 )
import Haskavel.Cli.Schedule (
  ScheduleCliConfig (..),
  cachePruneCommand,
  scheduleCommands,
  scheduleListCommand,
  scheduleRunCommand,
  scheduleWorkCommand,
 )
import Haskavel.Contract (SomeManualContract, TsDecl)
import Haskavel.Contract.TypeScript (
  ContractEmitError (..),
  DriftEntry (..),
  ManualFixtureError (..),
  checkGeneratedFiles,
  generateAllContractFiles,
  normalizeDecls,
  verifyManualFixtures,
  writeGeneratedFiles,
 )
import Haskavel.Extension (CliCommand (..), Extension (..), MountedWai)
import Haskavel.Inertia (
  PageEntry (..),
  PageRegistry (..),
  PageRegistryError (..),
  pageRegistryDecls,
 )
import Haskavel.Routing (
  RouteMeta,
  mountedWaiRouteMeta,
  renderRouteJson,
  renderRouteTable,
 )
import System.Exit (ExitCode (..))
import System.FilePath (normalise, (</>))
import System.IO (hFlush, stderr, stdout)

newtype CommandRegistry = CommandRegistry
  { unCommandRegistry :: Map Text (Maybe CommandScope, CliCommand)
  }

data CommandScope
  = ScopeWorkspace
  | ScopeProject
  | ScopeExtension
  deriving stock (Eq, Ord, Show)

scopeToText :: CommandScope -> Text
scopeToText scope =
  case scope of
    ScopeWorkspace -> "workspace"
    ScopeProject -> "project"
    ScopeExtension -> "extension"

scopeFromText :: Text -> Maybe CommandScope
scopeFromText raw =
  case raw of
    "workspace" -> Just ScopeWorkspace
    "project" -> Just ScopeProject
    "extension" -> Just ScopeExtension
    _ -> Nothing

data CommandListEntry = CommandListEntry
  { entryName :: !Text
  , entryScope :: !CommandScope
  , entrySummary :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON CommandListEntry where
  toJSON entry =
    Aeson.object
      [ "name" .= entry.entryName
      , "scope" .= scopeToText entry.entryScope
      , "summary" .= entry.entrySummary
      ]

instance FromJSON CommandListEntry where
  parseJSON = withObject "CommandListEntry" $ \obj -> do
    name <- obj .: "name"
    rawScope <- obj .: "scope"
    summary <- obj .: "summary"
    case scopeFromText rawScope of
      Nothing -> fail ("Unknown command scope: " <> T.unpack rawScope)
      Just scope ->
        pure
          CommandListEntry
            { entryName = name
            , entryScope = scope
            , entrySummary = summary
            }

emptyCommandRegistry :: CommandRegistry
emptyCommandRegistry = CommandRegistry Map.empty

registerCommand :: CliCommand -> CommandRegistry -> Either Text CommandRegistry
registerCommand cmd = registerCommandEntry Nothing cmd

registerCommandWithScope ::
  CommandScope -> CliCommand -> CommandRegistry -> Either Text CommandRegistry
registerCommandWithScope scope cmd = registerCommandEntry (Just scope) cmd

registerCommandEntry ::
  Maybe CommandScope -> CliCommand -> CommandRegistry -> Either Text CommandRegistry
registerCommandEntry mScope cmd (CommandRegistry reg)
  | T.null (T.strip cmd.cmdName) =
      Left "CLI command name must not be empty"
  | Map.member cmd.cmdName reg =
      Left ("Duplicate CLI command registered: " <> cmd.cmdName)
  | otherwise =
      Right (CommandRegistry (Map.insert cmd.cmdName (mScope, cmd) reg))

registerExtensionCommands :: [Extension] -> CommandRegistry -> Either Text CommandRegistry
registerExtensionCommands exts initial =
  foldl step (Right initial) (concatMap (.extCommands) exts)
  where
    step acc cmd = acc >>= registerCommandWithScope ScopeExtension cmd

commandRegistryEntries :: CommandScope -> CommandRegistry -> [CommandListEntry]
commandRegistryEntries defaultScope (CommandRegistry reg) =
  sortOn
    (.entryName)
    [ CommandListEntry
        { entryName = cmd.cmdName
        , entryScope = fromMaybe defaultScope mScope
        , entrySummary = cmd.cmdSummary
        }
    | (mScope, cmd) <- Map.elems reg
    ]

formatCommandTable :: [CommandListEntry] -> Text
formatCommandTable entries =
  let sorted = sortOn (.entryName) entries
      maxWidth = foldl (\acc e -> max acc (T.length e.entryName)) 8 sorted
      renderRow e =
        "  "
          <> T.justifyLeft (maxWidth + 2) ' ' e.entryName
          <> "["
          <> scopeToText e.entryScope
          <> "] "
          <> e.entrySummary
   in T.unlines ("Available commands:" : map renderRow sorted)

dispatchCli :: CommandRegistry -> [Text] -> IO ExitCode
dispatchCli = dispatchCliWithScope ScopeProject

dispatchCliWithScope :: CommandScope -> CommandRegistry -> [Text] -> IO ExitCode
dispatchCliWithScope defaultScope registry@(CommandRegistry reg) args =
  case args of
    [] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries defaultScope registry))
      pure ExitSuccess
    ["--help"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries defaultScope registry))
      pure ExitSuccess
    ["-h"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries defaultScope registry))
      pure ExitSuccess
    ["list"] -> do
      TIO.putStr (formatCommandTable (commandRegistryEntries defaultScope registry))
      pure ExitSuccess
    ["list", "--json"] -> do
      let payload =
            Aeson.object
              [ "commands" .= commandRegistryEntries defaultScope registry
              , "schemaVersion" .= schemaVersion
              ]
      writeCanonicalJson payload
      pure ExitSuccess
    (name : rest) ->
      case Map.lookup name reg of
        Just (_, cmd) -> cmd.cmdRun rest
        Nothing ->
          if "--json" `elem` rest
            then do
              writeCliJsonError
                "UnknownCommand"
                ( Aeson.object
                    [ "command" .= name
                    , "message" .= ("Unknown command: " <> name)
                    ]
                )
              pure (ExitFailure 2)
            else do
              TIO.hPutStrLn stderr ("Unknown command: " <> name)
              TIO.hPutStr stderr (formatCommandTable (commandRegistryEntries defaultScope registry))
              pure (ExitFailure 2)

-- | Reusable route:list [--json] command builder over Servant routes and MountedWai sub-apps.
routeListCommand :: [RouteMeta] -> [MountedWai] -> CliCommand
routeListCommand routes mounts =
  CliCommand
    { cmdName = "route:list"
    , cmdSummary = "List registered routes and mounted WAI sub-applications"
    , cmdRun = runRouteList
    }
  where
    allRoutes = routes <> map mountedWaiRouteMeta mounts

    runRouteList :: [Text] -> IO ExitCode
    runRouteList cliArgs =
      case cliArgs of
        [] -> do
          TIO.putStr (renderRouteTable allRoutes)
          hFlush stdout
          pure ExitSuccess
        ["--json"] -> do
          LBS.hPutStr stdout (renderRouteJson allRoutes)
          hFlush stdout
          pure ExitSuccess
        (bad : _) -> do
          TIO.hPutStrLn stderr ("Unknown flag or argument for route:list: " <> bad)
          TIO.hPutStrLn stderr "Usage: route:list [--json]"
          hFlush stderr
          pure (ExitFailure 1)

data ContractGenConfig = ContractGenConfig
  { cgProjectRoot :: !FilePath
  , cgDefaultOutDir :: !FilePath
  , cgRoutes :: ![RouteMeta]
  , cgPageRegistry :: !(Either PageRegistryError PageRegistry)
  , cgExtraDecls :: ![TsDecl]
  , cgManualContracts :: ![SomeManualContract]
  }

data ContractGenOpts = ContractGenOpts
  { optCheck :: !Bool
  , optJson :: !Bool
  , optOutDir :: !(Maybe FilePath)
  }

parseContractGenArgs :: [Text] -> Either Text ContractGenOpts
parseContractGenArgs = go (ContractGenOpts False False Nothing)
  where
    go opts [] = Right opts
    go opts ("--check" : rest) = go opts {optCheck = True} rest
    go opts ("--json" : rest) = go opts {optJson = True} rest
    go opts ("--out" : dir : rest)
      | T.null (T.strip dir) = Left "Missing directory argument for --out"
      | otherwise = go opts {optOutDir = Just (T.unpack dir)} rest
    go _ ["--out"] = Left "Missing directory argument for --out"
    go opts (arg : rest)
      | Just dir <- T.stripPrefix "--out=" arg =
          if T.null (T.strip dir)
            then Left "Missing directory argument for --out"
            else go opts {optOutDir = Just (T.unpack dir)} rest
      | otherwise = Left ("Unknown flag or argument for contract:generate: " <> arg)

-- | Reusable contract:generate [--check] [--json] [--out DIR] command builder.
contractGenerateCommand :: ContractGenConfig -> CliCommand
contractGenerateCommand cfg =
  CliCommand
    { cmdName = "contract:generate"
    , cmdSummary = "Generate deterministic TypeScript contracts, route helpers, and manifest.json"
    , cmdRun = runContractGen
    }
  where
    runContractGen :: [Text] -> IO ExitCode
    runContractGen cliArgs =
      let wantsJsonOnErr = "--json" `elem` cliArgs
       in case parseContractGenArgs cliArgs of
            Left usageErr -> do
              if wantsJsonOnErr
                then
                  writeCliJsonError
                    "InvalidUsage"
                    (Aeson.object ["message" .= usageErr])
                else do
                  TIO.hPutStrLn stderr usageErr
                  TIO.hPutStrLn stderr "Usage: contract:generate [--check] [--json] [--out DIR]"
                  hFlush stderr
              pure (ExitFailure 1)
            Right opts -> do
              let outDir = fromMaybe cfg.cgDefaultOutDir opts.optOutDir
                  expectedFiles =
                    sort $
                      map
                        (\name -> T.pack (normalise (outDir </> name)))
                        ["manifest.json", "patch.ts", "routes.ts", "scalars.ts", "types.ts"]
              case cfg.cgPageRegistry of
                Left regErr -> do
                  let msg = "PageRegistry validation failed: " <> renderPageRegistryError regErr
                  if opts.optJson
                    then writeCliJsonError "PageRegistryError" (Aeson.object ["message" .= msg])
                    else do
                      TIO.hPutStrLn stderr msg
                      hFlush stderr
                  pure (ExitFailure 2)
                Right reg -> do
                  let allDecls = pageRegistryDecls reg <> cfg.cgExtraDecls
                      pages = [(e.pageComponent, e.pagePropsContractName) | e <- Map.elems reg.unPageRegistry]
                  case normalizeDecls allDecls of
                    Left emitErr -> do
                      let msg = "Contract declaration conflict: " <> renderEmitError emitErr
                      if opts.optJson
                        then writeCliJsonError "ContractEmitError" (Aeson.object ["message" .= msg])
                        else do
                          TIO.hPutStrLn stderr msg
                          hFlush stderr
                      pure (ExitFailure 2)
                    Right normDecls -> do
                      manualRes <- verifyManualFixtures cfg.cgProjectRoot normDecls cfg.cgManualContracts
                      case manualRes of
                        Left manualErrs -> do
                          if opts.optJson
                            then
                              writeCliJsonError
                                "ManualFixtureError"
                                ( Aeson.object
                                    [ "errors" .= map renderManualFixtureError manualErrs
                                    , "message" .= ("Manual contract override verification failed" :: Text)
                                    ]
                                )
                            else do
                              TIO.hPutStrLn stderr "Manual contract override verification failed:"
                              for_ manualErrs (TIO.hPutStrLn stderr . ("  - " <>) . renderManualFixtureError)
                              hFlush stderr
                          pure (ExitFailure 2)
                        Right () ->
                          case generateAllContractFiles pages normDecls cfg.cgRoutes of
                            Left emitErr -> do
                              let msg = "Contract generation failed: " <> renderEmitError emitErr
                              if opts.optJson
                                then writeCliJsonError "ContractEmitError" (Aeson.object ["message" .= msg])
                                else do
                                  TIO.hPutStrLn stderr msg
                                  hFlush stderr
                              pure (ExitFailure 2)
                            Right genFiles ->
                              if opts.optCheck
                                then do
                                  drifts <- checkGeneratedFiles outDir genFiles
                                  let driftedPaths = sort [T.pack (normalise d.driftFile) | d <- drifts]
                                  if opts.optJson
                                    then do
                                      writeCanonicalJson
                                        ( Aeson.object
                                            [ "checkOnly" .= True
                                            , "driftedFiles" .= driftedPaths
                                            , "files" .= expectedFiles
                                            , "schemaVersion" .= schemaVersion
                                            , "upToDate" .= null drifts
                                            ]
                                        )
                                      pure (if null drifts then ExitSuccess else ExitFailure 3)
                                    else case drifts of
                                      [] -> do
                                        TIO.hPutStrLn stderr ("Generated contracts in " <> T.pack outDir <> " are up to date.")
                                        hFlush stderr
                                        pure ExitSuccess
                                      _ -> do
                                        TIO.hPutStrLn stderr "Generated contract drift detected:"
                                        for_ drifts $ \d ->
                                          TIO.hPutStrLn stderr ("  - " <> T.pack d.driftFile <> " (" <> d.driftReason <> ")")
                                        TIO.hPutStrLn stderr "Run `haskavel contract:generate` to regenerate."
                                        hFlush stderr
                                        pure (ExitFailure 3)
                                else do
                                  written <- writeGeneratedFiles outDir genFiles
                                  let writtenSorted = sort (map (T.pack . normalise) written)
                                  if opts.optJson
                                    then
                                      writeCanonicalJson
                                        ( Aeson.object
                                            [ "checkOnly" .= False
                                            , "driftedFiles" .= ([] :: [Text])
                                            , "files" .= writtenSorted
                                            , "schemaVersion" .= schemaVersion
                                            , "upToDate" .= True
                                            ]
                                        )
                                    else do
                                      TIO.hPutStrLn stderr ("Generated " <> T.pack (show (length written)) <> " contract files:")
                                      for_ written (TIO.hPutStrLn stderr . ("  - " <>) . T.pack)
                                      hFlush stderr
                                  pure ExitSuccess

renderPageRegistryError :: PageRegistryError -> Text
renderPageRegistryError err =
  case err of
    EmptyPageComponentName ->
      "Empty Inertia page component name"
    DuplicatePageComponent comp existing incoming ->
      "Duplicate Inertia page component '"
        <> comp
        <> "' (existing contract: "
        <> existing
        <> ", incoming contract: "
        <> incoming
        <> ")"

renderEmitError :: ContractEmitError -> Text
renderEmitError (ConflictingDeclDefinition name d1 d2) =
  "Conflicting contract declarations for '"
    <> name
    <> "': "
    <> T.pack (show d1)
    <> " vs "
    <> T.pack (show d2)

renderManualFixtureError :: ManualFixtureError -> Text
renderManualFixtureError err =
  case err of
    MissingManualFixture name fp ->
      "Missing golden fixture for manual override '" <> name <> "': " <> T.pack fp
    EmptyGoldenSamples name fp ->
      "Manual override '" <> name <> "' (" <> T.pack fp <> ") has empty goldenSamples"
    InvalidFixtureJson name fp msg ->
      "Invalid JSON in manual fixture for '" <> name <> "' (" <> T.pack fp <> "): " <> T.pack msg
    ManualDecodeFailed name fp msg ->
      "Manual decoder failed for '" <> name <> "' (" <> T.pack fp <> "): " <> T.pack msg
    ManualRoundTripMismatch name fp expected actual ->
      "Manual round-trip mismatch for '"
        <> name
        <> "' ("
        <> T.pack fp
        <> "): expected "
        <> T.pack (show expected)
        <> ", got "
        <> T.pack (show actual)
    UnregisteredManualDecl name fp ->
      "Manual override '" <> name <> "' (" <> T.pack fp <> ") is not registered in manualContracts"
