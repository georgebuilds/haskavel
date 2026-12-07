{- | Reusable migration command builders for any Haskavel application.

This module does not depend on @starter/@. An application binds its configuration loader,
its 'EntityDef' list, and its default migrations directory once in a 'MigrateCliConfig' and
registers 'migrationCommands' in its CLI command registry.

Every command follows the same output contract:

* With @--json@, stdout receives exactly one canonical (lexicographically sorted,
  LF-terminated) JSON document containing @\"schemaVersion\": 1@, including structured
  error envelopes on non-zero exits. stderr stays empty on exit 0.
* Without @--json@, reports go to stdout and human-readable errors go to stderr.

Exit codes:

* @0@: success (or, for @migrate:check-drift@, zero drift findings).
* @1@: invalid flags, invalid configuration, connection failure, invalid filename,
  duplicate migration version, invalid draft slug, or an existing draft target file.
* @2@: integrity failures (checksum mismatch, missing applied file, out-of-order version,
  or a pre-existing @failed_dirty@ marker).
* @3@: advisory lock timeout, SQL failure, or a live nontransactional failure that left a
  @failed_dirty@ marker.
* @4@: @migrate:check-drift@ found one or more drift findings.
-}
module Haskavel.Cli.Migrate (
  -- * Configuration
  MigrateCliConfig (..),

  -- * Command builders
  migrateCommand,
  migrateStatusCommand,
  migrateCheckDriftCommand,
  migrateDraftCommand,
  migrationCommands,

  -- * Shared helpers
  nextMigrationFilename,
  findMigrationWithSlug,
  isValidMigrationSlug,
  migrationErrorExitCode,
  migrationErrorCode,
  migrationErrorDetails,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (when)
import Data.Aeson (Value (..), object, (.=))
import Data.Char (isDigit)
import Data.List (sort)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Database.Persist (EntityDef)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Config.Secret (
  DbDialect (..),
  detectDatabaseDialect,
  isMemorySqliteTarget,
  sqliteFilePathFromUrl,
 )
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  MigrationOrigin (..),
  MigrationRunReport (..),
  MigrationSource (..),
  MigrationStatusItem (..),
  MigrationStatusReport (..),
  MigrationStatusSummary (..),
  SqlErrorLocation (..),
  applyMigrations,
  migrationStatus,
  validateMigrationFilename,
 )
import Haskavel.Data.SchemaCheck (
  DraftSqlReport (..),
  DraftSqlWarning (..),
  DriftFinding (..),
  checkSchemaDriftWith,
  frameworkOwnedTables,
  generateDraftSqlWith,
  modelWitness,
 )
import Haskavel.Data.Sqlite (classifySqliteQueryError)
import Haskavel.Extension (CliCommand (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (normalise, (</>))
import System.IO (hFlush, stderr, stdout)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | Application binding for the migration command builders.
data MigrateCliConfig = MigrateCliConfig
  { loadMigrationConfig :: !(IO MigrationConfig)
  -- ^ Loads the base configuration (database URL, sources, schema, lock timeout).
  , appEntityDefs :: ![EntityDef]
  -- ^ Persistent models verified by @migrate:check-drift@ and drafted by @migrate:draft@.
  , extraFrameworkTables :: ![Text]
  -- ^ Additional tables ignored by drift checks, appended to 'frameworkOwnedTables'.
  , defaultMigrationsDir :: !FilePath
  {- ^ The application migrations directory. @--migrations-dir@ replaces this source,
  and @migrate:draft --write@ writes new files here unless @--migrations-dir@ is given.
  -}
  }

migrationCommands :: MigrateCliConfig -> [CliCommand]
migrationCommands cfg =
  [ migrateCommand cfg
  , migrateStatusCommand cfg
  , migrateCheckDriftCommand cfg
  , migrateDraftCommand cfg
  ]

-- ---------------------------------------------------------------------------
-- Flag parsing

data Flag
  = FlagSchema
  | FlagMigrationsDir
  | FlagLockTimeout
  | FlagJson
  | FlagName
  | FlagWrite
  | FlagTimestamp
  deriving stock (Eq, Show)

data MigrateOpts = MigrateOpts
  { optSchema :: !(Maybe Text)
  , optMigrationsDir :: !(Maybe FilePath)
  , optLockTimeoutMs :: !(Maybe Int)
  , optJson :: !Bool
  , optName :: !(Maybe Text)
  , optWrite :: !Bool
  , optTimestamp :: !Bool
  , optHelp :: !Bool
  }

emptyOpts :: MigrateOpts
emptyOpts =
  MigrateOpts
    { optSchema = Nothing
    , optMigrationsDir = Nothing
    , optLockTimeoutMs = Nothing
    , optJson = False
    , optName = Nothing
    , optWrite = False
    , optTimestamp = False
    , optHelp = False
    }

flagSpelling :: Flag -> Text
flagSpelling flag = case flag of
  FlagSchema -> "--schema"
  FlagMigrationsDir -> "--migrations-dir"
  FlagLockTimeout -> "--lock-timeout-ms"
  FlagJson -> "--json"
  FlagName -> "--name"
  FlagWrite -> "--write"
  FlagTimestamp -> "--timestamp"

valueFlags :: [Flag]
valueFlags = [FlagSchema, FlagMigrationsDir, FlagLockTimeout, FlagName]

parseOpts :: Text -> [Flag] -> [Text] -> Either Text MigrateOpts
parseOpts cmd allowed = go emptyOpts
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {optHelp = True} rest
      | Just (flag, mInline) <- lookupFlag arg =
          if flag `notElem` allowed
            then Left ("Unsupported flag for " <> cmd <> ": " <> flagSpelling flag)
            else
              if flag `elem` valueFlags
                then case (mInline, rest) of
                  (Just v, _) -> setValue opts flag v >>= (`go` rest)
                  (Nothing, v : rest')
                    | not ("--" `T.isPrefixOf` v) -> setValue opts flag v >>= (`go` rest')
                  _ -> Left ("Missing value for " <> flagSpelling flag)
                else case mInline of
                  Just _ -> Left ("Flag " <> flagSpelling flag <> " does not take a value")
                  Nothing -> go (setSwitch opts flag) rest
      | otherwise = Left ("Unknown flag or argument for " <> cmd <> ": " <> arg)

    lookupFlag arg =
      let (name, inline) = T.breakOn "=" arg
          mInline = if T.null inline then Nothing else Just (T.drop 1 inline)
       in case [f | f <- allFlags, flagSpelling f == name] of
            (f : _) -> Just (f, mInline)
            [] -> Nothing

    allFlags = [FlagSchema, FlagMigrationsDir, FlagLockTimeout, FlagJson, FlagName, FlagWrite, FlagTimestamp]

    setSwitch opts flag = case flag of
      FlagJson -> opts {optJson = True}
      FlagWrite -> opts {optWrite = True}
      FlagTimestamp -> opts {optTimestamp = True}
      _ -> opts

    setValue opts flag raw =
      let v = T.strip raw
       in if T.null v
            then Left ("Missing value for " <> flagSpelling flag)
            else case flag of
              FlagSchema -> Right opts {optSchema = Just v}
              FlagMigrationsDir -> Right opts {optMigrationsDir = Just (T.unpack v)}
              FlagLockTimeout -> case readMaybe (T.unpack v) of
                Just n | n > 0 -> Right opts {optLockTimeoutMs = Just n}
                _ -> Left ("--lock-timeout-ms expects a positive integer, got: " <> v)
              FlagName ->
                if isValidMigrationSlug v
                  then Right opts {optName = Just v}
                  else Left ("--name must match ^[a-z0-9_]+$, got: " <> v)
              _ -> Right opts

-- | True when the slug matches @^[a-z0-9_]+$@.
isValidMigrationSlug :: Text -> Bool
isValidMigrationSlug slug =
  not (T.null slug) && T.all (\c -> (c >= 'a' && c <= 'z') || isDigit c || c == '_') slug

-- ---------------------------------------------------------------------------
-- Shared command plumbing

data CommandSpec = CommandSpec
  { specName :: !Text
  , specSummary :: !Text
  , specUsage :: !Text
  , specFlags :: ![Flag]
  }

buildCommand :: CommandSpec -> (MigrateOpts -> IO ExitCode) -> CliCommand
buildCommand spec runner =
  CliCommand
    { cmdName = spec.specName
    , cmdSummary = spec.specSummary
    , cmdRun = \args -> do
        let wantsJson = "--json" `elem` args
        case parseOpts spec.specName spec.specFlags args of
          Left err -> do
            if wantsJson
              then
                writeCliJsonError
                  "InvalidArguments"
                  (object ["message" .= err, "usage" .= spec.specUsage])
              else do
                TIO.hPutStrLn stderr err
                TIO.hPutStrLn stderr ("Usage: " <> spec.specUsage)
                hFlush stderr
            pure (ExitFailure 1)
          Right opts
            | opts.optHelp -> do
                TIO.putStrLn ("Usage: " <> spec.specUsage)
                hFlush stdout
                pure ExitSuccess
            | otherwise -> guarded opts.optJson (runner opts)
    }

{- | Runs a command body, mapping escaped exceptions to the exit-code contract:
'MigrationError' uses 'migrationErrorExitCode', PostgreSQL query failures exit 3, and any
other unexpected exception exits 1.
-}
guarded :: Bool -> IO ExitCode -> IO ExitCode
guarded asJson body = do
  res <- try @SomeException body
  case res of
    Right rc -> pure rc
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (rc :: ExitCode) <- fromException ex -> throwIO rc
      | Just (migErr :: MigrationError) <- fromException ex -> reportMigrationError asJson migErr
      | Just (sqlErr :: PG.SqlError) <- fromException ex -> do
          let details =
                object
                  [ "message" .= TE.decodeUtf8Lenient sqlErr.sqlErrorMsg
                  , "sqlState" .= TE.decodeUtf8Lenient sqlErr.sqlState
                  ]
          reportError asJson "DatabaseQueryError" details (ExitFailure 3) $
            "PostgreSQL query failed ("
              <> TE.decodeUtf8Lenient sqlErr.sqlState
              <> "): "
              <> TE.decodeUtf8Lenient sqlErr.sqlErrorMsg
      | Just (sqCode, sqMsg) <- classifySqliteQueryError ex -> do
          let details =
                object
                  [ "message" .= sqMsg
                  , "sqlState" .= sqCode
                  ]
          reportError asJson "DatabaseQueryError" details (ExitFailure 3) $
            "SQLite query failed (" <> sqCode <> "): " <> sqMsg
      | otherwise -> do
          let msg = T.pack (show ex)
          reportError asJson "UnexpectedError" (object ["message" .= msg]) (ExitFailure 1) msg

reportError :: Bool -> Text -> Value -> ExitCode -> Text -> IO ExitCode
reportError asJson code details rc humanMsg = do
  if asJson
    then writeCliJsonError code details
    else do
      TIO.hPutStrLn stderr humanMsg
      hFlush stderr
  pure rc

reportMigrationError :: Bool -> MigrationError -> IO ExitCode
reportMigrationError asJson err =
  reportError
    asJson
    (migrationErrorCode err)
    (migrationErrorDetails err)
    (migrationErrorExitCode err)
    (renderMigrationError err)

-- | Exit code contract for each 'MigrationError' constructor.
migrationErrorExitCode :: MigrationError -> ExitCode
migrationErrorExitCode err = case err of
  InvalidMigrationConfig {} -> ExitFailure 1
  InvalidMigrationFilename {} -> ExitFailure 1
  DuplicateMigrationVersion {} -> ExitFailure 1
  MissingSqliteMigrationCompanion {} -> ExitFailure 1
  OrphanSqliteMigration {} -> ExitFailure 1
  MissingAppliedMigrationFile {} -> ExitFailure 2
  MigrationChecksumMismatch {} -> ExitFailure 2
  MigrationOutOfOrder {} -> ExitFailure 2
  AdvisoryLockTimeout {} -> ExitFailure 3
  MigrationSqlError {} -> ExitFailure 3
  DirtyNonTransactionalMigration _ _ _ Nothing -> ExitFailure 2
  DirtyNonTransactionalMigration _ _ _ (Just _) -> ExitFailure 3

-- | Stable machine-readable error tag used in the JSON envelope @error@ field.
migrationErrorCode :: MigrationError -> Text
migrationErrorCode err = case err of
  InvalidMigrationConfig {} -> "InvalidMigrationConfig"
  InvalidMigrationFilename {} -> "InvalidMigrationFilename"
  DuplicateMigrationVersion {} -> "DuplicateMigrationVersion"
  MissingSqliteMigrationCompanion {} -> "MissingSqliteMigrationCompanion"
  OrphanSqliteMigration {} -> "OrphanSqliteMigration"
  MissingAppliedMigrationFile {} -> "MissingAppliedMigrationFile"
  MigrationChecksumMismatch {} -> "MigrationChecksumMismatch"
  MigrationOutOfOrder {} -> "MigrationOutOfOrder"
  AdvisoryLockTimeout {} -> "AdvisoryLockTimeout"
  MigrationSqlError {} -> "MigrationSqlError"
  DirtyNonTransactionalMigration {} -> "DirtyNonTransactionalMigration"

renderOrigin :: MigrationOrigin -> Text
renderOrigin (OriginDirectory dir) = "directory:" <> T.pack dir
renderOrigin (OriginEmbedded label) = "embedded:" <> label

-- | Structured JSON @details@ object for each 'MigrationError' constructor.
migrationErrorDetails :: MigrationError -> Value
migrationErrorDetails err = case err of
  InvalidMigrationConfig msg -> object ["message" .= msg]
  InvalidMigrationFilename fname origin ->
    object
      [ "filename" .= fname
      , "origin" .= renderOrigin origin
      , "message"
          .= ("Migration filenames must match ^[0-9]{4}_[a-z0-9_]+\\.sql$ or ^[0-9]{14}_[a-z0-9_]+\\.sql$" :: Text)
      ]
  DuplicateMigrationVersion ver f1 o1 f2 o2 ->
    object
      [ "version" .= ver
      , "first" .= object ["filename" .= f1, "origin" .= renderOrigin o1]
      , "second" .= object ["filename" .= f2, "origin" .= renderOrigin o2]
      ]
  MissingAppliedMigrationFile ver fname ->
    object ["version" .= ver, "filename" .= fname]
  MigrationChecksumMismatch fname expected actual ->
    object
      [ "filename" .= fname
      , "expectedChecksumSha256" .= expected
      , "actualChecksumSha256" .= actual
      ]
  MigrationOutOfOrder fname lastVersion ->
    object ["filename" .= fname, "lastAppliedVersion" .= lastVersion]
  AdvisoryLockTimeout ms -> object ["lockTimeoutMs" .= ms]
  MigrationSqlError fname loc -> object ["filename" .= fname, "location" .= loc]
  DirtyNonTransactionalMigration fname invalid recovery cause ->
    object
      [ "filename" .= fname
      , "invalidIndexes" .= invalid
      , "recoverySql" .= recovery
      , "cause" .= fmap causeValue cause
      ]
  MissingSqliteMigrationCompanion fname expectedPath ->
    object
      [ "filename" .= fname
      , "expectedCompanionPath" .= expectedPath
      ]
  OrphanSqliteMigration ver fname ->
    object
      [ "version" .= ver
      , "filename" .= fname
      ]
  where
    causeValue c = object ["error" .= migrationErrorCode c, "details" .= migrationErrorDetails c]

renderMigrationError :: MigrationError -> Text
renderMigrationError err = case err of
  InvalidMigrationConfig msg -> "Invalid migration configuration: " <> msg
  InvalidMigrationFilename fname origin ->
    "Invalid migration filename "
      <> fname
      <> " ("
      <> renderOrigin origin
      <> "). Expected ^[0-9]{4}_[a-z0-9_]+\\.sql$ or ^[0-9]{14}_[a-z0-9_]+\\.sql$."
  DuplicateMigrationVersion ver f1 o1 f2 o2 ->
    "Duplicate migration version "
      <> ver
      <> ": "
      <> f1
      <> " ("
      <> renderOrigin o1
      <> ") and "
      <> f2
      <> " ("
      <> renderOrigin o2
      <> "). No SQL was executed."
  MissingAppliedMigrationFile ver fname ->
    "Applied migration " <> fname <> " (version " <> ver <> ") is missing from every migration source."
  MigrationChecksumMismatch fname expected actual ->
    "Checksum mismatch for applied migration "
      <> fname
      <> ": recorded "
      <> expected
      <> ", on disk "
      <> actual
      <> ". Applied migrations must not be edited."
  MigrationOutOfOrder fname lastVersion ->
    "Pending migration " <> fname <> " sorts before the last applied version " <> lastVersion <> "."
  AdvisoryLockTimeout ms ->
    "Timed out after " <> T.pack (show ms) <> " ms waiting for the migration advisory lock."
  MigrationSqlError fname loc ->
    let position = case (loc.lineNumber, loc.columnNumber) of
          (Just ln, Just col) -> ":" <> T.pack (show ln) <> ":" <> T.pack (show col)
          _ -> ""
        excerpt = maybe "" (\e -> "\n" <> indent e) loc.statementExcerpt
        extra =
          maybe "" ("\nDETAIL: " <>) loc.detail
            <> maybe "" ("\nHINT: " <>) loc.hint
     in fname
          <> position
          <> ": SQL error "
          <> loc.sqlState
          <> " in statement block "
          <> T.pack (show loc.statementIndex)
          <> ": "
          <> loc.message
          <> extra
          <> excerpt
          <> "\nThe transaction was rolled back unless the file is marked -- migrate:no-transaction."
  DirtyNonTransactionalMigration fname invalid recovery cause ->
    T.intercalate "\n" $
      [ maybe
          ("Migration " <> fname <> " is marked failed_dirty from an earlier nontransactional failure.")
          ( \c ->
              "Nontransactional migration "
                <> fname
                <> " failed and is now marked failed_dirty.\n"
                <> renderMigrationError c
          )
          cause
      ]
        <> ["Invalid indexes: " <> T.intercalate ", " invalid | not (null invalid)]
        <> ["Review and run the recovery SQL before migrating again:"]
        <> map ("  " <>) recovery
  MissingSqliteMigrationCompanion fname expectedPath ->
    "Missing SQLite companion migration for "
      <> fname
      <> ". Author "
      <> expectedPath
      <> " (or add '-- migrate:dialect=portable' to the first two lines if the SQL is ANSI-portable, or run 'haskavel migrate:draft --write' on SQLite)."
  OrphanSqliteMigration ver fname ->
    "Orphan SQLite companion migration "
      <> fname
      <> " (version "
      <> ver
      <> ") does not match any canonical PostgreSQL migration file."
  where
    indent = T.intercalate "\n" . map ("  | " <>) . T.lines

-- | Applies CLI overrides on top of the application's loaded configuration.
resolveConfig :: MigrateCliConfig -> MigrateOpts -> IO MigrationConfig
resolveConfig cli opts = do
  base <- cli.loadMigrationConfig
  let schema = fromMaybe base.targetSchema opts.optSchema
      sources = case opts.optMigrationsDir of
        Nothing -> base.migrationSources
        Just dir -> replaceAppDirectory cli.defaultMigrationsDir dir base.migrationSources
  pure
    MigrationConfig
      { databaseUrl = base.databaseUrl
      , migrationSources = sources
      , targetSchema = schema
      , lockTimeoutMs = fromMaybe base.lockTimeoutMs opts.optLockTimeoutMs
      }

{- | Replaces the application directory source with an override. When the loaded sources
do not contain the default directory, the override is prepended instead.
-}
replaceAppDirectory :: FilePath -> FilePath -> [MigrationSource] -> [MigrationSource]
replaceAppDirectory defaultDir override sources
  | any isAppDir sources = map (\s -> if isAppDir s then MigrationDirectory override else s) sources
  | otherwise = MigrationDirectory override : sources
  where
    isAppDir (MigrationDirectory d) = normalise d == normalise defaultDir
    isAppDir (MigrationEmbedded _) = False

-- ---------------------------------------------------------------------------
-- migrate

migrateCommand :: MigrateCliConfig -> CliCommand
migrateCommand cli =
  buildCommand
    CommandSpec
      { specName = "migrate"
      , specSummary = "Apply pending reviewed SQL migrations under an advisory lock"
      , specUsage = "migrate [--schema NAME] [--migrations-dir PATH] [--lock-timeout-ms N] [--json]"
      , specFlags = [FlagSchema, FlagMigrationsDir, FlagLockTimeout, FlagJson]
      }
    $ \opts -> do
      cfg <- resolveConfig cli opts
      mSqliteTarget <-
        case detectDatabaseDialect cfg.databaseUrl of
          DbSqlite ->
            case sqliteFilePathFromUrl cfg.databaseUrl of
              Just target | not (isMemorySqliteTarget target) -> do
                existed <- doesFileExist (T.unpack target)
                pure (if existed then Nothing else Just target)
              _ -> pure Nothing
          DbPostgres -> pure Nothing
      result <- applyMigrations cfg
      case result of
        Left err -> reportMigrationError opts.optJson err
        Right report -> do
          when (not opts.optJson) $
            case mSqliteTarget of
              Just createdPath -> do
                nowExists <- doesFileExist (T.unpack createdPath)
                when nowExists $ do
                  TIO.hPutStrLn stderr ("Created SQLite database file: " <> createdPath)
                  hFlush stderr
              Nothing -> pure ()
          if opts.optJson
            then writeCanonicalJson report
            else do
              case report.appliedFiles of
                [] -> TIO.putStrLn ("Nothing to migrate. Schema \"" <> report.databaseSchema <> "\" is up to date.")
                files -> do
                  TIO.putStrLn
                    ( "Applied "
                        <> T.pack (show (length files))
                        <> " migration(s) to schema \""
                        <> report.databaseSchema
                        <> "\" (lock wait "
                        <> T.pack (show report.lockWaitMs)
                        <> " ms):"
                    )
                  mapM_ (TIO.putStrLn . ("  " <>)) files
              hFlush stdout
          pure ExitSuccess

-- ---------------------------------------------------------------------------
-- migrate:status

migrateStatusCommand :: MigrateCliConfig -> CliCommand
migrateStatusCommand cli =
  buildCommand
    CommandSpec
      { specName = "migrate:status"
      , specSummary = "Report applied, pending, and dirty migrations with the schema fingerprint"
      , specUsage = "migrate:status [--schema NAME] [--migrations-dir PATH] [--json]"
      , specFlags = [FlagSchema, FlagMigrationsDir, FlagJson]
      }
    $ \opts -> do
      cfg <- resolveConfig cli opts
      result <- migrationStatus cfg (modelWitness cli.appEntityDefs)
      case result of
        Left err -> reportMigrationError opts.optJson err
        Right report -> do
          if opts.optJson
            then writeCanonicalJson report
            else do
              TIO.putStrLn ("Schema: " <> report.databaseSchema)
              TIO.putStrLn ("Sources: " <> T.intercalate ", " report.migrationSources)
              TIO.putStrLn ("Fingerprint: " <> report.schemaFingerprint)
              let s = report.summary
              TIO.putStrLn
                ( "Applied: "
                    <> T.pack (show s.appliedCount)
                    <> ", pending: "
                    <> T.pack (show s.pendingCount)
                    <> ", dirty: "
                    <> T.pack (show s.dirtyCount)
                )
              mapM_
                ( \item ->
                    TIO.putStrLn ("  [" <> T.justifyLeft 12 ' ' item.status <> "] " <> item.filename)
                )
                report.migrations
              hFlush stdout
          pure ExitSuccess

-- ---------------------------------------------------------------------------
-- migrate:check-drift

migrateCheckDriftCommand :: MigrateCliConfig -> CliCommand
migrateCheckDriftCommand cli =
  buildCommand
    CommandSpec
      { specName = "migrate:check-drift"
      , specSummary = "Verify the live database catalog against Persistent models"
      , specUsage = "migrate:check-drift [--schema NAME] [--json]"
      , specFlags = [FlagSchema, FlagJson]
      }
    $ \opts -> do
      cfg <- resolveConfig cli opts
      findings <-
        checkSchemaDriftWith cfg cli.appEntityDefs (frameworkOwnedTables <> cli.extraFrameworkTables)
      if opts.optJson
        then
          writeCanonicalJson
            ( object
                [ "databaseSchema" .= cfg.targetSchema
                , "findingCount" .= length findings
                , "findings" .= findings
                , "schemaVersion" .= schemaVersion
                ]
            )
        else do
          case findings of
            [] ->
              TIO.putStrLn
                ("Schema \"" <> cfg.targetSchema <> "\" matches all Persistent models (0 drift findings).")
            _ -> do
              TIO.putStrLn
                ( "Schema \""
                    <> cfg.targetSchema
                    <> "\" has "
                    <> T.pack (show (length findings))
                    <> " drift finding(s):"
                )
              mapM_ (TIO.putStrLn . ("  " <>) . renderFinding) findings
          hFlush stdout
      pure (if null findings then ExitSuccess else ExitFailure 4)

renderFinding :: DriftFinding -> Text
renderFinding f =
  f.kind
    <> " "
    <> f.tableName
    <> maybe "" ("." <>) f.columnName
    <> maybe "" (" expected " <>) f.expected
    <> maybe "" (" actual " <>) f.actual

-- ---------------------------------------------------------------------------
-- migrate:draft

migrateDraftCommand :: MigrateCliConfig -> CliCommand
migrateDraftCommand cli =
  buildCommand
    CommandSpec
      { specName = "migrate:draft"
      , specSummary = "Draft reviewed SQL from Persistent models without executing DDL"
      , specUsage =
          "migrate:draft [--name SLUG] [--write] [--timestamp] [--schema NAME] [--migrations-dir PATH] [--json]"
      , specFlags = [FlagName, FlagWrite, FlagTimestamp, FlagSchema, FlagMigrationsDir, FlagJson]
      }
    $ \opts -> do
      cfg <- resolveConfig cli opts
      report <-
        generateDraftSqlWith cfg cli.appEntityDefs (frameworkOwnedTables <> cli.extraFrameworkTables)
      let defaultWriteDir =
            case detectDatabaseDialect cfg.databaseUrl of
              DbPostgres -> cli.defaultMigrationsDir
              DbSqlite -> cli.defaultMigrationsDir </> "sqlite"
          targetDir = fromMaybe defaultWriteDir opts.optMigrationsDir
          slug = fromMaybe report.suggestedSlug opts.optName
      writeResult <-
        if opts.optWrite && report.hasChanges
          then writeDraft targetDir slug opts.optTimestamp report.draftSql
          else pure (Right Nothing)
      case writeResult of
        Left (path, reason) ->
          reportError
            opts.optJson
            "MigrationFileExists"
            (object ["path" .= T.pack path, "message" .= reason])
            (ExitFailure 1)
            (reason <> " (" <> T.pack path <> ")")
        Right mWritten -> do
          if opts.optJson
            then
              writeCanonicalJson
                ( object
                    [ "databaseSchema" .= report.databaseSchema
                    , "draftSql" .= report.draftSql
                    , "hasChanges" .= report.hasChanges
                    , "schemaVersion" .= schemaVersion
                    , "statementsCount" .= report.statementsCount
                    , "suggestedSlug" .= report.suggestedSlug
                    , "warnings" .= report.warnings
                    , "writtenPath" .= fmap T.pack mWritten
                    ]
                )
            else do
              TIO.putStr report.draftSql
              mapM_
                ( \w ->
                    TIO.putStrLn
                      ( "-- warning: "
                          <> w.warnKind
                          <> " "
                          <> w.warnTable
                          <> maybe "" ("." <>) w.warnColumn
                          <> ": "
                          <> w.warnDetail
                      )
                )
                report.warnings
              case mWritten of
                Just path -> TIO.putStrLn ("-- Draft written to " <> T.pack path <> ". Review it before running migrate.")
                Nothing
                  | opts.optWrite ->
                      TIO.putStrLn "-- Nothing was written because the schema already matches the models."
                  | otherwise -> pure ()
              hFlush stdout
          pure ExitSuccess

{- | Writes a new draft migration file. Refuses (with the offending path and a reason)
when a migration with the same slug already exists in the directory or when the chosen
path already exists, so an existing file is not overwritten.
-}
writeDraft :: FilePath -> Text -> Bool -> Text -> IO (Either (FilePath, Text) (Maybe FilePath))
writeDraft dir slug useTimestamp contents = do
  existingSlug <- findMigrationWithSlug dir slug
  case existingSlug of
    Just path ->
      pure (Left (path, "A migration named " <> slug <> " already exists; choose a different --name"))
    Nothing -> do
      path <- nextMigrationFilename dir slug useTimestamp
      exists <- doesFileExist path
      if exists
        then pure (Left (path, "Refusing to overwrite an existing migration file"))
        else do
          createDirectoryIfMissing True dir
          TIO.writeFile path contents
          pure (Right (Just path))

-- | Lists validated migration filenames (with their versions) in a directory.
listMigrationFiles :: FilePath -> IO [(Text, Text)]
listMigrationFiles dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- listDirectory dir
      pure
        ( sort
            [ (ver, name)
            | entry <- entries
            , let name = T.pack entry
            , Right ver <- [validateMigrationFilename name]
            ]
        )

-- | Returns the path of an existing migration in the directory whose slug equals the argument.
findMigrationWithSlug :: FilePath -> Text -> IO (Maybe FilePath)
findMigrationWithSlug dir slug = do
  files <- listMigrationFiles dir
  pure $ case [name | (ver, name) <- files, T.drop (T.length ver + 1) name == slug <> ".sql"] of
    (name : _) -> Just (dir </> T.unpack name)
    [] -> Nothing

{- | Chooses the next migration path in a directory for a slug.

When @useTimestamp@ is False and the directory does not contain any 14-digit timestamp
migrations, the result is the next 4-digit sequential name (@%04d_\<slug\>.sql@, starting at
@0001@). Otherwise (or once @9999@ is exhausted) it formats the current UTC time as
@YYYYMMDDHHMMSS_\<slug\>.sql@, bumped past the newest existing timestamp version so the new
file always sorts last.
-}
nextMigrationFilename :: FilePath -> Text -> Bool -> IO FilePath
nextMigrationFilename dir slug useTimestamp = do
  files <- listMigrationFiles dir
  let versions = map fst files
      sequential = mapMaybe (\v -> if T.length v == 4 then readMaybe @Int (T.unpack v) else Nothing) versions
      timestamps = mapMaybe (\v -> if T.length v == 14 then readMaybe @Integer (T.unpack v) else Nothing) versions
      nextSeq = maybe 1 (+ 1) (maximumMaybe sequential)
  if not useTimestamp && null timestamps && nextSeq <= 9999
    then pure (dir </> (printf "%04d" nextSeq <> "_" <> T.unpack slug <> ".sql"))
    else do
      now <- getCurrentTime
      let stamp = read @Integer (formatTime defaultTimeLocale "%Y%m%d%H%M%S" now)
          chosen = maybe stamp (\newest -> max stamp (newest + 1)) (maximumMaybe timestamps)
      pure (dir </> (show chosen <> "_" <> T.unpack slug <> ".sql"))
  where
    maximumMaybe :: Ord a => [a] -> Maybe a
    maximumMaybe [] = Nothing
    maximumMaybe xs = Just (maximum xs)
