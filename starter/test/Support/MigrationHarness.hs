{- | Shared helpers for the PostgreSQL migration and schema-drift probes
(Feature.MigrationRunnerSpec and Feature.SchemaDriftSpec).

The helpers spawn the real @starter-cli@ and @haskavel@ executables (placed on PATH by
the test suite's build-tool-depends), copy the canonical starter migrations into
disposable directories so probes can tamper with files safely, and run raw SQL inside the
isolated schema created by 'Haskavel.Test.Database.withEmptyTestSchema'.
-}
module Support.MigrationHarness (
  -- * Process execution
  CliResult (..),
  runStarterCli,
  runStarterCliIn,
  runHaskavelDelegated,
  runProcessCapture,
  stdoutJson,

  -- * JSON helpers
  jsonAt,
  jsonText,
  jsonInt,
  jsonArray,

  -- * Migration fixtures
  starterMigrationsDir,
  snapshotFixturePath,
  canonicalMigrationFiles,
  copyStarterMigrations,
  withMigrationsCopy,
  withMigrationsDir,
  withDirConfig,
  schemaArgs,

  -- * SQL helpers
  execSql,
  queryScalarBool,
  queryScalarInt,
  tableExists,
  advisoryLockCount,
) where

import Control.Concurrent.Async (concurrently)
import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types (Query (..))
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationSource (..),
  withMigrationConnection,
 )
import System.Directory (
  copyFile,
  doesDirectoryExist,
  findExecutable,
  getCurrentDirectory,
  makeAbsolute,
 )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
  CreateProcess (..),
  StdStream (..),
  createProcess,
  proc,
  waitForProcess,
 )

-- | Captured result of one physical CLI process.
data CliResult = CliResult
  { exitCode :: !ExitCode
  , stdoutBytes :: !ByteString
  , stderrBytes :: !ByteString
  }
  deriving stock (Show)

{- | Spawns a process with environment overrides, capturing stdout and stderr concurrently
so neither pipe can fill up and block the child.
-}
runProcessCapture :: FilePath -> [String] -> [(String, String)] -> Maybe FilePath -> IO CliResult
runProcessCapture bin args overrides mCwd = do
  baseEnv <- getEnvironment
  let dropped = ["HASKAVEL_ENV_FILE"] <> map fst overrides
      env' = overrides <> [kv | kv@(k, _) <- baseEnv, k `notElem` dropped]
  (_, mOut, mErr, ph) <-
    createProcess
      (proc bin args)
        { env = Just env'
        , cwd = mCwd
        , std_in = NoStream
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  case (mOut, mErr) of
    (Just hOut, Just hErr) -> do
      (out, err) <- concurrently (BS.hGetContents hOut) (BS.hGetContents hErr)
      rc <- waitForProcess ph
      pure CliResult {exitCode = rc, stdoutBytes = out, stderrBytes = err}
    _ -> fail ("Could not capture process pipes for " <> bin)

requireExecutable :: String -> IO FilePath
requireExecutable name = do
  found <- findExecutable name
  case found of
    Just path -> pure path
    Nothing ->
      fail
        ( "Executable "
            <> name
            <> " is not on PATH; run the suite through cabal test so build-tool-depends provides it."
        )

databaseEnv :: MigrationConfig -> [(String, String)]
databaseEnv cfg = [("DATABASE_URL", T.unpack (TE.decodeUtf8Lenient (exposeDatabaseUrl cfg.databaseUrl)))]

-- | Runs @starter-cli@ from the current directory with DATABASE_URL bound to the test database.
runStarterCli :: MigrationConfig -> [String] -> IO CliResult
runStarterCli cfg args = do
  here <- getCurrentDirectory
  runStarterCliIn here cfg args

runStarterCliIn :: FilePath -> MigrationConfig -> [String] -> IO CliResult
runStarterCliIn dir cfg args = do
  bin <- requireExecutable "starter-cli"
  runProcessCapture bin args (databaseEnv cfg) (Just dir)

{- | Runs the top-level @haskavel@ binary with @--project@ pointing at the starter, using a
stub @cabal@ on PATH whose @build@ succeeds and whose @list-bin@ prints the real
@starter-cli@ path. This exercises haskavel project discovery and verbatim exit-code
delegation without invoking a nested Cabal build inside the test suite.
-}
runHaskavelDelegated :: MigrationConfig -> [String] -> IO CliResult
runHaskavelDelegated cfg args = do
  haskavelExe <- requireExecutable "haskavel"
  starterCli <- requireExecutable "starter-cli" >>= makeAbsolute
  projectDir <- getCurrentDirectory
  withSystemTempDirectory "haskavel-cabal-stub" $ \stubDir -> do
    let stub = stubDir </> "cabal"
    writeFile
      stub
      ( unlines
          [ "#!/bin/sh"
          , "case \"$1\" in"
          , "  build) exit 0 ;;"
          , "  list-bin) echo \"$STARTER_CLI_BIN\" ;;"
          , "  *) echo \"unexpected cabal invocation: $*\" >&2; exit 1 ;;"
          , "esac"
          ]
      )
    _ <- runProcessCapture "chmod" ["+x", stub] [] Nothing
    baseEnv <- getEnvironment
    let path = stubDir <> maybe "" (":" <>) (lookup "PATH" baseEnv)
    runProcessCapture
      haskavelExe
      (["--project", projectDir] <> args)
      (databaseEnv cfg <> [("PATH", path), ("STARTER_CLI_BIN", starterCli)])
      (Just projectDir)

-- | Decodes stdout as exactly one JSON document.
stdoutJson :: CliResult -> IO Value
stdoutJson res =
  case Aeson.eitherDecodeStrict res.stdoutBytes of
    Right v -> pure v
    Left err -> fail ("stdout is not a single JSON document (" <> err <> "): " <> show res)

jsonAt :: [Text] -> Value -> Maybe Value
jsonAt [] v = Just v
jsonAt (k : rest) (Object obj) = KM.lookup (Key.fromText k) obj >>= jsonAt rest
jsonAt _ _ = Nothing

jsonText :: [Text] -> Value -> Maybe Text
jsonText path v = case jsonAt path v of
  Just (String t) -> Just t
  _ -> Nothing

jsonInt :: [Text] -> Value -> Maybe Int
jsonInt path v = case jsonAt path v of
  Just n@(Number _) -> case Aeson.fromJSON n of
    Aeson.Success i -> Just i
    Aeson.Error _ -> Nothing
  _ -> Nothing

jsonArray :: [Text] -> Value -> [Value]
jsonArray path v = case jsonAt path v of
  Just (Array arr) -> toList arr
  _ -> []

-- | Locates starter/database/migrations from either the package or the repository root.
starterMigrationsDir :: IO FilePath
starterMigrationsDir = do
  inHere <- doesDirectoryExist "database/migrations"
  makeAbsolute (if inHere then "database/migrations" else "starter/database/migrations")

snapshotFixturePath :: IO FilePath
snapshotFixturePath = do
  inHere <- doesDirectoryExist "test/Fixtures/Migrations"
  makeAbsolute
    ( if inHere
        then "test/Fixtures/Migrations/snapshot_0002.sql"
        else "starter/test/Fixtures/Migrations/snapshot_0002.sql"
    )

canonicalMigrationFiles :: [FilePath]
canonicalMigrationFiles =
  [ "0001_create_accounts_and_posts.sql"
  , "0002_create_job_queue.sql"
  , "0003_add_post_subtitle_and_editor_fk.sql"
  , "0004_posts_published_idx_concurrent.sql"
  , "0005_create_auth_sessions_and_tokens.sql"
  , "0006_add_post_slug_and_version.sql"
  , "0007_create_post_attachments.sql"
  , "0008_add_job_queue_correlation_and_lease_idx.sql"
  , "0009_create_scheduler_cache_and_rate_limits.sql"
  , "0010_create_notifications.sql"
  , "0011_create_oauth_identities.sql"
  , "0012_create_workflows.sql"
  ]

copyStarterMigrations :: [FilePath] -> FilePath -> IO ()
copyStarterMigrations names dest = do
  src <- starterMigrationsDir
  forM_ names $ \name -> copyFile (src </> name) (dest </> name)

-- | Runs an action with a disposable directory containing copies of the named migrations.
withMigrationsCopy :: [FilePath] -> (FilePath -> IO a) -> IO a
withMigrationsCopy names action =
  withSystemTempDirectory "haskavel-migrations" $ \dir -> do
    copyStarterMigrations names dir
    action dir

-- | Runs an action with an empty disposable directory.
withMigrationsDir :: (FilePath -> IO a) -> IO a
withMigrationsDir = withSystemTempDirectory "haskavel-migrations"

-- | Rebinds a test configuration to a single migrations directory.
withDirConfig :: MigrationConfig -> FilePath -> MigrationConfig
withDirConfig cfg dir =
  MigrationConfig
    { databaseUrl = cfg.databaseUrl
    , migrationSources = [MigrationDirectory dir]
    , targetSchema = cfg.targetSchema
    , lockTimeoutMs = cfg.lockTimeoutMs
    }

-- | CLI arguments that point a command at the isolated schema (and optionally a directory).
schemaArgs :: MigrationConfig -> Maybe FilePath -> [String]
schemaArgs cfg mDir =
  ["--schema", T.unpack cfg.targetSchema] <> maybe [] (\d -> ["--migrations-dir", d]) mDir

-- | Executes a (possibly multi-statement) SQL script inside the isolated schema.
execSql :: MigrationConfig -> ByteString -> IO ()
execSql cfg sqlBytes =
  withMigrationConnection cfg $ \conn -> do
    _ <- PG.execute_ conn (Query sqlBytes)
    pure ()

queryScalarBool :: MigrationConfig -> Query -> IO Bool
queryScalarBool cfg q =
  withMigrationConnection cfg $ \conn -> do
    rows <- PG.query_ conn q
    case rows of
      [PG.Only b] -> pure b
      _ -> fail ("Expected one boolean row for " <> show q)

queryScalarInt :: MigrationConfig -> Query -> IO Int
queryScalarInt cfg q =
  withMigrationConnection cfg $ \conn -> do
    rows <- PG.query_ conn q
    case rows of
      [PG.Only n] -> pure n
      _ -> fail ("Expected one integer row for " <> show q)

-- | True when the (unqualified) relation exists in the isolated schema.
tableExists :: MigrationConfig -> Text -> IO Bool
tableExists cfg name =
  withMigrationConnection cfg $ \conn -> do
    [PG.Only exists] <-
      PG.query
        conn
        "SELECT to_regclass(format('%I.%I', ?::text, ?::text)) IS NOT NULL"
        (cfg.targetSchema, name)
    pure exists

-- | Counts session advisory locks held on the migration lock key for the isolated schema.
advisoryLockCount :: MigrationConfig -> IO Int
advisoryLockCount cfg =
  withMigrationConnection cfg $ \conn -> do
    [PG.Only n] <-
      PG.query
        conn
        "SELECT count(*)::int FROM pg_locks WHERE locktype = 'advisory' AND classid = 1819436652::oid AND objsubid = 2 AND objid = ((CASE WHEN ?::text = 'public' THEN 1 ELSE hashtext(?::text) END)::bigint & 4294967295)::oid"
        (cfg.targetSchema, cfg.targetSchema)
    pure n
