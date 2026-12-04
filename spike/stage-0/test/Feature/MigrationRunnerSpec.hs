module Feature.MigrationRunnerSpec (spec, withMigrationFiles, migrationCli, jsonField) where

import Application (devReload, devShutdown)
import BootStore (ReloadMode (..), ReloadOutcome (..))
import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket_, throwIO)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..), eitherDecodeStrict, toJSON)
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Char8 qualified as BS8
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.PostgreSQL.Simple qualified as PG
import Framework.Data.Migrations (MigrationConfig (..), MigrationError (..), MigrationRunReport (..), fingerprint, runPendingMigrations, withMigrationConnection)
import Framework.Data.SchemaCheck (modelEntityDefs, modelWitness)
import System.Directory (copyFile, findExecutable, listDirectory, removeFile)
import System.Environment (getEnvironment, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeExtension)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcess)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldMatchList, shouldNotBe, shouldReturn, shouldSatisfy)
import TestSupport.Postgres (withEmptyTestSchema)

withMigrationFiles :: Int -> (MigrationConfig -> IO a) -> IO a
withMigrationFiles count test = withEmptyTestSchema $ \cfg _ ->
  withSystemTempDirectory "spike-migrations" $ \folder -> do
    copyCanonical (take count) cfg.migrationsDir folder
    test cfg { migrationsDir = folder }

copyCanonical :: ([FilePath] -> [FilePath]) -> FilePath -> FilePath -> IO ()
copyCanonical select source destination = do
  files <- sort . filter ((== ".sql") . takeExtension) <$> listDirectory source
  forM_ (select files) $ \file -> copyFile (source </> file) (destination </> file)

migrationCli :: MigrationConfig -> String -> IO (ExitCode, Value)
migrationCli cfg command = do
  found <- findExecutable "spike-migrate"
  executable <- maybe (takeWhile (/= '\n') <$> readProcess "cabal" ["list-bin", "exe:spike-migrate"] "") pure found
  envVars <- getEnvironment
  let scoped = ("DATABASE_URL", BS8.unpack cfg.databaseUrl) : filter ((/= "DATABASE_URL") . fst) envVars
      args = [command, "--schema", T.unpack cfg.targetSchema, "--migrations-dir", cfg.migrationsDir, "--json"]
  (code, stdout, err) <-
    readCreateProcessWithExitCode (proc executable args) { env = Just scoped } ""
  payload <- case eitherDecodeStrict (TE.encodeUtf8 (T.pack stdout)) of
    Right value -> pure value
    Left parserError -> fail (parserError <> "\nstdout: " <> stdout <> "\nstderr: " <> err)
  pure (code, payload)

jsonField :: Key -> Value -> Value
jsonField key (Object value) = fromMaybe Null (KM.lookup key value)
jsonField _ _ = Null

runOk :: MigrationConfig -> IO MigrationRunReport
runOk cfg = runPendingMigrations cfg >>= either throwIO pure

sql :: MigrationConfig -> PG.Query -> IO ()
sql cfg stmt = withMigrationConnection cfg $ \conn -> void (PG.execute_ conn stmt)

assertError :: MigrationConfig -> String -> Int -> Text -> Expectation
assertError cfg cmd code name = do
  (exit, body) <- migrationCli cfg cmd
  exit `shouldBe` ExitFailure code
  jsonField "error" body `shouldBe` String name

spec :: Spec
spec = describe "Feature.MigrationRunner" $ do
  it "M-01: applies canonical migrations in lexical order and builds a valid concurrent index" $
    withMigrationFiles 4 $ \cfg -> do
      report <- runOk cfg
      report.appliedFiles `shouldBe`
        [ "0001_create_accounts_and_posts.sql"
        , "0002_create_job_queue.sql"
        , "0003_add_post_subtitle_and_editor_fk.sql"
        , "0004_posts_published_idx_concurrent.sql"
        ]
      withMigrationConnection cfg $ \conn -> do
        rows <- PG.query_ conn "SELECT version, transactional, state, length(checksum_sha256), execution_ms >= 0 FROM schema_migrations ORDER BY version"
          :: IO [(Text, Bool, Text, Int, Bool)]
        rows `shouldBe`
          [("0001",True,"applied",64,True),("0002",True,"applied",64,True),("0003",True,"applied",64,True),("0004",False,"applied",64,True)]
        PG.query_ conn "SELECT indisvalid FROM pg_index WHERE indexrelid = 'idx_post_record_published_at'::regclass"
          `shouldReturn` [PG.Only True]

  it "M-02: leaves applied history, timestamps, and fingerprint unchanged on rerun" $
    withMigrationFiles 4 $ \cfg -> do
      _ <- runOk cfg
      before <- migrationCli cfg "status"
      ran <- runOk cfg
      ran.appliedFiles `shouldBe` []
      migrationCli cfg "status" `shouldReturn` before

  it "M-03: reports modified checksums before executing any pending SQL" $
    withMigrationFiles 4 $ \cfg -> do
      _ <- runOk cfg
      appendFile (cfg.migrationsDir </> "0002_create_job_queue.sql") "\n-- Changed after deployment\n"
      writeFile (cfg.migrationsDir </> "0005_canary.sql") "CREATE TABLE skipped (id int);"
      (code, body) <- migrationCli cfg "migrate"
      code `shouldBe` ExitFailure 2
      jsonField "error" body `shouldBe` String "MigrationChecksumMismatch"
      let details = jsonField "details" body
      jsonField "filename" details `shouldBe` String "0002_create_job_queue.sql"
      jsonField "expectedSha256" details `shouldNotBe` jsonField "actualSha256" details
      withMigrationConnection cfg $ \conn ->
        PG.query_ conn "SELECT to_regclass('skipped') IS NULL" `shouldReturn` [PG.Only True]

  it "M-04: reports an applied file missing from the migration directory" $
    withMigrationFiles 4 $ \cfg -> do
      _ <- runOk cfg
      removeFile (cfg.migrationsDir </> "0002_create_job_queue.sql")
      assertError cfg "status" 2 "MissingAppliedMigrationFile"

  it "M-05: serializes two physical CLI processes and releases the advisory lock" $
    withMigrationFiles 4 $ \cfg -> do
      writeFile (cfg.migrationsDir </> "0005_sleep.sql") "SELECT pg_sleep(0.25);"
      ((aCode, a), (bCode, b)) <- concurrently (migrationCli cfg "migrate") (migrationCli cfg "migrate")
      (aCode, bCode, map (jsonField "details") [a, b]) `shouldBe` (ExitSuccess, ExitSuccess, [Null, Null])
      [jsonField "appliedCount" a, jsonField "appliedCount" b] `shouldMatchList` map toJSON ([0,5] :: [Int])
      max (jsonField "lockWaitMs" a) (jsonField "lockWaitMs" b) `shouldSatisfy` (>= toJSON (100 :: Int))
      withMigrationConnection cfg $ \conn ->
        PG.query conn "SELECT count(*)::integer FROM pg_locks WHERE locktype='advisory' AND classid=1819436652 AND objid::bigint = (hashtext(?)::bigint & 4294967295)" (PG.Only cfg.targetSchema)
          `shouldReturn` [PG.Only (0 :: Int)]

  it "bounds the advisory lock wait when another session holds the lock" $
    withMigrationFiles 4 $ \cfg ->
      withMigrationConnection cfg $ \holder -> do
        PG.query holder "SELECT pg_try_advisory_lock(1819436652, hashtext(?))" (PG.Only cfg.targetSchema)
          `shouldReturn` [PG.Only True]
        runPendingMigrations cfg { lockTimeoutMs = 40 } `shouldReturn` Left (AdvisoryLockTimeout 40)

  it "M-06: rolls back transactional DDL and its history row on failure" $
    withMigrationFiles 4 $ \cfg -> do
      _ <- runOk cfg
      writeFile (cfg.migrationsDir </> "0005_rollback.sql")
        "CREATE TABLE rollback_canary (id int); ALTER TABLE rollback_canary DROP COLUMN missing;"
      assertError cfg "migrate" 3 "MigrationSqlError"
      withMigrationConnection cfg $ \conn -> do
        PG.query_ conn "SELECT to_regclass('rollback_canary') IS NULL" `shouldReturn` [PG.Only True]
        PG.query_ conn "SELECT NOT EXISTS (SELECT 1 FROM schema_migrations WHERE version = '0005')" `shouldReturn` [PG.Only True]

  it "M-07: preserves dirty state and reports an invalid concurrent index until operator cleanup" $
    withMigrationFiles 3 $ \cfg -> do
      let lastCanonical = cfg.migrationsDir </> "0004_posts_published_idx_concurrent.sql"
      writeFile lastCanonical "CREATE INDEX CONCURRENTLY wrong_tx ON post_record(id);"
      (wrongTx, diagnostic) <- migrationCli cfg "migrate"
      wrongTx `shouldBe` ExitFailure 3
      jsonField "sqlState" (jsonField "details" diagnostic) `shouldBe` String "25001"
      copyCanonical (drop 3) "database/migrations" cfg.migrationsDir
      _ <- runOk cfg
      let dirty = cfg.migrationsDir </> "0005_dirty.sql"
      writeFile dirty $ unlines
        [ "-- migrate:no-transaction"
        , "CREATE TABLE dirty_canary (id int);"
        , "-- migrate:statement"
        , "INSERT INTO dirty_canary VALUES (1), (1);"
        , "-- migrate:statement"
        , "CREATE UNIQUE INDEX CONCURRENTLY dirty_index ON dirty_canary(id);"
        ]
      (code, payload) <- migrationCli cfg "migrate"
      code `shouldBe` ExitFailure 3
      let details = jsonField "details" payload
      jsonField "invalidIndexes" details `shouldBe` toJSON (["dirty_index"] :: [Text])
      assertError cfg "migrate" 3 "DirtyNonTransactionalMigration"
      assertError cfg "status" 3 "DirtyNonTransactionalMigration"
      sql cfg "DROP TABLE dirty_canary; DELETE FROM schema_migrations WHERE version='0005' AND state='failed_dirty';"
      removeFile dirty
      assertClean <- runOk cfg
      assertClean.appliedFiles `shouldBe` []

  it "M-08: emits versioned JSON and changes the fingerprint when history and model metadata change" $
    withMigrationFiles 2 $ \cfg -> do
      (startCode, start) <- migrationCli cfg "status"
      startCode `shouldBe` ExitSuccess
      jsonField "schemaVersion" start `shouldBe` toJSON (1 :: Int)
      jsonField "appliedCount" (jsonField "summary" start) `shouldBe` toJSON (0 :: Int)
      _ <- runOk cfg
      (_, first) <- migrationCli cfg "status"
      copyCanonical (take 1 . drop 2) "database/migrations" cfg.migrationsDir
      _ <- runOk cfg
      (_, second) <- migrationCli cfg "status"
      copyCanonical (drop 3) "database/migrations" cfg.migrationsDir
      _ <- runOk cfg
      (lastCode, lastStatus) <- migrationCli cfg "status"
      lastCode `shouldBe` ExitSuccess
      let statusFingerprint = jsonField "schemaFingerprint"
      statusFingerprint start `shouldNotBe` statusFingerprint first
      statusFingerprint first `shouldNotBe` statusFingerprint second
      statusFingerprint second `shouldNotBe` statusFingerprint lastStatus
      fingerprint (modelWitness modelEntityDefs) [] `shouldNotBe` fingerprint (modelWitness (take 1 modelEntityDefs)) []

  it "rebuilds the development pool when SQL migration history changes" $
    withEmptyTestSchema $ \cfg scoped -> do
      previous <- lookupEnv "DATABASE_URL"
      bracket_ (setEnv "DATABASE_URL" (BS8.unpack scoped)) (maybe (unsetEnv "DATABASE_URL") (setEnv "DATABASE_URL") previous) $
        bracket_ devShutdown devShutdown $ do
          initial <- devReload
          _ <- runOk cfg
          migrated <- devReload
          migrated.outcomeMode `shouldBe` DrainedRebuild
          migrated.outcomePoolRevision `shouldBe` initial.outcomePoolRevision + 1
          migrated.outcomeSchemaFingerprint `shouldNotBe` initial.outcomeSchemaFingerprint
