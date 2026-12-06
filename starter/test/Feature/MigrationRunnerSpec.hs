module Feature.MigrationRunnerSpec (spec) where

import Application (allStarterEntityDefs)
import Control.Concurrent.Async (concurrently)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, void)
import Data.Aeson (Value (..))
import Data.ByteString qualified as BS
import Data.Char (isDigit, isHexDigit, isLower)
import Data.List (sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types (Query (..))
import Haskavel.Cli.Migrate (migrationErrorExitCode)
import Haskavel.Config.Secret (exposeDatabaseUrl)
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  MigrationRunReport (..),
  MigrationSource (..),
  MigrationStatusReport (..),
  MigrationStatusSummary (..),
  SqlErrorLocation (..),
  applyMigrations,
  migrationStatus,
  readSchemaFingerprint,
  withExtensionMigrations,
  withMigrationConnection,
 )
import Haskavel.Data.SchemaCheck (inspectCatalogSnapshot, modelWitness)
import Haskavel.Extension (Extension (..), composeExtensions, emptyExtension)
import Haskavel.Test.Database (defaultTestDbConfig, withEmptyTestSchema)
import Support.MigrationHarness
import System.Directory (doesFileExist, listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldContain, shouldSatisfy)

-- | Runs a probe body against a fresh, empty, isolated PostgreSQL schema.
withFreshSchema :: (MigrationConfig -> IO a) -> IO a
withFreshSchema body = do
  cfg <- defaultTestDbConfig
  withEmptyTestSchema cfg (\migCfg _ -> body migCfg)

applyOrFail :: MigrationConfig -> IO MigrationRunReport
applyOrFail cfg = do
  res <- applyMigrations cfg
  case res of
    Right report -> pure report
    Left err -> fail ("applyMigrations failed: " <> show err)

statusOrFail :: MigrationConfig -> IO MigrationStatusReport
statusOrFail cfg = do
  res <- migrationStatus cfg (modelWitness allStarterEntityDefs)
  case res of
    Right report -> pure report
    Left err -> fail ("migrationStatus failed: " <> show err)

isSha256Hex :: Text -> Bool
isSha256Hex t = T.length t == 64 && T.all (\c -> isDigit c || (isHexDigit c && isLower c)) t

expectExit :: ExitCode -> CliResult -> IO ()
expectExit expected res =
  if res.exitCode == expected
    then pure ()
    else expectationFailure ("Expected " <> show expected <> " but got " <> show res)

expectErrorJson :: ExitCode -> Text -> CliResult -> IO Value
expectErrorJson expected code res = do
  expectExit expected res
  v <- stdoutJson res
  jsonInt ["schemaVersion"] v `shouldBe` Just 1
  jsonText ["error"] v `shouldBe` Just code
  pure v

historyRows :: MigrationConfig -> IO [(Text, Text, Text, Bool, Text, Maybe Int)]
historyRows cfg =
  withMigrationConnection cfg $ \conn ->
    PG.query_
      conn
      "SELECT version, origin, checksum_sha256, transactional, state, execution_ms::int FROM schema_migrations ORDER BY version"

spec :: Spec
spec = describe "Postgres Feature.MigrationRunnerSpec (M-01..M-11)" $ do
  it "M-01: applies 0001..0009 on a fresh schema with SHA-256 history and a valid concurrent index" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      report <- applyOrFail cfg
      report.appliedFiles `shouldBe` map T.pack canonicalMigrationFiles
      report.databaseSchema `shouldBe` base.targetSchema
      rows <- historyRows cfg
      map (\(v, _, _, _, _, _) -> v) rows
        `shouldBe` ["0001", "0002", "0003", "0004", "0005", "0006", "0007", "0008", "0009"]
      forM_ rows $ \(v, origin, checksum, transactional, state, execMs) -> do
        checksum `shouldSatisfy` isSha256Hex
        origin `shouldBe` ("directory:" <> T.pack dir)
        state `shouldBe` "applied"
        execMs `shouldSatisfy` maybe False (>= 0)
        transactional `shouldBe` (v /= "0004")
      valid <-
        queryScalarBool
          cfg
          "SELECT ix.indisvalid FROM pg_index ix JOIN pg_class i ON i.oid = ix.indexrelid JOIN pg_namespace n ON n.oid = i.relnamespace WHERE n.nspname = current_schema() AND i.relname = 'idx_post_record_published_at'"
      valid `shouldBe` True

  it "M-02: reruns idempotently with byte-identical migrate:status JSON and schemaFingerprint" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      void (applyOrFail cfg)
      before <- runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess before
      second <- applyOrFail cfg
      second.appliedFiles `shouldBe` []
      rerun <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess rerun
      rerunJson <- stdoutJson rerun
      jsonInt ["appliedCount"] rerunJson `shouldBe` Just 0
      after <- runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess after
      after.stdoutBytes `shouldBe` before.stdoutBytes
      fpBefore <- jsonText ["schemaFingerprint"] <$> stdoutJson before
      fpAfter <- jsonText ["schemaFingerprint"] <$> stdoutJson after
      fpAfter `shouldBe` fpBefore
      fpBefore `shouldSatisfy` maybe False ("sha256:" `T.isPrefixOf`)

  it "M-03: rejects a tampered applied checksum with exit 2 before the pending canary runs" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      void (applyOrFail cfg)
      BS.appendFile (dir </> "0002_create_job_queue.sql") "\n-- tampered after apply\n"
      BS.writeFile (dir </> "0010_canary.sql") "CREATE TABLE skipped (id BIGINT PRIMARY KEY);\n"
      res <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      v <- expectErrorJson (ExitFailure 2) "MigrationChecksumMismatch" res
      jsonText ["details", "filename"] v `shouldBe` Just "0002_create_job_queue.sql"
      let expected = fromMaybe "" (jsonText ["details", "expectedChecksumSha256"] v)
          actual = fromMaybe "" (jsonText ["details", "actualChecksumSha256"] v)
      expected `shouldSatisfy` isSha256Hex
      actual `shouldSatisfy` isSha256Hex
      expected `shouldSatisfy` (/= actual)
      res.stderrBytes `shouldBe` ""
      tableExists cfg "skipped" >>= (`shouldBe` False)

  it "M-04: rejects a missing applied file with exit 2 for migrate:status and migrate" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      void (applyOrFail cfg)
      removeFile (dir </> "0002_create_job_queue.sql")
      statusRes <- runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
      sv <- expectErrorJson (ExitFailure 2) "MissingAppliedMigrationFile" statusRes
      jsonText ["details", "version"] sv `shouldBe` Just "0002"
      jsonText ["details", "filename"] sv `shouldBe` Just "0002_create_job_queue.sql"
      migrateRes <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      void (expectErrorJson (ExitFailure 2) "MissingAppliedMigrationFile" migrateRes)

  it "M-05: serializes two racing starter-cli migrate processes and times out an occupied lock" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      BS.writeFile (dir </> "0010_sleep.sql") "SELECT pg_sleep(0.25);\n"
      let args = ["migrate", "--json"] <> schemaArgs cfg (Just dir)
      (resA, resB) <- concurrently (runStarterCli cfg args) (runStarterCli cfg args)
      expectExit ExitSuccess resA
      expectExit ExitSuccess resB
      resA.stderrBytes `shouldBe` ""
      resB.stderrBytes `shouldBe` ""
      jsonA <- stdoutJson resA
      jsonB <- stdoutJson resB
      sort [jsonInt ["appliedCount"] jsonA, jsonInt ["appliedCount"] jsonB] `shouldBe` [Just 0, Just 10]
      let waits = [fromMaybe 0 (jsonInt ["lockWaitMs"] j) | j <- [jsonA, jsonB]]
      maximum waits `shouldSatisfy` (>= 100)
      advisoryLockCount cfg >>= (`shouldBe` 0)
      let holdLock conn =
            void
              ( PG.query
                  conn
                  "SELECT pg_advisory_lock(1819436652::int4, CASE WHEN ?::text = 'public' THEN 1 ELSE hashtext(?::text) END)"
                  (cfg.targetSchema, cfg.targetSchema) ::
                  IO [PG.Only ()]
              )
      bracket (PG.connectPostgreSQL (exposeDatabaseUrl cfg.databaseUrl)) PG.close $ \holder -> do
        holdLock holder
        timedOut <-
          applyMigrations
            MigrationConfig
              { databaseUrl = cfg.databaseUrl
              , migrationSources = cfg.migrationSources
              , targetSchema = cfg.targetSchema
              , lockTimeoutMs = 40
              }
        case timedOut of
          Left err -> err `shouldBe` AdvisoryLockTimeout 40
          Right r -> expectationFailure ("Expected AdvisoryLockTimeout 40, got " <> show r)
        cliTimeout <-
          runStarterCli cfg (["migrate", "--json", "--lock-timeout-ms", "40"] <> schemaArgs cfg (Just dir))
        tv <- expectErrorJson (ExitFailure 3) "AdvisoryLockTimeout" cliTimeout
        jsonInt ["details", "lockTimeoutMs"] tv `shouldBe` Just 40
      advisoryLockCount cfg >>= (`shouldBe` 0)

  it "M-06: rolls back failing transactional DDL with exact SQL line, column, and excerpt diagnostics" $
    withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
          failing =
            T.unlines
              [ "CREATE TABLE rollback_canary (id BIGINT PRIMARY KEY, label TEXT NOT NULL);"
              , "INSERT INTO rollback_canary (id, label)"
              , "  VALUES (1, 'kept only if committed');"
              , "UPDATE rollback_canary"
              , "   SET missing_column = 'boom'"
              , " WHERE id = 1;"
              ]
          expectedPosition = T.length (fst (T.breakOn "missing_column" failing)) + 1
      void (applyOrFail cfg)
      BS.writeFile (dir </> "0010_rollback.sql") (TE.encodeUtf8 failing)
      res <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      v <- expectErrorJson (ExitFailure 3) "MigrationSqlError" res
      jsonText ["details", "filename"] v `shouldBe` Just "0010_rollback.sql"
      jsonText ["details", "location", "sqlState"] v `shouldBe` Just "42703"
      jsonInt ["details", "location", "lineNumber"] v `shouldBe` Just 5
      jsonInt ["details", "location", "columnNumber"] v `shouldBe` Just 8
      jsonInt ["details", "location", "statementPosition"] v `shouldBe` Just expectedPosition
      jsonInt ["details", "location", "statementIndex"] v `shouldBe` Just 1
      let excerpt = fromMaybe "" (jsonText ["details", "location", "statementExcerpt"] v)
      T.unpack excerpt `shouldContain` "missing_column"
      tableExists cfg "rollback_canary" >>= (`shouldBe` False)
      recorded <- queryScalarInt cfg "SELECT count(*)::int FROM schema_migrations WHERE version = '0010'"
      recorded `shouldBe` 0
      inProcess <- applyMigrations cfg
      case inProcess of
        Left (MigrationSqlError fname loc) -> do
          fname `shouldBe` "0010_rollback.sql"
          loc.lineNumber `shouldBe` Just 5
          loc.columnNumber `shouldBe` Just 8
        other -> expectationFailure ("Expected MigrationSqlError, got " <> show other)

  it
    "M-07: proves 25001 in a transaction, canonical 0004, dirty recovery SQL, blocking, and clean recovery"
    $ withFreshSchema
    $ \base -> withMigrationsCopy (take 3 canonicalMigrationFiles) $ \dir -> do
      let cfg = withDirConfig base dir
          args = ["migrate", "--json"] <> schemaArgs cfg (Just dir)
      BS.writeFile
        (dir </> "0004_concurrent_in_tx.sql")
        "CREATE INDEX CONCURRENTLY idx_tx_failure ON post_record (title);\n"
      inTx <- runStarterCli cfg args
      txv <- expectErrorJson (ExitFailure 3) "MigrationSqlError" inTx
      jsonText ["details", "location", "sqlState"] txv `shouldBe` Just "25001"
      queryScalarInt cfg "SELECT count(*)::int FROM schema_migrations" >>= (`shouldBe` 3)
      removeFile (dir </> "0004_concurrent_in_tx.sql")
      copyStarterMigrations ["0004_posts_published_idx_concurrent.sql"] dir
      canonical <- runStarterCli cfg args
      expectExit ExitSuccess canonical
      cj <- stdoutJson canonical
      jsonArray ["appliedFiles"] cj `shouldBe` [String "0004_posts_published_idx_concurrent.sql"]
      execSql
        cfg
        "INSERT INTO account_record (id, email, display_name) VALUES (1, 'dup@example.test', 'Dup');\
        \INSERT INTO post_record (author_id, title, body, status_tag) VALUES (1, 'Same title', 'a', 'Draft'), (1, 'Same title', 'b', 'Draft');"
      BS.writeFile
        (dir </> "0005_dirty_unique.sql")
        "-- migrate:no-transaction\n-- migrate:statement\nCREATE UNIQUE INDEX CONCURRENTLY dirty_index ON post_record (title);\n"
      dirty <- runStarterCli cfg args
      dv <- expectErrorJson (ExitFailure 3) "DirtyNonTransactionalMigration" dirty
      jsonText ["details", "filename"] dv `shouldBe` Just "0005_dirty_unique.sql"
      jsonArray ["details", "invalidIndexes"] dv `shouldBe` [String "dirty_index"]
      let recovery = [t | String t <- jsonArray ["details", "recoverySql"] dv]
          schemaQuoted = "\"" <> cfg.targetSchema <> "\""
      recovery
        `shouldBe` [ "DROP INDEX CONCURRENTLY IF EXISTS " <> schemaQuoted <> ".\"dirty_index\";"
                   , "DELETE FROM "
                       <> schemaQuoted
                       <> ".schema_migrations WHERE version = '0005' AND state = 'failed_dirty';"
                   ]
      jsonText ["details", "cause", "error"] dv `shouldBe` Just "MigrationSqlError"
      jsonText ["details", "cause", "details", "location", "sqlState"] dv `shouldBe` Just "23505"
      jsonInt ["details", "cause", "details", "location", "statementIndex"] dv `shouldBe` Just 1
      invalid <-
        queryScalarBool
          cfg
          "SELECT NOT ix.indisvalid FROM pg_index ix JOIN pg_class i ON i.oid = ix.indexrelid JOIN pg_namespace n ON n.oid = i.relnamespace WHERE n.nspname = current_schema() AND i.relname = 'dirty_index'"
      invalid `shouldBe` True
      blocked <- runStarterCli cfg args
      bv <- expectErrorJson (ExitFailure 2) "DirtyNonTransactionalMigration" blocked
      jsonAt ["details", "cause"] bv `shouldBe` Just Null
      blockedStatus <- runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
      void (expectErrorJson (ExitFailure 2) "DirtyNonTransactionalMigration" blockedStatus)
      withMigrationConnection cfg $ \conn ->
        forM_ recovery $ \stmt -> void (PG.execute_ conn (Query (TE.encodeUtf8 stmt)))
      execSql cfg "DELETE FROM post_record WHERE body = 'b';"
      recovered <- runStarterCli cfg args
      expectExit ExitSuccess recovered
      rj <- stdoutJson recovered
      jsonArray ["appliedFiles"] rj `shouldBe` [String "0005_dirty_unique.sql"]
      nowValid <-
        queryScalarBool
          cfg
          "SELECT ix.indisvalid FROM pg_index ix JOIN pg_class i ON i.oid = ix.indexrelid JOIN pg_namespace n ON n.oid = i.relnamespace WHERE n.nspname = current_schema() AND i.relname = 'dirty_index'"
      nowValid `shouldBe` True
      st <- statusOrFail cfg
      st.summary.dirtyCount `shouldBe` 0
      st.summary.appliedCount `shouldBe` 5

  it
    "M-08: emits schemaVersion 1 JSON with empty stderr and fingerprints sensitive to history and models"
    $ withFreshSchema
    $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
          witness = modelWitness allStarterEntityDefs
      fp0 <- readSchemaFingerprint cfg witness
      fps <- forM [2, 3, 9] $ \n -> withMigrationsCopy (take n canonicalMigrationFiles) $ \partial -> do
        void (applyOrFail (withDirConfig base partial))
        readSchemaFingerprint cfg witness
      let allFps = fp0 : fps
      length (dedupe allFps) `shouldBe` 4
      otherModels <- readSchemaFingerprint cfg (modelWitness (take 1 allStarterEntityDefs))
      otherModels `shouldSatisfy` (/= last fps)
      forM_
        [ ["migrate", "--json"] <> schemaArgs cfg (Just dir)
        , ["migrate:status", "--json"] <> schemaArgs cfg (Just dir)
        , ["migrate:check-drift", "--json"] <> schemaArgs cfg Nothing
        , ["migrate:draft", "--json"] <> schemaArgs cfg (Just dir)
        ]
        $ \args -> do
          res <- runStarterCli cfg args
          expectExit ExitSuccess res
          res.stderrBytes `shouldBe` ""
          BS.last res.stdoutBytes `shouldBe` 10
          v <- stdoutJson res
          jsonInt ["schemaVersion"] v `shouldBe` Just 1
      statusJson <-
        runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir)) >>= stdoutJson
      jsonText ["schemaFingerprint"] statusJson `shouldBe` Just (TE.decodeUtf8 (last fps))
      jsonInt ["summary", "appliedCount"] statusJson `shouldBe` Just 9
      missingSchema <-
        runStarterCli cfg ["migrate:status", "--json", "--schema", "schema_that_does_not_exist"]
      void (expectErrorJson (ExitFailure 1) "InvalidMigrationConfig" missingSchema)
      missingSchema.stderrBytes `shouldBe` ""
      badFlag <- runStarterCli cfg ["migrate", "--json", "--lock-timeout-ms", "zero"]
      void (expectErrorJson (ExitFailure 1) "InvalidArguments" badFlag)

  it
    "M-09: orders MigrationDirectory and MigrationEmbedded extension sources globally and rejects duplicates"
    $ withFreshSchema
    $ \base -> withMigrationsCopy canonicalMigrationFiles $ \appDir ->
      withMigrationsDir $ \extDir -> do
        BS.writeFile
          (extDir </> "0010_create_extension_notes.sql")
          "CREATE TABLE extension_note (id BIGSERIAL PRIMARY KEY, body TEXT NOT NULL);\n"
        let embedded =
              MigrationEmbedded
                [
                  ( "20261204130000_create_audit_log.sql"
                  , "CREATE TABLE audit_log (id BIGSERIAL PRIMARY KEY, action TEXT NOT NULL);\n"
                  )
                ]
            ext = (emptyExtension "audit") {extMigrations = [MigrationDirectory extDir, embedded]}
        reg <- either (fail . show) pure (composeExtensions [ext])
        let cfg = withExtensionMigrations reg (withDirConfig base appDir)
        report <- applyOrFail cfg
        report.appliedFiles
          `shouldBe` map T.pack canonicalMigrationFiles
            <> ["0010_create_extension_notes.sql", "20261204130000_create_audit_log.sql"]
        rows <- historyRows cfg
        [(v, o) | (v, o, _, _, _, _) <- rows]
          `shouldBe` [ ("0001", "directory:" <> T.pack appDir)
                     , ("0002", "directory:" <> T.pack appDir)
                     , ("0003", "directory:" <> T.pack appDir)
                     , ("0004", "directory:" <> T.pack appDir)
                     , ("0005", "directory:" <> T.pack appDir)
                     , ("0006", "directory:" <> T.pack appDir)
                     , ("0007", "directory:" <> T.pack appDir)
                     , ("0008", "directory:" <> T.pack appDir)
                     , ("0009", "directory:" <> T.pack appDir)
                     , ("0010", "directory:" <> T.pack extDir)
                     , ("20261204130000", "embedded:source-3")
                     ]
        st <- statusOrFail cfg
        st.migrationSources
          `shouldBe` ["directory:" <> T.pack appDir, "directory:" <> T.pack extDir, "embedded:source-3"]
        withMigrationsDir $ \conflictDir -> withFreshSchema $ \fresh -> do
          BS.writeFile
            (conflictDir </> "0003_conflicting_extension.sql")
            "CREATE TABLE never_created (id INT);\n"
          let conflictExt = (emptyExtension "conflict") {extMigrations = [MigrationDirectory conflictDir]}
          conflictReg <- either (fail . show) pure (composeExtensions [conflictExt])
          let conflictCfg = withExtensionMigrations conflictReg (withDirConfig fresh appDir)
          dup <- applyMigrations conflictCfg
          case dup of
            Left err@(DuplicateMigrationVersion ver _ _ _ _) -> do
              ver `shouldBe` "0003"
              migrationErrorExitCode err `shouldBe` ExitFailure 1
            other -> expectationFailure ("Expected DuplicateMigrationVersion, got " <> show other)
          tableExists fresh "account_record" >>= (`shouldBe` False)
          tableExists fresh "schema_migrations" >>= (`shouldBe` False)
          BS.writeFile
            (conflictDir </> "0003_second_copy.sql")
            "CREATE TABLE never_created_either (id INT);\n"
          cliDup <- runStarterCli fresh (["migrate", "--json"] <> schemaArgs fresh (Just conflictDir))
          dv <- expectErrorJson (ExitFailure 1) "DuplicateMigrationVersion" cliDup
          jsonText ["details", "version"] dv `shouldBe` Just "0003"
          tableExists fresh "never_created" >>= (`shouldBe` False)

  it
    "M-10: upgrades the committed snapshot_0002.sql through 0003..0009, preserving rows with zero drift"
    $ withFreshSchema
    $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
      let cfg = withDirConfig base dir
      snapshot <- snapshotFixturePath >>= BS.readFile
      execSql cfg snapshot
      hasOrigin <-
        queryScalarBool
          cfg
          "SELECT EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema = current_schema() AND table_name = 'schema_migrations' AND column_name = 'origin')"
      hasOrigin `shouldBe` False
      statusRes <- runStarterCli cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess statusRes
      sj <- stdoutJson statusRes
      jsonInt ["summary", "appliedCount"] sj `shouldBe` Just 2
      jsonInt ["summary", "pendingCount"] sj `shouldBe` Just 7
      upgrade <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess upgrade
      uj <- stdoutJson upgrade
      jsonArray ["appliedFiles"] uj
        `shouldBe` [ String "0003_add_post_subtitle_and_editor_fk.sql"
                   , String "0004_posts_published_idx_concurrent.sql"
                   , String "0005_create_auth_sessions_and_tokens.sql"
                   , String "0006_add_post_slug_and_version.sql"
                   , String "0007_create_post_attachments.sql"
                   , String "0008_add_job_queue_correlation_and_lease_idx.sql"
                   , String "0009_create_scheduler_cache_and_rate_limits.sql"
                   ]
      rows <-
        withMigrationConnection cfg $ \conn ->
          PG.query_
            conn
            "SELECT a.email, p.title, p.subtitle FROM post_record p JOIN account_record a ON a.id = p.author_id ORDER BY p.id" ::
            IO [(Text, Text, Maybe Text)]
      rows `shouldBe` [("snapshot-author@example.test", "Snapshot post", Nothing)]
      originNow <-
        queryScalarBool
          cfg
          "SELECT EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema = current_schema() AND table_name = 'schema_migrations' AND column_name = 'origin')"
      originNow `shouldBe` True
      drift <- runStarterCli cfg (["migrate:check-drift", "--json"] <> schemaArgs cfg Nothing)
      expectExit ExitSuccess drift
      dj <- stdoutJson drift
      jsonArray ["findings"] dj `shouldBe` []

  it "M-11: drafts reviewed SQL without executing DDL, writes new files, and refuses overwrites" $
    withFreshSchema $ \base -> withMigrationsCopy (take 2 canonicalMigrationFiles) $ \dir -> do
      let cfg = withDirConfig base dir
      emptyDraft <- runStarterCli cfg (["migrate:draft", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess emptyDraft
      ej <- stdoutJson emptyDraft
      jsonAt ["hasChanges"] ej `shouldBe` Just (Bool True)
      let emptySql = fromMaybe "" (jsonText ["draftSql"] ej)
      emptySql `shouldSatisfy` ("-- DRAFT: review before committing." `T.isPrefixOf`)
      let accountIdx = T.length (fst (T.breakOn "CREATE TABLE \"account_record\"" emptySql))
          postIdx = T.length (fst (T.breakOn "CREATE TABLE \"post_record\"" emptySql))
      accountIdx `shouldSatisfy` (< T.length emptySql)
      postIdx `shouldSatisfy` (< T.length emptySql)
      accountIdx `shouldSatisfy` (< postIdx)
      tableExists cfg "account_record" >>= (`shouldBe` False)
      void (applyOrFail cfg)
      catalogBefore <- inspectCatalogSnapshot cfg
      historyBefore <- historyRows cfg
      draft <- runStarterCli cfg (["migrate:draft", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess draft
      dj <- stdoutJson draft
      let sql = fromMaybe "" (jsonText ["draftSql"] dj)
      T.unpack sql `shouldContain` "ALTER TABLE \"post_record\""
      T.unpack sql `shouldContain` "ADD COLUMN \"subtitle\" TEXT NULL"
      T.unpack sql
        `shouldContain` "ADD COLUMN \"editor_id\" BIGINT NULL REFERENCES \"account_record\"(\"id\") ON DELETE SET NULL"
      jsonInt ["statementsCount"] dj `shouldSatisfy` maybe False (>= 2)
      jsonAt ["writtenPath"] dj `shouldBe` Just Null
      let writeArgs = ["migrate:draft", "--json", "--write", "--name", "add_subtitle"] <> schemaArgs cfg (Just dir)
      written <- runStarterCli cfg writeArgs
      expectExit ExitSuccess written
      wj <- stdoutJson written
      let expectedPath = dir </> "0003_add_subtitle.sql"
      jsonText ["writtenPath"] wj `shouldBe` Just (T.pack expectedPath)
      doesFileExist expectedPath >>= (`shouldBe` True)
      contents <- BS.readFile expectedPath
      TE.decodeUtf8 contents `shouldBe` sql
      catalogAfter <- inspectCatalogSnapshot cfg
      historyAfter <- historyRows cfg
      catalogAfter `shouldBe` catalogBefore
      historyAfter `shouldBe` historyBefore
      filesBefore <- sort <$> listDirectory dir
      refused <- runStarterCli cfg writeArgs
      rv <- expectErrorJson (ExitFailure 1) "MigrationFileExists" refused
      jsonText ["details", "path"] rv `shouldBe` Just (T.pack expectedPath)
      filesAfter <- sort <$> listDirectory dir
      filesAfter `shouldBe` filesBefore
      BS.readFile expectedPath >>= (`shouldBe` contents)
      badSlug <-
        runStarterCli cfg (["migrate:draft", "--json", "--name", "Bad-Slug"] <> schemaArgs cfg (Just dir))
      void (expectErrorJson (ExitFailure 1) "InvalidArguments" badSlug)
      applied <- runStarterCli cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
      expectExit ExitSuccess applied
      drift <- runStarterCli cfg (["migrate:check-drift", "--json"] <> schemaArgs cfg Nothing)
      expectExit ExitSuccess drift

  describe "Postgres exe:haskavel migrate* delegation" $
    it "preserves exit codes 0, 1, 2, 3, and 4 verbatim with schemaVersion 1 JSON on stdout" $
      withFreshSchema $ \base -> withMigrationsCopy canonicalMigrationFiles $ \dir -> do
        let cfg = withDirConfig base dir
        ok <- runHaskavelDelegated cfg (["migrate", "--json"] <> schemaArgs cfg (Just dir))
        expectExit ExitSuccess ok
        ok.stderrBytes `shouldBe` ""
        okJson <- stdoutJson ok
        jsonInt ["schemaVersion"] okJson `shouldBe` Just 1
        jsonInt ["appliedCount"] okJson `shouldBe` Just 9
        usage <- runHaskavelDelegated cfg ["migrate", "--json", "--bogus"]
        void (expectErrorJson (ExitFailure 1) "InvalidArguments" usage)
        bracket (PG.connectPostgreSQL (exposeDatabaseUrl cfg.databaseUrl)) PG.close $ \holder -> do
          void
            ( PG.query
                holder
                "SELECT pg_advisory_lock(1819436652::int4, hashtext(?::text))"
                (PG.Only cfg.targetSchema) ::
                IO [PG.Only ()]
            )
          locked <-
            runHaskavelDelegated
              cfg
              (["migrate", "--json", "--lock-timeout-ms", "40"] <> schemaArgs cfg (Just dir))
          void (expectErrorJson (ExitFailure 3) "AdvisoryLockTimeout" locked)
        execSql cfg "CREATE TABLE stray_delegation_table (id INT);"
        drift <- runHaskavelDelegated cfg (["migrate:check-drift", "--json"] <> schemaArgs cfg Nothing)
        expectExit (ExitFailure 4) drift
        dj <- stdoutJson drift
        jsonInt ["findingCount"] dj `shouldBe` Just 1
        BS.appendFile (dir </> "0001_create_accounts_and_posts.sql") "\n-- tampered\n"
        tampered <- runHaskavelDelegated cfg (["migrate:status", "--json"] <> schemaArgs cfg (Just dir))
        void (expectErrorJson (ExitFailure 2) "MigrationChecksumMismatch" tampered)
        listed <- runHaskavelDelegated cfg ["list", "--json"]
        expectExit ExitSuccess listed
        lj <- stdoutJson listed
        let projectNames =
              [ name
              | entry <- jsonArray ["commands"] lj
              , Just name <- [jsonText ["name"] entry]
              , jsonText ["scope"] entry == Just "project"
              ]
        forM_ ["migrate", "migrate:status", "migrate:check-drift", "migrate:draft"] $ \name ->
          projectNames `shouldSatisfy` (name `elem`)
  where
    dedupe :: Eq a => [a] -> [a]
    dedupe = foldr (\x acc -> if x `elem` acc then acc else x : acc) []
