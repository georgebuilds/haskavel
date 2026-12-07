module Feature.SchemaDriftSpec (spec) where

import Application (allStarterEntityDefs)
import Data.Aeson (Value)
import Data.Text (Text)
import Haskavel.Data.Migrations (MigrationConfig (..), applyMigrations)
import Haskavel.Data.SchemaCheck (
  DriftFinding (..),
  checkSchemaDrift,
  checkSchemaDriftWith,
  frameworkOwnedTables,
 )
import Haskavel.Test.Database (defaultTestDbConfig, withEmptyTestSchema)
import Support.MigrationHarness
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldContain)

withMigratedSchema :: [FilePath] -> (MigrationConfig -> IO a) -> IO a
withMigratedSchema files body = do
  testCfg <- defaultTestDbConfig
  withEmptyTestSchema testCfg $ \base _ ->
    withMigrationsCopy files $ \dir -> do
      let cfg = withDirConfig base dir
      res <- applyMigrations cfg
      either (\err -> fail ("applyMigrations failed: " <> show err)) (const (pure ())) res
      body cfg

-- | Runs @starter-cli migrate:check-drift --json@ and returns (exit code, findings as tuples).
cliDrift ::
  MigrationConfig -> IO (ExitCode, [(Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)])
cliDrift cfg = do
  res <- runStarterCli cfg (["migrate:check-drift", "--json"] <> schemaArgs cfg Nothing)
  if res.stderrBytes /= "" && res.exitCode == ExitSuccess
    then expectationFailure ("stderr must be empty on exit 0: " <> show res)
    else pure ()
  v <- stdoutJson res
  jsonInt ["schemaVersion"] v `shouldBe` Just 1
  let findings = jsonArray ["findings"] v
  jsonInt ["findingCount"] v `shouldBe` Just (length findings)
  pure (res.exitCode, map toTuple findings)
  where
    toTuple :: Value -> (Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)
    toTuple f =
      ( jsonText ["kind"] f
      , jsonText ["table"] f
      , jsonText ["column"] f
      , jsonText ["expected"] f
      , jsonText ["actual"] f
      )

kinds ::
  [(Maybe Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)] ->
  [(Maybe Text, Maybe Text, Maybe Text)]
kinds = map (\(k, t, c, _, _) -> (k, t, c))

spec :: Spec
spec = describe "Postgres Feature.SchemaDriftSpec (D-01..D-05)" $ do
  it "D-01: reports zero findings after canonical migrations while ignoring framework-owned tables" $
    withMigratedSchema canonicalMigrationFiles $ \cfg -> do
      (rc, findings) <- cliDrift cfg
      rc `shouldBe` ExitSuccess
      findings `shouldBe` []
      checkSchemaDrift cfg allStarterEntityDefs >>= (`shouldBe` [])
      frameworkOwnedTables
        `shouldBe` [ "schema_migrations"
                   , "job_queue"
                   , "job_outbox"
                   , "auth_session"
                   , "auth_token"
                   , "login_attempt"
                   , "scheduled_task_run"
                   , "app_cache_entry"
                   , "rate_limit_bucket"
                   , "notification_record"
                   , "oauth_identity"
                   , "oauth_login_attempt"
                   , "workflow_execution"
                   , "workflow_step_log"
                   , "workflow_patch_marker"
                   , "workflow_signal"
                   ]
      unignored <- checkSchemaDriftWith cfg allStarterEntityDefs []
      map (\f -> (f.kind, f.tableName)) unignored
        `shouldBe` [ ("UnmappedDatabaseTable", "app_cache_entry")
                   , ("UnmappedDatabaseTable", "auth_session")
                   , ("UnmappedDatabaseTable", "auth_token")
                   , ("UnmappedDatabaseTable", "job_queue")
                   , ("UnmappedDatabaseTable", "login_attempt")
                   , ("UnmappedDatabaseTable", "notification_record")
                   , ("UnmappedDatabaseTable", "oauth_identity")
                   , ("UnmappedDatabaseTable", "oauth_login_attempt")
                   , ("UnmappedDatabaseTable", "rate_limit_bucket")
                   , ("UnmappedDatabaseTable", "scheduled_task_run")
                   , ("UnmappedDatabaseTable", "schema_migrations")
                   , ("UnmappedDatabaseTable", "workflow_execution")
                   , ("UnmappedDatabaseTable", "workflow_patch_marker")
                   , ("UnmappedDatabaseTable", "workflow_signal")
                   , ("UnmappedDatabaseTable", "workflow_step_log")
                   ]

  it "D-02: flags an unmapped column and an unmapped table with exit 4" $
    withMigratedSchema canonicalMigrationFiles $ \cfg -> do
      execSql
        cfg
        "ALTER TABLE post_record ADD COLUMN unmapped_note TEXT; CREATE TABLE stray_table (id INT);"
      (rc, findings) <- cliDrift cfg
      rc `shouldBe` ExitFailure 4
      kinds findings
        `shouldBe` [ (Just "UnmappedDatabaseColumn", Just "post_record", Just "unmapped_note")
                   , (Just "UnmappedDatabaseTable", Just "stray_table", Nothing)
                   ]

  it "D-03: flags missing columns and the missing editor_id foreign key after only 0001..0002" $
    withMigratedSchema (take 2 canonicalMigrationFiles) $ \cfg -> do
      (rc, findings) <- cliDrift cfg
      rc `shouldBe` ExitFailure 4
      let found = kinds findings
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "account_record", Just "password_hash")]
      found
        `shouldContain` [(Just "MissingDatabaseColumn", Just "account_record", Just "email_verified_at")]
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "account_record", Just "updated_at")]
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "post_record", Just "subtitle")]
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "post_record", Just "editor_id")]
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "post_record", Just "slug")]
      found `shouldContain` [(Just "MissingDatabaseColumn", Just "post_record", Just "version")]
      found `shouldContain` [(Just "MissingUniqueConstraint", Just "post_record", Just "slug")]
      found `shouldContain` [(Just "MissingForeignKeyConstraint", Just "post_record", Just "editor_id")]
      found `shouldContain` [(Just "MissingDatabaseTable", Just "post_attachment", Nothing)]
      length findings `shouldBe` 10

  it "D-04: flags type and nullability drift on post_record.subtitle" $
    withMigratedSchema canonicalMigrationFiles $ \cfg -> do
      execSql
        cfg
        "ALTER TABLE post_record ALTER COLUMN subtitle TYPE INTEGER USING NULL, ALTER COLUMN subtitle SET NOT NULL;"
      (rc, findings) <- cliDrift cfg
      rc `shouldBe` ExitFailure 4
      findings
        `shouldBe` [
                     ( Just "ColumnTypeMismatch"
                     , Just "post_record"
                     , Just "subtitle"
                     , Just "text or varchar"
                     , Just "int4"
                     )
                   , (Just "NullabilityMismatch", Just "post_record", Just "subtitle", Just "NULL", Just "NOT NULL")
                   ]

  it "D-05: flags missing unique constraints, missing foreign keys, and ON DELETE rule mismatches" $
    withMigratedSchema canonicalMigrationFiles $ \cfg -> do
      execSql cfg "ALTER TABLE account_record DROP CONSTRAINT account_record_email_key;"
      (rcUnique, uniqueFindings) <- cliDrift cfg
      rcUnique `shouldBe` ExitFailure 4
      uniqueFindings
        `shouldBe` [ (Just "MissingUniqueConstraint", Just "account_record", Just "email", Just "UNIQUE(email)", Nothing)
                   ]
      execSql
        cfg
        "CREATE UNIQUE INDEX account_record_email_partial ON account_record (email) WHERE email <> '';"
      (rcPartial, _) <- cliDrift cfg
      rcPartial `shouldBe` ExitFailure 4
      execSql
        cfg
        "DROP INDEX account_record_email_partial; CREATE UNIQUE INDEX account_record_email_idx ON account_record (email);"
      (rcIndex, indexFindings) <- cliDrift cfg
      rcIndex `shouldBe` ExitSuccess
      indexFindings `shouldBe` []
      execSql cfg "ALTER TABLE post_record DROP CONSTRAINT post_record_editor_id_fkey;"
      (rcFk, fkFindings) <- cliDrift cfg
      rcFk `shouldBe` ExitFailure 4
      kinds fkFindings
        `shouldBe` [(Just "MissingForeignKeyConstraint", Just "post_record", Just "editor_id")]
      execSql
        cfg
        "ALTER TABLE post_record ADD CONSTRAINT post_record_editor_id_fkey FOREIGN KEY (editor_id) REFERENCES account_record(id) ON DELETE CASCADE;"
      (rcRule, ruleFindings) <- cliDrift cfg
      rcRule `shouldBe` ExitFailure 4
      ruleFindings
        `shouldBe` [
                     ( Just "ForeignKeyDeleteRuleMismatch"
                     , Just "post_record"
                     , Just "editor_id"
                     , Just "SET NULL"
                     , Just "CASCADE"
                     )
                   ]
