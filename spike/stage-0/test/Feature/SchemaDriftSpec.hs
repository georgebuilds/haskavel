module Feature.SchemaDriftSpec (spec) where

import Control.Exception (throwIO)
import Control.Monad (void)
import Data.Aeson (Value (..), toJSON)
import Data.Foldable (toList)
import Data.Text (Text)
import Database.PostgreSQL.Simple qualified as PG
import Feature.MigrationRunnerSpec (jsonField, migrationCli, withMigrationFiles)
import Framework.Data.Migrations (MigrationConfig, runPendingMigrations, withMigrationConnection)
import System.Exit (ExitCode (..))
import Test.Hspec

withMigrated :: Int -> (MigrationConfig -> IO ()) -> IO ()
withMigrated count test = withMigrationFiles count $ \cfg -> do
  runPendingMigrations cfg >>= either throwIO (const (pure ()))
  test cfg

change :: MigrationConfig -> PG.Query -> IO ()
change cfg stmt = withMigrationConnection cfg $ \conn -> void (PG.execute_ conn stmt)

checkFindings :: MigrationConfig -> [(Text, Text)] -> Expectation
checkFindings cfg expected = do
  (code, payload) <- migrationCli cfg "check-drift"
  code `shouldBe` if null expected then ExitSuccess else ExitFailure 4
  jsonField "schemaVersion" payload `shouldBe` toJSON (1 :: Int)
  case jsonField "findings" payload of
    Array findings ->
      [(jsonField "kind" finding, jsonField "column" finding) | finding <- toList findings]
        `shouldMatchList` [(String kind, String column) | (kind, column) <- expected]
    other -> expectationFailure ("Expected a findings array, got " <> show other)

spec :: Spec
spec = describe "Feature.SchemaDrift" $ do
  it "D-01: finds agreement across canonical SQL, Persistent models, and their foreign keys" $
    withMigrated 4 (`checkFindings` [])

  it "D-02: reports an unmapped database column" $
    withMigrated 4 $ \cfg -> do
      change cfg "ALTER TABLE post_record ADD COLUMN unmapped_note TEXT"
      checkFindings cfg [("UnmappedDatabaseColumn", "unmapped_note")]

  it "D-03: reports missing columns and FK when migration 0003 has not run" $
    withMigrated 2 $ \cfg ->
      checkFindings cfg
        [ ("MissingDatabaseColumn", "editor_id")
        , ("MissingDatabaseColumn", "subtitle")
        , ("MissingForeignKeyConstraint", "editor_id")
        ]

  it "D-04: reports type and nullability mismatches" $
    withMigrated 4 $ \cfg -> do
      change cfg "ALTER TABLE post_record ALTER COLUMN subtitle TYPE integer USING NULL::integer, ALTER COLUMN subtitle SET NOT NULL"
      checkFindings cfg [("ColumnTypeMismatch", "subtitle"), ("NullabilityMismatch", "subtitle")]

  it "D-05: reports missing and mismatched foreign key delete rules" $
    withMigrated 4 $ \cfg -> do
      change cfg "ALTER TABLE post_record DROP CONSTRAINT post_record_editor_id_fkey"
      checkFindings cfg [("MissingForeignKeyConstraint", "editor_id")]
      change cfg "ALTER TABLE post_record ADD CONSTRAINT post_record_editor_id_fkey FOREIGN KEY (editor_id) REFERENCES account_record(id) ON DELETE CASCADE"
      checkFindings cfg [("ForeignKeyDeleteRuleMismatch", "editor_id")]
