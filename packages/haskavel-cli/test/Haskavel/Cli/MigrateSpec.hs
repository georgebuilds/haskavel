module Haskavel.Cli.MigrateSpec (spec) where

import Data.Text qualified as T
import Haskavel.Cli.Migrate (
  MigrateCliConfig (..),
  findMigrationWithSlug,
  isValidMigrationSlug,
  migrationCommands,
  migrationErrorCode,
  migrationErrorExitCode,
  nextMigrationFilename,
 )
import Haskavel.Data.Migrations (MigrationError (..), MigrationOrigin (..), SqlErrorLocation (..))
import Haskavel.Extension (CliCommand (..))
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

unusedConfig :: MigrateCliConfig
unusedConfig =
  MigrateCliConfig
    { loadMigrationConfig = fail "the configuration loader is not used by this spec"
    , appEntityDefs = []
    , extraFrameworkTables = []
    , defaultMigrationsDir = "database/migrations"
    }

sampleLocation :: SqlErrorLocation
sampleLocation =
  SqlErrorLocation
    { sqlState = "23505"
    , message = "duplicate key"
    , detail = Nothing
    , hint = Nothing
    , statementPosition = Nothing
    , lineNumber = Nothing
    , columnNumber = Nothing
    , statementIndex = 1
    , statementExcerpt = Nothing
    }

spec :: Spec
spec = describe "Haskavel.Cli.Migrate" $ do
  it "registers migrate, migrate:status, migrate:check-drift, and migrate:draft" $
    map (.cmdName) (migrationCommands unusedConfig)
      `shouldBe` ["migrate", "migrate:status", "migrate:check-drift", "migrate:draft"]

  it "maps every MigrationError constructor to the documented exit code" $ do
    let origin = OriginDirectory "database/migrations"
        sqlErr = MigrationSqlError "0005_x.sql" sampleLocation
        cases =
          [ (InvalidMigrationConfig "bad", ExitFailure 1)
          , (InvalidMigrationFilename "x.sql" origin, ExitFailure 1)
          , (DuplicateMigrationVersion "0001" "0001_a.sql" origin "0001_b.sql" origin, ExitFailure 1)
          , (MissingAppliedMigrationFile "0002" "0002_b.sql", ExitFailure 2)
          , (MigrationChecksumMismatch "0002_b.sql" "a" "b", ExitFailure 2)
          , (MigrationOutOfOrder "0003_c.sql" "0004", ExitFailure 2)
          , (DirtyNonTransactionalMigration "0005_x.sql" [] [] Nothing, ExitFailure 2)
          , (AdvisoryLockTimeout 40, ExitFailure 3)
          , (sqlErr, ExitFailure 3)
          , (DirtyNonTransactionalMigration "0005_x.sql" ["dirty_index"] [] (Just sqlErr), ExitFailure 3)
          ]
    map (migrationErrorExitCode . fst) cases `shouldBe` map snd cases
    migrationErrorCode (AdvisoryLockTimeout 40) `shouldBe` "AdvisoryLockTimeout"

  it "accepts only ^[a-z0-9_]+$ slugs" $ do
    isValidMigrationSlug "add_post_tags_2" `shouldBe` True
    isValidMigrationSlug "" `shouldBe` False
    isValidMigrationSlug "Add-Tags" `shouldBe` False
    isValidMigrationSlug "add tags" `shouldBe` False

  it "chooses the next sequential filename, starting at 0001" $
    withSystemTempDirectory "migrate-spec" $ \dir -> do
      first <- nextMigrationFilename dir "create_things" False
      takeFileName first `shouldBe` "0001_create_things.sql"
      mapM_
        (\name -> writeFile (dir </> name) "SELECT 1;\n")
        ["0001_a.sql", "0002_b.sql", "0004_d.sql", "README.md", "notes.sql"]
      next <- nextMigrationFilename dir "add_post_subtitle" False
      takeFileName next `shouldBe` "0005_add_post_subtitle.sql"
      stamped <- nextMigrationFilename dir "add_post_subtitle" True
      let stampName = takeFileName stamped
      takeWhile (/= '_') stampName `shouldSatisfy` (\v -> length v == 14 && all (`elem` ['0' .. '9']) v)
      found <- findMigrationWithSlug dir "d"
      fmap takeFileName found `shouldBe` Just "0004_d.sql"
      missing <- findMigrationWithSlug dir "add_post_subtitle"
      missing `shouldBe` Nothing

  it "switches to timestamps after existing timestamp files and sorts past the newest one" $
    withSystemTempDirectory "migrate-spec" $ \dir -> do
      writeFile (dir </> "0001_a.sql") "SELECT 1;\n"
      writeFile (dir </> "99991231235959_far_future.sql") "SELECT 1;\n"
      next <- nextMigrationFilename dir "after_future" False
      takeFileName next `shouldBe` "99991231235960_after_future.sql"
      T.length (T.pack (takeWhile (/= '_') (takeFileName next))) `shouldBe` 14
