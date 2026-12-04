module Main (main) where

import Config (AppConfig (..), loadConfigFromEnv)
import Control.Exception (IOException, displayException, try)
import Data.Aeson (Value, encode, object, toJSON, (.=))
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.PostgreSQL.Simple qualified as PG
import Framework.Data.Migrations (MigrationConfig (..), MigrationError (..), defaultMigrationConfig)
import Framework.Data.Migrations qualified as Migrations
import Framework.Data.SchemaCheck (checkSchemaDrift, modelEntityDefs, modelWitness)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

data Command = Migrate | Status | CheckDrift

main :: IO ()
main = do
  args <- getArgs
  let json = "--json" `elem` args
  case args of
    ["--help"] -> putStrLn usage
    cmd:flags -> do
      result <- try @IOException $ do
        app <- loadConfigFromEnv
        case (parseCommand cmd, parseOptions (defaultMigrationConfig app.databaseUrl) flags) of
          (Just command, Right cfg) -> runCommand command cfg
          (_, Left err) -> pure (Left err)
          _ -> pure (Left (InvalidMigrationConfig (T.pack usage)))
      case result of
        Left err -> reportError json (InvalidMigrationConfig (T.pack (displayException err)))
        Right (Left err) -> reportError json err
        Right (Right (code, payload, userText)) -> do
          if json then printJson payload else putStrLn userText
          exitWith code
    [] -> reportError False (InvalidMigrationConfig (T.pack usage))

usage :: String
usage = "Usage: spike-migrate (migrate | status | check-drift) [--schema NAME] [--migrations-dir PATH] [--lock-timeout-ms MS] [--json]"

parseCommand :: String -> Maybe Command
parseCommand "migrate" = Just Migrate
parseCommand "status" = Just Status
parseCommand "migrate:status" = Just Status
parseCommand "check-drift" = Just CheckDrift
parseCommand _ = Nothing

parseOptions :: MigrationConfig -> [String] -> Either MigrationError MigrationConfig
parseOptions cfg [] = Right cfg
parseOptions cfg ("--json":rest) = parseOptions cfg rest
parseOptions cfg ("--schema":name:rest) = parseOptions cfg { targetSchema = T.pack name } rest
parseOptions cfg ("--migrations-dir":path:rest) = parseOptions cfg { migrationsDir = path } rest
parseOptions cfg ("--lock-timeout-ms":raw:rest)
  | Just ms <- readMaybe raw, ms > 0 = parseOptions cfg { lockTimeoutMs = ms } rest
parseOptions _ _ = Left (InvalidMigrationConfig (T.pack usage))

runCommand :: Command -> MigrationConfig -> IO (Either MigrationError (ExitCode, Value, String))
runCommand command cfg = do
  attempted <- try @PG.SqlError $ case command of
    Migrate -> do
      result <- Migrations.runPendingMigrations cfg
      pure $ fmap (\report ->
        ( ExitSuccess
        , toJSON report
        , if null report.appliedFiles
            then "All migrations are up to date."
            else unlines ("Applied migrations":report.appliedFiles)
        )) result
    Status -> do
      result <- Migrations.inspectMigrationStatus cfg (modelWitness modelEntityDefs)
      pure (fmap (\report -> (ExitSuccess, report, LBS.unpack (encode report))) result)
    CheckDrift -> do
      result <- try @MigrationError (checkSchemaDrift cfg modelEntityDefs)
      pure $ fmap (\findings ->
        ( if null findings then ExitSuccess else ExitFailure 4
        , object ["schemaVersion" .= (1 :: Int), "databaseSchema" .= cfg.targetSchema, "findings" .= findings]
        , if null findings then "The PostgreSQL schema matches the Persistent models." else unlines (map show findings)
        )) result
  pure (either (Left . InvalidMigrationConfig . TE.decodeUtf8Lenient . PG.sqlErrorMsg) id attempted)

printJson :: Value -> IO ()
printJson = LBS.putStrLn . encode

reportError :: Bool -> MigrationError -> IO a
reportError json err = do
  let (code, name, details) = errorDetails err
  if json
    then printJson (object ["schemaVersion" .= (1 :: Int), "error" .= name, "details" .= details])
    else hPutStrLn stderr (show err)
  exitWith (ExitFailure code)

errorDetails :: MigrationError -> (Int, T.Text, Value)
errorDetails err = case err of
  InvalidMigrationConfig message -> (1, "InvalidMigrationConfig", object ["message" .= message])
  InvalidMigrationFilename file -> (1, "InvalidMigrationFilename", object ["filename" .= file])
  DuplicateMigrationVersion version first second ->
    (1, "DuplicateMigrationVersion", object ["version" .= version, "files" .= [first, second]])
  MissingAppliedMigrationFile version file ->
    (2, "MissingAppliedMigrationFile", object ["version" .= version, "filename" .= file])
  MigrationChecksumMismatch file expected actual ->
    (2, "MigrationChecksumMismatch", object ["filename" .= file, "expectedSha256" .= expected, "actualSha256" .= actual])
  MigrationOutOfOrder file appliedVersion ->
    (2, "MigrationOutOfOrder", object ["filename" .= file, "lastAppliedVersion" .= appliedVersion])
  AdvisoryLockTimeout ms -> (3, "AdvisoryLockTimeout", object ["timeoutMs" .= ms])
  MigrationSqlError file sqlstate message ->
    (3, "MigrationSqlError", object ["filename" .= file, "sqlState" .= TE.decodeUtf8Lenient sqlstate, "message" .= message])
  DirtyNonTransactionalMigration file indexes cleanup cause ->
    (3, "DirtyNonTransactionalMigration", object
      [ "filename" .= file
      , "invalidIndexes" .= indexes
      , "recoveryInstructions" .= ("Inspect the failed file and undo any partial changes before clearing its history marker. Coordinate recovery with other deployers." :: T.Text)
      , "recoverySql" .= cleanup
      , "cause" .= fmap (\nested -> let (_, tag, body) = errorDetails nested in object ["error" .= tag, "details" .= body]) cause
      ])
