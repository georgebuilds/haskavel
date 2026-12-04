module Framework.Data.Migrations
  ( MigrationConfig (..)
  , defaultMigrationConfig
  , MigrationError (..)
  , MigrationRunReport (..)
  , discoverMigrations
  , runPendingMigrations
  , inspectMigrationStatus
  , readSchemaFingerprint
  , fingerprint
  , withMigrationConnection
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, IOException, bracket, throwIO, try)
import Control.Monad (forM, unless, void, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Int (Int64)
import Data.List (groupBy, sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Database.PostgreSQL.LibPQ qualified as PQ
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Database.PostgreSQL.Simple.Internal qualified as PGInternal
import Database.PostgreSQL.Simple.Transaction qualified as PGTx
import Database.PostgreSQL.Simple.Types (Identifier (..))
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))

data MigrationConfig = MigrationConfig
  { databaseUrl :: ByteString
  , migrationsDir :: FilePath
  , targetSchema :: Text
  , lockTimeoutMs :: Int
  }

defaultMigrationConfig :: ByteString -> MigrationConfig
defaultMigrationConfig url = MigrationConfig url "database/migrations" "public" 30000

data MigrationError
  = InvalidMigrationConfig Text
  | InvalidMigrationFilename FilePath
  | DuplicateMigrationVersion Text FilePath FilePath
  | MissingAppliedMigrationFile Text FilePath
  | MigrationChecksumMismatch FilePath Text Text
  | MigrationOutOfOrder FilePath Text
  | AdvisoryLockTimeout Int
  | MigrationSqlError FilePath ByteString Text
  | DirtyNonTransactionalMigration FilePath [Text] [Text] (Maybe MigrationError)
  deriving stock (Eq, Show)

instance Exception MigrationError

data DiskMigration = DiskMigration
  { version :: Text
  , filename :: FilePath
  , checksum :: Text
  , transactional :: Bool
  , sql :: ByteString
  }

data AppliedMigration = AppliedMigration
  { version :: Text
  , filename :: FilePath
  , checksum :: Text
  , transactional :: Bool
  , state :: Text
  , appliedAt :: Maybe UTCTime
  , executionMs :: Maybe Int64
  }

instance FromRow AppliedMigration where
  fromRow = AppliedMigration <$> field <*> field <*> field <*> field <*> field <*> field <*> field

data MigrationRunReport = MigrationRunReport
  { appliedFiles :: [FilePath]
  , lockWaitMs :: Int64
  }
  deriving stock (Eq, Show)

instance ToJSON MigrationRunReport where
  toJSON report = object
    [ "schemaVersion" .= (1 :: Int)
    , "appliedCount" .= length report.appliedFiles
    , "appliedFiles" .= report.appliedFiles
    , "lockWaitMs" .= report.lockWaitMs
    ]

sha256 :: ByteString -> ByteString
sha256 bytes = convertToBase Base16 (hash bytes :: Digest SHA256)

discoverMigrations :: FilePath -> IO [DiskMigration]
discoverMigrations dir = do
  listed <- try @IOException (listDirectory dir)
  entries <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure listed
  migrations <- traverse load (sort (filter ((== ".sql") . takeExtension) entries))
  case [ (a, b) | a:b:_ <- groupBy (\x y -> x.version == y.version) migrations ] of
    (a, b):_ -> throwIO (DuplicateMigrationVersion a.version a.filename b.filename)
    [] -> pure migrations
  where
    load name = do
      let (number, suffix) = splitAt 4 name
          asciiDigit c = c >= '0' && c <= '9'
          validPiece c = (c >= 'a' && c <= 'z') || asciiDigit c || c == '_'
      case suffix of
        '_':rest | length number == 4 && all asciiDigit number
                  && let description = take (length rest - 4) rest
                      in not (null description) && all validPiece description -> pure ()
        _ -> throwIO (InvalidMigrationFilename name)
      readResult <- try @IOException (BS8.readFile (dir </> name))
      bytes <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure readResult
      template <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure (TE.decodeUtf8' bytes)
      let normalized = T.replace "\r\n" "\n" template
          sql = TE.encodeUtf8 normalized
          directive = T.strip (T.takeWhile (/= '\n') normalized)
      pure (DiskMigration (T.pack number) name (TE.decodeUtf8 (sha256 sql)) (directive /= "-- migrate:no-transaction") sql)

withMigrationConnection :: MigrationConfig -> (PG.Connection -> IO a) -> IO a
withMigrationConnection cfg action = bracket (PG.connectPostgreSQL cfg.databaseUrl) PG.close $ \conn -> do
  [PG.Only exists] <- PG.query conn "SELECT EXISTS (SELECT 1 FROM pg_namespace WHERE nspname = ?)" (PG.Only cfg.targetSchema)
  unless exists $ throwIO (InvalidMigrationConfig ("PostgreSQL schema does not exist: " <> cfg.targetSchema))
  -- Supplying the identifier as a value keeps the search path to exactly one schema.
  void (PG.query conn "SELECT set_config('search_path', quote_ident(?), false)" (PG.Only cfg.targetSchema) :: IO [PG.Only Text])
  action conn

historyExists :: PG.Connection -> IO Bool
historyExists conn = do
  [PG.Only exists] <- PG.query_ conn
    "SELECT to_regclass(format('%I.schema_migrations', current_schema())) IS NOT NULL"
  pure exists

readHistory :: PG.Connection -> IO [AppliedMigration]
readHistory conn = do
  exists <- historyExists conn
  if exists
    then PG.query_ conn "SELECT version, filename, checksum_sha256, transactional, state, applied_at, execution_ms FROM schema_migrations ORDER BY version"
    else pure []

-- The persistent model witness is supplied by the caller so the CLI and reload use the same digest.
fingerprint :: ByteString -> [(Text, Text, Text)] -> ByteString
fingerprint entityDefs rows =
  "sha256:" <> sha256 ("schema-v1\0" <> encodedRows <> "\0" <> entityDefs)
  where
    encodedRows = TE.encodeUtf8 (T.intercalate "\n" [v <> ":" <> c <> ":" <> s | (v, c, s) <- rows])

fingerprintHistory :: ByteString -> [AppliedMigration] -> ByteString
fingerprintHistory witness rows = fingerprint witness [(r.version, r.checksum, r.state) | r <- rows]

readSchemaFingerprint :: ByteString -> ByteString -> IO ByteString
readSchemaFingerprint url witness =
  bracket (PG.connectPostgreSQL url) PG.close $ \conn -> fingerprintHistory witness <$> readHistory conn

elapsedMs :: (Integral a) => a -> a -> Int64
elapsedMs start end = fromIntegral ((end - start) `div` 1000000)

acquireLock :: PG.Connection -> MigrationConfig -> IO Int64
acquireLock conn cfg = do
  when (cfg.lockTimeoutMs <= 0) $ throwIO (InvalidMigrationConfig "The lock timeout must be positive.")
  start <- getMonotonicTimeNSec
  waitForLock start
  where
    -- A blocking SELECT would retain a snapshot while waiting for the lock.
    -- CREATE INDEX CONCURRENTLY can wait for that snapshot, causing a deadlock.
    waitForLock start = do
      [PG.Only acquired] <- PG.query conn
        "SELECT pg_try_advisory_lock(1819436652::int4, CASE WHEN ? = 'public' THEN 1 ELSE hashtext(?) END)"
        (cfg.targetSchema, cfg.targetSchema)
      waited <- elapsedMs start <$> getMonotonicTimeNSec
      if acquired
        then pure waited
        else do
          let remaining = cfg.lockTimeoutMs - fromIntegral waited
          when (remaining <= 0) $ throwIO (AdvisoryLockTimeout cfg.lockTimeoutMs)
          threadDelay (min remaining 25 * 1000)
          waitForLock start

dirtyError :: PG.Connection -> MigrationConfig -> Text -> FilePath -> Maybe MigrationError -> IO MigrationError
dirtyError conn cfg version filename cause = do
  indexes <- PG.query conn
    "SELECT i.relname FROM pg_index ix JOIN pg_class i ON i.oid = ix.indexrelid JOIN pg_namespace s ON s.oid = i.relnamespace WHERE s.nspname = ? AND NOT ix.indisvalid ORDER BY i.relname"
    (PG.Only cfg.targetSchema) :: IO [PG.Only Text]
  cleanup <- PG.formatQuery conn
    "DELETE FROM ?.schema_migrations WHERE version = ? AND state = 'failed_dirty';"
    (Identifier cfg.targetSchema, version)
  pure (DirtyNonTransactionalMigration filename (map PG.fromOnly indexes) [TE.decodeUtf8Lenient cleanup] cause)

pendingMigrations :: PG.Connection -> MigrationConfig -> [DiskMigration] -> [AppliedMigration] -> IO [DiskMigration]
pendingMigrations conn cfg disk history = do
  let files = Map.fromList [(d.version, d) | d <- disk]
      applied = Map.fromList [(r.version, r) | r <- history]
  mapM_ (checkHistory files) history
  let pending = filter (\d -> Map.notMember d.version applied) disk
  case (pending, Map.lookupMax applied) of
    (first:_, Just (lastVersion, _)) | first.version < lastVersion ->
      throwIO (MigrationOutOfOrder first.filename lastVersion)
    _ -> pure pending
  where
    checkHistory files row
      | row.state == "failed_dirty" = dirtyError conn cfg row.version row.filename Nothing >>= throwIO
      | otherwise = case Map.lookup row.version files of
          Just file | file.filename == row.filename ->
            unless (file.checksum == row.checksum) $
              throwIO (MigrationChecksumMismatch file.filename row.checksum file.checksum)
          _ -> throwIO (MissingAppliedMigrationFile row.version row.filename)

executeSql :: PG.Connection -> ByteString -> IO ()
executeSql conn sql = do
  result <- PGInternal.exec conn sql
  status <- PQ.resultStatus result
  unless (status `elem` [PQ.CommandOk, PQ.TuplesOk]) $
    PGInternal.throwResultError "SQL migration" result status

recordApplied :: PG.Connection -> DiskMigration -> Int64 -> IO ()
recordApplied conn file duration = void $
  PG.execute conn
    "INSERT INTO schema_migrations (version,filename,checksum_sha256,transactional,state,applied_at,execution_ms) VALUES (?,?,?,true,'applied',clock_timestamp(),?)"
    (file.version, file.filename, file.checksum, duration)

applyMigration :: PG.Connection -> MigrationConfig -> DiskMigration -> IO ()
applyMigration conn cfg file = do
  start <- getMonotonicTimeNSec
  let duration = elapsedMs start <$> getMonotonicTimeNSec
      sqlError err = MigrationSqlError file.filename err.sqlState (TE.decodeUtf8Lenient err.sqlErrorMsg)
      statements = splitStatements file.sql
  if file.transactional
    then do
      result <- try @PG.SqlError $ PG.withTransaction conn $ do
        executeSql conn file.sql
        duration >>= recordApplied conn file
      either (throwIO . sqlError) pure result
    else do
      void $ PG.execute conn
        "INSERT INTO schema_migrations (version,filename,checksum_sha256,transactional,state) VALUES (?,?,?,false,'failed_dirty')"
        (file.version, file.filename, file.checksum)
      result <- try @PG.SqlError (mapM_ (executeSql conn) statements)
      case result of
        Left err -> dirtyError conn cfg file.version file.filename (Just (sqlError err)) >>= throwIO
        Right () -> do
          ms <- duration
          void $ PG.execute conn
            "UPDATE schema_migrations SET state='applied', applied_at=clock_timestamp(), execution_ms=? WHERE version=?"
            (ms, file.version)

-- Explicit line separators let PostgreSQL parse the SQL within each autocommit block.
splitStatements :: ByteString -> [ByteString]
splitStatements bytes =
  case break ((== "-- migrate:statement") . BS8.dropWhile (' ' ==)) (BS8.lines bytes) of
    (command, []) -> [BS8.unlines command]
    (command, _:rest) -> BS8.unlines command : splitStatements (BS8.unlines rest)

runPendingMigrations :: MigrationConfig -> IO (Either MigrationError MigrationRunReport)
runPendingMigrations cfg = try @MigrationError $ do
  disk <- discoverMigrations cfg.migrationsDir
  withMigrationConnection cfg $ \conn -> do
    waited <- acquireLock conn cfg
    history <- readHistory conn
    pending <- pendingMigrations conn cfg disk history
    unless (null pending || not (null history)) $
      void $ PG.execute_ conn
        "CREATE TABLE IF NOT EXISTS schema_migrations (version TEXT PRIMARY KEY, filename TEXT NOT NULL, checksum_sha256 TEXT NOT NULL CHECK (checksum_sha256 ~ '^[0-9a-f]{64}$'), transactional BOOLEAN NOT NULL, state TEXT NOT NULL CHECK (state IN ('applied','failed_dirty')), applied_at TIMESTAMPTZ, execution_ms BIGINT)"
    mapM_ (applyMigration conn cfg) pending
    pure (MigrationRunReport (map (.filename) pending) waited)

inspectMigrationStatus :: MigrationConfig -> ByteString -> IO (Either MigrationError Value)
inspectMigrationStatus cfg witness = try @MigrationError $ do
  disk <- discoverMigrations cfg.migrationsDir
  withMigrationConnection cfg $ \conn ->
    PGTx.withTransactionMode (PGTx.TransactionMode PGTx.RepeatableRead PGTx.ReadOnly) conn $ do
      rows <- readHistory conn
      pending <- pendingMigrations conn cfg disk rows
      let applied = Map.fromList [(r.version, r) | r <- rows]
      items <- forM disk $ \file -> do
        let row = Map.lookup file.version applied
        pure $ object
          [ "version" .= file.version
          , "filename" .= file.filename
          , "status" .= maybe ("pending" :: Text) (.state) row
          , "transactional" .= maybe file.transactional (.transactional) row
          , "checksumSha256" .= file.checksum
          , "expectedChecksumSha256" .= fmap (.checksum) row
          , "checksumMatches" .= fmap ((== file.checksum) . (.checksum)) row
          , "executionMs" .= (row >>= (.executionMs))
          , "appliedAt" .= (row >>= (.appliedAt))
          ]
      pure $ object
        [ "schemaVersion" .= (1 :: Int)
        , "databaseSchema" .= cfg.targetSchema
        , "migrationsDir" .= cfg.migrationsDir
        , "schemaFingerprint" .= TE.decodeUtf8 (fingerprintHistory witness rows)
        , "summary" .= object
            [ "appliedCount" .= length rows
            , "pendingCount" .= length pending
            , "dirtyCount" .= (0 :: Int)
            , "checksumMismatchCount" .= (0 :: Int)
            ]
        , "dirtyMigrations" .= ([] :: [Value])
        , "migrations" .= items
        ]
