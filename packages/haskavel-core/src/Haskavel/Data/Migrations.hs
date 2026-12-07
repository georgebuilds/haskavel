module Haskavel.Data.Migrations (
  -- * Re-exported extension migration source type
  MigrationSource (..),

  -- * Configuration
  MigrationConfig (..),
  defaultMigrationConfig,
  withExtensionMigrations,

  -- * Migration records and diagnostics
  MigrationOrigin (..),
  DiscoveredMigration (..),
  AppliedMigration (..),
  SqlErrorLocation (..),
  MigrationError (..),
  MigrationRunReport (..),
  MigrationStatusItem (..),
  MigrationStatusSummary (..),
  MigrationStatusReport (..),

  -- * Core operations
  validateMigrationFilename,
  discoverMigrations,
  discoverMigrationsForDialect,
  applyMigrations,
  migrationStatus,
  schemaFingerprint,
  readSchemaFingerprint,
  withMigrationConnection,
) where

import Control.Concurrent (MVar, newMVar, putMVar, threadDelay, tryTakeMVar)
import Control.Exception (
  Exception (..),
  IOException,
  SomeException,
  bracket,
  finally,
  mask,
  throwIO,
  try,
 )
import Control.Monad (forM, unless, void, when)
import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (groupBy, maximumBy, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Database.Persist (PersistValue (..))
import Database.PostgreSQL.LibPQ qualified as PQ
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.FromRow (FromRow (..), field)
import Database.PostgreSQL.Simple.Internal qualified as PGInternal
import Database.PostgreSQL.Simple.Transaction qualified as PGTx
import Database.PostgreSQL.Simple.Types (Identifier (..))
import Database.Sqlite qualified as Sqlite
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.Config.Secret (
  DatabaseUrl,
  DbDialect (..),
  detectDatabaseDialect,
  exposeDatabaseUrl,
  isMemorySqliteTarget,
  sqliteFilePathFromUrl,
 )
import Haskavel.Data.Sqlite (
  defaultSqliteBusyTimeoutMs,
  ensureSqliteDatabaseFile,
  execSqlite,
  execSqliteParams,
  querySqliteRows,
  splitSqliteStatements,
  withSqliteConn,
 )
import Haskavel.Extension (ExtensionRegistry, MigrationSource (..), registryMigrations)
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  doesDirectoryExist,
  doesFileExist,
  listDirectory,
 )
import System.FilePath (takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (SeekMode (AbsoluteSeek))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.IO (
  LockRequest (WriteLock),
  OpenFileFlags (..),
  OpenMode (ReadWrite),
  closeFd,
  defaultFileFlags,
  openFd,
  setLock,
 )
import Text.Read (readMaybe)

data MigrationConfig = MigrationConfig
  { databaseUrl :: !DatabaseUrl
  , migrationSources :: ![MigrationSource]
  , targetSchema :: !Text
  , lockTimeoutMs :: !Int
  }
  deriving stock (Show)

defaultMigrationConfig :: DatabaseUrl -> MigrationConfig
defaultMigrationConfig url =
  let schemaName =
        case detectDatabaseDialect url of
          DbPostgres -> "public"
          DbSqlite -> "main"
   in MigrationConfig
        { databaseUrl = url
        , migrationSources = [MigrationDirectory "database/migrations"]
        , targetSchema = schemaName
        , lockTimeoutMs = 30000
        }

withExtensionMigrations :: ExtensionRegistry -> MigrationConfig -> MigrationConfig
withExtensionMigrations reg cfg =
  MigrationConfig
    { databaseUrl = cfg.databaseUrl
    , migrationSources = cfg.migrationSources <> registryMigrations reg
    , targetSchema = cfg.targetSchema
    , lockTimeoutMs = cfg.lockTimeoutMs
    }

data MigrationOrigin
  = OriginDirectory !FilePath
  | OriginEmbedded !Text
  deriving stock (Eq, Ord, Show)

renderMigrationOrigin :: MigrationOrigin -> Text
renderMigrationOrigin (OriginDirectory dir) = "directory:" <> T.pack dir
renderMigrationOrigin (OriginEmbedded label) = "embedded:" <> label

renderMigrationSource :: DbDialect -> Int -> MigrationSource -> Text
renderMigrationSource DbPostgres _ (MigrationDirectory dir) = "directory:" <> T.pack dir
renderMigrationSource DbSqlite _ (MigrationDirectory dir) = "directory:" <> T.pack (dir </> "sqlite")
renderMigrationSource _ idx (MigrationEmbedded _) = "embedded:source-" <> T.pack (show idx)

data DiscoveredMigration = DiscoveredMigration
  { version :: !Text
  , filename :: !Text
  , origin :: !MigrationOrigin
  , checksum :: !Text
  , transactional :: !Bool
  , sql :: !ByteString
  }
  deriving stock (Eq, Show)

data AppliedMigration = AppliedMigration
  { version :: !Text
  , filename :: !Text
  , origin :: !Text
  , checksum :: !Text
  , transactional :: !Bool
  , state :: !Text
  , appliedAt :: !(Maybe UTCTime)
  , executionMs :: !(Maybe Int64)
  }
  deriving stock (Eq, Show)

instance FromRow AppliedMigration where
  fromRow =
    AppliedMigration
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

data SqlErrorLocation = SqlErrorLocation
  { sqlState :: !Text
  , message :: !Text
  , detail :: !(Maybe Text)
  , hint :: !(Maybe Text)
  , statementPosition :: !(Maybe Int)
  , lineNumber :: !(Maybe Int)
  , columnNumber :: !(Maybe Int)
  , statementIndex :: !Int
  , statementExcerpt :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

instance ToJSON SqlErrorLocation where
  toJSON loc =
    object
      [ "sqlState" .= loc.sqlState
      , "message" .= loc.message
      , "detail" .= loc.detail
      , "hint" .= loc.hint
      , "statementPosition" .= loc.statementPosition
      , "lineNumber" .= loc.lineNumber
      , "columnNumber" .= loc.columnNumber
      , "statementIndex" .= loc.statementIndex
      , "statementExcerpt" .= loc.statementExcerpt
      ]

data MigrationError
  = InvalidMigrationConfig !Text
  | InvalidMigrationFilename !Text !MigrationOrigin
  | DuplicateMigrationVersion !Text !Text !MigrationOrigin !Text !MigrationOrigin
  | MissingAppliedMigrationFile !Text !Text
  | MigrationChecksumMismatch !Text !Text !Text
  | MigrationOutOfOrder !Text !Text
  | AdvisoryLockTimeout !Int
  | MigrationSqlError !Text !SqlErrorLocation
  | DirtyNonTransactionalMigration !Text ![Text] ![Text] !(Maybe MigrationError)
  | MissingSqliteMigrationCompanion !Text !Text
  | OrphanSqliteMigration !Text !Text
  deriving stock (Eq, Show)

instance Exception MigrationError

data MigrationRunReport = MigrationRunReport
  { databaseSchema :: !Text
  , appliedFiles :: ![Text]
  , lockWaitMs :: !Int64
  }
  deriving stock (Eq, Show)

instance ToJSON MigrationRunReport where
  toJSON report =
    object
      [ "schemaVersion" .= (1 :: Int)
      , "databaseSchema" .= report.databaseSchema
      , "appliedCount" .= length report.appliedFiles
      , "appliedFiles" .= report.appliedFiles
      , "lockWaitMs" .= report.lockWaitMs
      ]

data MigrationStatusItem = MigrationStatusItem
  { version :: !Text
  , filename :: !Text
  , origin :: !Text
  , status :: !Text
  , transactional :: !Bool
  , checksumSha256 :: !Text
  , expectedChecksumSha256 :: !(Maybe Text)
  , checksumMatches :: !(Maybe Bool)
  , executionMs :: !(Maybe Int64)
  , appliedAt :: !(Maybe UTCTime)
  }
  deriving stock (Eq, Show)

instance ToJSON MigrationStatusItem where
  toJSON item =
    object
      [ "version" .= item.version
      , "filename" .= item.filename
      , "origin" .= item.origin
      , "status" .= item.status
      , "transactional" .= item.transactional
      , "checksumSha256" .= item.checksumSha256
      , "expectedChecksumSha256" .= item.expectedChecksumSha256
      , "checksumMatches" .= item.checksumMatches
      , "executionMs" .= item.executionMs
      , "appliedAt" .= item.appliedAt
      ]

data MigrationStatusSummary = MigrationStatusSummary
  { appliedCount :: !Int
  , pendingCount :: !Int
  , dirtyCount :: !Int
  , checksumMismatchCount :: !Int
  }
  deriving stock (Eq, Show)

instance ToJSON MigrationStatusSummary where
  toJSON s =
    object
      [ "appliedCount" .= s.appliedCount
      , "pendingCount" .= s.pendingCount
      , "dirtyCount" .= s.dirtyCount
      , "checksumMismatchCount" .= s.checksumMismatchCount
      ]

data MigrationStatusReport = MigrationStatusReport
  { databaseSchema :: !Text
  , migrationSources :: ![Text]
  , schemaFingerprint :: !Text
  , summary :: !MigrationStatusSummary
  , dirtyMigrations :: ![Text]
  , migrations :: ![MigrationStatusItem]
  }
  deriving stock (Eq, Show)

instance ToJSON MigrationStatusReport where
  toJSON report =
    object
      [ "schemaVersion" .= (1 :: Int)
      , "databaseSchema" .= report.databaseSchema
      , "migrationSources" .= report.migrationSources
      , "schemaFingerprint" .= report.schemaFingerprint
      , "summary" .= report.summary
      , "dirtyMigrations" .= report.dirtyMigrations
      , "migrations" .= report.migrations
      ]

sha256Hex :: ByteString -> ByteString
sha256Hex bytes = convertToBase Base16 (hash bytes :: Digest SHA256)

validateMigrationFilename :: Text -> Either Text Text
validateMigrationFilename name =
  case T.stripSuffix ".sql" name of
    Nothing -> Left ("Migration filename must end with .sql: " <> name)
    Just stem ->
      let (ver, rest) = T.breakOn "_" stem
       in case T.uncons rest of
            Just ('_', slug)
              | (T.length ver == 4 || T.length ver == 14)
                  && T.all isAsciiDigit ver
                  && not (T.null slug)
                  && T.all isValidSlugChar slug ->
                  Right ver
            _ ->
              Left
                ( "Migration filename must match ^[0-9]{4}_[a-z0-9_]+\\.sql$ or ^[0-9]{14}_[a-z0-9_]+\\.sql$: "
                    <> name
                )
  where
    isAsciiDigit c = c >= '0' && c <= '9'
    isValidSlugChar c = (c >= 'a' && c <= 'z') || isAsciiDigit c || c == '_'

discoverMigrations :: [MigrationSource] -> IO [DiscoveredMigration]
discoverMigrations = discoverMigrationsForDialect DbPostgres

versionSortKey :: Text -> (Int, Text)
versionSortKey v = (T.length v, v)

compareMigrationVersion :: Text -> Text -> Ordering
compareMigrationVersion a b = compare (versionSortKey a) (versionSortKey b)

discoverMigrationsForDialect :: DbDialect -> [MigrationSource] -> IO [DiscoveredMigration]
discoverMigrationsForDialect dialect sources = do
  nested <- traverse (uncurry loadSource) (zip [1 :: Int ..] sources)
  let sorted = sortOn (\m -> (versionSortKey m.version, m.filename)) (concat nested)
  case [(a, b) | (a : b : _) <- groupBy (\x y -> x.version == y.version) sorted] of
    ((a, b) : _) ->
      throwIO (DuplicateMigrationVersion a.version a.filename a.origin b.filename b.origin)
    [] -> pure sorted
  where
    loadSource :: Int -> MigrationSource -> IO [DiscoveredMigration]
    loadSource _ (MigrationDirectory dir) =
      case dialect of
        DbPostgres -> loadDirectorySqlFiles dir
        DbSqlite -> loadSqliteDirectorySource dir
    loadSource idx (MigrationEmbedded pairs) = do
      let originTag = OriginEmbedded ("source-" <> T.pack (show idx))
      traverse (\(fname, content) -> buildDiscovered originTag fname content) pairs

    loadDirectorySqlFiles :: FilePath -> IO [DiscoveredMigration]
    loadDirectorySqlFiles dir = do
      listed <- try @IOException (listDirectory dir)
      entries <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure listed
      let sqlFiles = sort (filter ((== ".sql") . takeExtension) entries)
      traverse (loadFile dir) sqlFiles

    loadSqliteDirectorySource :: FilePath -> IO [DiscoveredMigration]
    loadSqliteDirectorySource dir = do
      rootMigrations <- loadDirectorySqlFiles dir
      let sqliteDir = dir </> "sqlite"
      hasSqliteDir <- doesDirectoryExist sqliteDir
      sqliteMigrations <-
        if hasSqliteDir
          then loadDirectorySqlFiles sqliteDir
          else pure []
      let rootByVer = Map.fromList [(m.version, m) | m <- rootMigrations]
          sqliteByVer = Map.fromList [(m.version, m) | m <- sqliteMigrations]
      -- Verify no duplicate versions inside sqlite/ itself
      case [ (a, b)
           | (a : b : _) <-
               groupBy
                 (\x y -> x.version == y.version)
                 (sortOn (\m -> (versionSortKey m.version, m.filename)) sqliteMigrations)
           ] of
        ((a, b) : _) ->
          throwIO (DuplicateMigrationVersion a.version a.filename a.origin b.filename b.origin)
        [] -> pure ()
      -- Reject orphan SQLite migrations that do not correspond 1-to-1 to a canonical root migration
      forM_ sqliteMigrations $ \sqMig ->
        case Map.lookup sqMig.version rootByVer of
          Just rootMig | rootMig.filename == sqMig.filename -> pure ()
          _ -> throwIO (OrphanSqliteMigration sqMig.version sqMig.filename)
      -- For every canonical migration, prefer sqlite/ companion or accept -- migrate:dialect=portable
      forM rootMigrations $ \rootMig ->
        case Map.lookup rootMig.version sqliteByVer of
          Just sqMig -> pure sqMig
          Nothing
            | isPortableMigration rootMig.sql -> pure rootMig
            | otherwise ->
                throwIO
                  ( MissingSqliteMigrationCompanion
                      rootMig.filename
                      (T.pack (sqliteDir </> T.unpack rootMig.filename))
                  )

    forM_ :: Monad m => [a] -> (a -> m b) -> m ()
    forM_ xs f = void (forM xs f)

    isPortableMigration :: ByteString -> Bool
    isPortableMigration sqlBytes =
      let headerLines = take 2 (map T.strip (T.lines (TE.decodeUtf8Lenient sqlBytes)))
       in "-- migrate:dialect=portable" `elem` headerLines

    loadFile :: FilePath -> FilePath -> IO DiscoveredMigration
    loadFile dir name = do
      let fname = T.pack name
          originTag = OriginDirectory dir
      _ <-
        either
          (\_ -> throwIO (InvalidMigrationFilename fname originTag))
          pure
          (validateMigrationFilename fname)
      readRes <- try @IOException (BS8.readFile (dir </> name))
      bytes <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure readRes
      txt <- either (throwIO . InvalidMigrationConfig . T.pack . show) pure (TE.decodeUtf8' bytes)
      buildDiscovered originTag fname txt

    buildDiscovered :: MigrationOrigin -> Text -> Text -> IO DiscoveredMigration
    buildDiscovered originTag fname rawContent = do
      ver <-
        either
          (\_ -> throwIO (InvalidMigrationFilename fname originTag))
          pure
          (validateMigrationFilename fname)
      let normalized = T.replace "\r\n" "\n" rawContent
          sqlBytes = TE.encodeUtf8 normalized
          headerLines = take 2 (map T.strip (T.lines normalized))
          checksumTxt = TE.decodeUtf8 (sha256Hex sqlBytes)
      pure
        DiscoveredMigration
          { version = ver
          , filename = fname
          , origin = originTag
          , checksum = checksumTxt
          , transactional = "-- migrate:no-transaction" `notElem` headerLines
          , sql = sqlBytes
          }

{- | Opens a PostgreSQL connection pinned to 'targetSchema'. Connection failures are reported as
'InvalidMigrationConfig' (with libpq's message, which does not include the password) so
that callers can distinguish configuration and connectivity problems from SQL failures.
-}
withMigrationConnection :: MigrationConfig -> (PG.Connection -> IO a) -> IO a
withMigrationConnection cfg action =
  bracket connect PG.close $ \conn -> do
    [PG.Only exists] <-
      PG.query
        conn
        "SELECT EXISTS (SELECT 1 FROM pg_namespace WHERE nspname = ?)"
        (PG.Only cfg.targetSchema)
    unless exists $
      throwIO (InvalidMigrationConfig ("PostgreSQL schema does not exist: " <> cfg.targetSchema))
    void
      ( PG.query
          conn
          "SELECT set_config('search_path', quote_ident(?), false)"
          (PG.Only cfg.targetSchema) ::
          IO [PG.Only Text]
      )
    action conn
  where
    connect = do
      res <- try @SomeException (PG.connectPostgreSQL (exposeDatabaseUrl cfg.databaseUrl))
      case res of
        Right conn -> pure conn
        Left err ->
          throwIO
            ( InvalidMigrationConfig
                ("Could not connect to PostgreSQL: " <> T.strip (T.pack (renderConnectError err)))
            )
    renderConnectError err = case fromException err of
      Just (sqlErr :: PG.SqlError) ->
        BS8.unpack sqlErr.sqlErrorMsg <> BS8.unpack (prefixed sqlErr.sqlErrorDetail)
      Nothing -> displayException err
    prefixed bs = if BS8.null bs then "" else " " <> bs

historyExists :: PG.Connection -> IO Bool
historyExists conn = do
  [PG.Only exists] <-
    PG.query_
      conn
      "SELECT to_regclass(format('%I.schema_migrations', current_schema())) IS NOT NULL"
  pure exists

hasOriginColumn :: PG.Connection -> Text -> IO Bool
hasOriginColumn conn schemaName = do
  [PG.Only exists] <-
    PG.query
      conn
      "SELECT EXISTS (SELECT 1 FROM information_schema.columns WHERE table_schema = ? AND table_name = 'schema_migrations' AND column_name = 'origin')"
      (PG.Only schemaName)
  pure exists

readHistory :: PG.Connection -> Text -> Bool -> IO [AppliedMigration]
readHistory conn schemaName allowAlter = do
  exists <- historyExists conn
  if not exists
    then pure []
    else do
      originPresent <- hasOriginColumn conn schemaName
      if originPresent
        then
          PG.query_
            conn
            "SELECT version, filename, origin, checksum_sha256, transactional, state, applied_at, execution_ms FROM schema_migrations ORDER BY length(version), version"
        else do
          when allowAlter $
            void $
              PG.execute_
                conn
                "ALTER TABLE schema_migrations ADD COLUMN IF NOT EXISTS origin TEXT NOT NULL DEFAULT 'directory:database/migrations'"
          if allowAlter
            then
              PG.query_
                conn
                "SELECT version, filename, origin, checksum_sha256, transactional, state, applied_at, execution_ms FROM schema_migrations ORDER BY length(version), version"
            else
              PG.query_
                conn
                "SELECT version, filename, 'directory:database/migrations'::text, checksum_sha256, transactional, state, applied_at, execution_ms FROM schema_migrations ORDER BY length(version), version"

schemaFingerprint :: ByteString -> [(Text, Text, Text)] -> ByteString
schemaFingerprint modelWitnessBytes rows =
  "sha256:" <> sha256Hex ("schema-v1\0" <> encodedRows <> "\0" <> modelWitnessBytes)
  where
    encodedRows = TE.encodeUtf8 (T.intercalate "\n" [v <> ":" <> c <> ":" <> s | (v, c, s) <- rows])

fingerprintHistory :: ByteString -> [AppliedMigration] -> ByteString
fingerprintHistory witness rows = schemaFingerprint witness [(r.version, r.checksum, r.state) | r <- rows]

readSchemaFingerprint :: MigrationConfig -> ByteString -> IO ByteString
readSchemaFingerprint cfg witness =
  case detectDatabaseDialect cfg.databaseUrl of
    DbPostgres ->
      withMigrationConnection cfg $ \conn ->
        PGTx.withTransactionMode (PGTx.TransactionMode PGTx.RepeatableRead PGTx.ReadOnly) conn $
          fingerprintHistory witness <$> readHistory conn cfg.targetSchema False
    DbSqlite -> do
      target <- requireSqliteTarget cfg
      exists <- sqliteTargetExists target
      if not exists
        then pure (schemaFingerprint witness [])
        else withSqliteConn target defaultSqliteBusyTimeoutMs $ \conn ->
          fingerprintHistory witness <$> readSqliteHistory conn

elapsedMs :: Integral a => a -> a -> Int64
elapsedMs start end = fromIntegral ((end - start) `div` 1000000)

acquireLock :: PG.Connection -> MigrationConfig -> IO Int64
acquireLock conn cfg = do
  when (cfg.lockTimeoutMs <= 0) $
    throwIO (InvalidMigrationConfig "The lock timeout must be positive.")
  start <- getMonotonicTimeNSec
  waitForLock start
  where
    waitForLock start = do
      [PG.Only acquired] <-
        PG.query
          conn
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

dirtyError ::
  PG.Connection ->
  MigrationConfig ->
  Text ->
  Text ->
  Maybe MigrationError ->
  IO MigrationError
dirtyError conn cfg version filename cause = do
  indexes <-
    PG.query
      conn
      "SELECT i.relname FROM pg_index ix JOIN pg_class i ON i.oid = ix.indexrelid JOIN pg_namespace s ON s.oid = i.relnamespace WHERE s.nspname = ? AND NOT ix.indisvalid ORDER BY i.relname"
      (PG.Only cfg.targetSchema) ::
      IO [PG.Only Text]
  let invalidNames = map PG.fromOnly indexes
  dropStmts <-
    forM invalidNames $ \idxName -> do
      q <-
        PG.formatQuery
          conn
          "DROP INDEX CONCURRENTLY IF EXISTS ?.?;"
          (Identifier cfg.targetSchema, Identifier idxName)
      pure (TE.decodeUtf8Lenient q)
  cleanup <-
    PG.formatQuery
      conn
      "DELETE FROM ?.schema_migrations WHERE version = ? AND state = 'failed_dirty';"
      (Identifier cfg.targetSchema, version)
  pure
    ( DirtyNonTransactionalMigration
        filename
        invalidNames
        (dropStmts <> [TE.decodeUtf8Lenient cleanup])
        cause
    )

pendingMigrationsWith ::
  (Text -> Text -> IO MigrationError) ->
  [DiscoveredMigration] ->
  [AppliedMigration] ->
  IO [DiscoveredMigration]
pendingMigrationsWith onDirty disk history = do
  let files = Map.fromList [(d.version, d) | d <- disk]
      applied = Map.fromList [(r.version, r) | r <- history]
  mapM_ (checkHistory files) history
  let pending = filter (\d -> Map.notMember d.version applied) disk
      mMaxApplied =
        if Map.null applied
          then Nothing
          else Just (maximumBy compareMigrationVersion (Map.keys applied))
  case (pending, mMaxApplied) of
    (firstPending : _, Just lastVersion)
      | compareMigrationVersion firstPending.version lastVersion == LT ->
          throwIO (MigrationOutOfOrder firstPending.filename lastVersion)
    _ -> pure pending
  where
    checkHistory files row
      | row.state == "failed_dirty" =
          onDirty row.version row.filename >>= throwIO
      | otherwise = case Map.lookup row.version files of
          Just file
            | file.filename == row.filename ->
                unless (file.checksum == row.checksum) $
                  throwIO (MigrationChecksumMismatch file.filename row.checksum file.checksum)
          _ -> throwIO (MissingAppliedMigrationFile row.version row.filename)

locateSqlOffset :: Int -> Text -> Int -> (Int, Int, Text)
locateSqlOffset startLine sqlText pos1 =
  let prefix = T.take (max 0 (pos1 - 1)) sqlText
      prefixLines = T.splitOn "\n" prefix
      relLineIdx = max 0 (length prefixLines - 1)
      lineNum = startLine + relLineIdx
      colNum =
        case reverse prefixLines of
          (lastLine : _) -> T.length lastLine + 1
          [] -> 1
      allLines = T.splitOn "\n" sqlText
      lo = max 0 (relLineIdx - 1)
      hi = min (length allLines - 1) (relLineIdx + 1)
      excerptLines = take (hi - lo + 1) (drop lo allLines)
      excerpt = T.take 240 (T.strip (T.intercalate "\n" excerptLines))
   in (lineNum, colNum, excerpt)

executeSqlWithDiagnostics ::
  PG.Connection ->
  Text ->
  Int ->
  Int ->
  ByteString ->
  IO ()
executeSqlWithDiagnostics conn filename stmtIdx startLine sqlBytes = do
  result <- PGInternal.exec conn sqlBytes
  status <- PQ.resultStatus result
  unless (status `elem` [PQ.CommandOk, PQ.TuplesOk, PQ.EmptyQuery]) $ do
    mState <- PQ.resultErrorField result PQ.DiagSqlstate
    mMsg <- PQ.resultErrorField result PQ.DiagMessagePrimary
    mDetail <- PQ.resultErrorField result PQ.DiagMessageDetail
    mHint <- PQ.resultErrorField result PQ.DiagMessageHint
    mPosBytes <- PQ.resultErrorField result PQ.DiagStatementPosition
    let mPos = mPosBytes >>= (readMaybe @Int . BS8.unpack)
        sqlText = TE.decodeUtf8Lenient sqlBytes
        (mLine, mCol, mExcerpt) =
          case mPos of
            Just p ->
              let (ln, col, exc) = locateSqlOffset startLine sqlText p
               in (Just ln, Just col, if T.null exc then Nothing else Just exc)
            Nothing ->
              let exc = T.take 240 (T.strip sqlText)
               in (Nothing, Nothing, if T.null exc then Nothing else Just exc)
        loc =
          SqlErrorLocation
            { sqlState = maybe "" TE.decodeUtf8Lenient mState
            , message = maybe "SQL execution failed" TE.decodeUtf8Lenient mMsg
            , detail = fmap TE.decodeUtf8Lenient mDetail
            , hint = fmap TE.decodeUtf8Lenient mHint
            , statementPosition = mPos
            , lineNumber = mLine
            , columnNumber = mCol
            , statementIndex = stmtIdx
            , statementExcerpt = mExcerpt
            }
    throwIO (MigrationSqlError filename loc)

{- | Splits a nontransactional SQL file into (1-based start line, SQL bytes) chunks on
standalone @-- migrate:statement@ delimiter lines. Chunks that contain only blank lines
or SQL line comments (such as the @-- migrate:no-transaction@ header) are skipped, so
'statementIndex' counts executable blocks only.
-}
splitStatementBlocks :: ByteString -> [(Int, ByteString)]
splitStatementBlocks bytes =
  go 1 [] (BS8.lines bytes)
  where
    stripLine = T.strip . TE.decodeUtf8Lenient

    isDelimiter line = stripLine line == "-- migrate:statement"

    isInert line =
      let s = stripLine line
       in T.null s || "--" `T.isPrefixOf` s

    finishChunk startLine revAcc =
      let chunkLines = reverse revAcc
       in if all isInert chunkLines
            then []
            else [(startLine, BS8.unlines chunkLines)]

    go startLine revAcc [] = finishChunk startLine revAcc
    go startLine revAcc (ln : rest)
      | isDelimiter ln =
          let nextLine = startLine + length revAcc + 1
           in finishChunk startLine revAcc <> go nextLine [] rest
      | otherwise =
          go startLine (ln : revAcc) rest

recordApplied :: PG.Connection -> DiscoveredMigration -> Int64 -> IO ()
recordApplied conn file duration =
  void $
    PG.execute
      conn
      "INSERT INTO schema_migrations (version,filename,origin,checksum_sha256,transactional,state,applied_at,execution_ms) VALUES (?,?,?,?,true,'applied',clock_timestamp(),?)"
      (file.version, file.filename, renderMigrationOrigin file.origin, file.checksum, duration)

applyMigration :: PG.Connection -> MigrationConfig -> DiscoveredMigration -> IO ()
applyMigration conn cfg file = do
  start <- getMonotonicTimeNSec
  let duration = elapsedMs start <$> getMonotonicTimeNSec
  if file.transactional
    then do
      PG.withTransaction conn $ do
        executeSqlWithDiagnostics conn file.filename 1 1 file.sql
        duration >>= recordApplied conn file
    else do
      void $
        PG.execute
          conn
          "INSERT INTO schema_migrations (version,filename,origin,checksum_sha256,transactional,state) VALUES (?,?,?,?,false,'failed_dirty')"
          (file.version, file.filename, renderMigrationOrigin file.origin, file.checksum)
      let blocks = zip [1 :: Int ..] (splitStatementBlocks file.sql)
      result <-
        try @MigrationError $
          forM blocks $ \(idx, (startLine, chunk)) ->
            executeSqlWithDiagnostics conn file.filename idx startLine chunk
      case result of
        Left err -> dirtyError conn cfg file.version file.filename (Just err) >>= throwIO
        Right _ -> do
          ms <- duration
          void $
            PG.execute
              conn
              "UPDATE schema_migrations SET state='applied', applied_at=clock_timestamp(), execution_ms=? WHERE version=?"
              (ms, file.version)

applyMigrations :: MigrationConfig -> IO (Either MigrationError MigrationRunReport)
applyMigrations cfg =
  case detectDatabaseDialect cfg.databaseUrl of
    DbPostgres -> applyPostgresMigrations cfg
    DbSqlite -> applySqliteMigrations cfg

applyPostgresMigrations :: MigrationConfig -> IO (Either MigrationError MigrationRunReport)
applyPostgresMigrations cfg = try @MigrationError $ do
  disk <- discoverMigrationsForDialect DbPostgres cfg.migrationSources
  withMigrationConnection cfg $ \conn -> do
    waited <- acquireLock conn cfg
    history <- readHistory conn cfg.targetSchema True
    pending <- pendingMigrationsWith (\v f -> dirtyError conn cfg v f Nothing) disk history
    unless (null pending || not (null history)) $
      void $
        PG.execute_
          conn
          "CREATE TABLE IF NOT EXISTS schema_migrations (version TEXT PRIMARY KEY, filename TEXT NOT NULL, origin TEXT NOT NULL DEFAULT 'directory:database/migrations', checksum_sha256 TEXT NOT NULL CHECK (checksum_sha256 ~ '^[0-9a-f]{64}$'), transactional BOOLEAN NOT NULL, state TEXT NOT NULL CHECK (state IN ('applied','failed_dirty')), applied_at TIMESTAMPTZ, execution_ms BIGINT)"
    mapM_ (applyMigration conn cfg) pending
    pure
      MigrationRunReport
        { databaseSchema = cfg.targetSchema
        , appliedFiles = map (.filename) pending
        , lockWaitMs = waited
        }

-- ---------------------------------------------------------------------------
-- SQLite migration runner

requireSqliteTarget :: MigrationConfig -> IO Text
requireSqliteTarget cfg = do
  unless (cfg.targetSchema == "main") $
    throwIO
      (InvalidMigrationConfig ("SQLite only supports target schema \"main\", got: " <> cfg.targetSchema))
  case sqliteFilePathFromUrl cfg.databaseUrl of
    Just target | not (T.null (T.strip target)) -> pure target
    _ -> throwIO (InvalidMigrationConfig "Invalid SQLite DATABASE_URL: missing database target path")

sqliteTargetExists :: Text -> IO Bool
sqliteTargetExists target
  | isMemorySqliteTarget target = pure True
  | otherwise = doesFileExist (T.unpack target)

sqliteHistoryTableDdl :: Text
sqliteHistoryTableDdl =
  "CREATE TABLE IF NOT EXISTS schema_migrations (\
  \version TEXT PRIMARY KEY, \
  \filename TEXT NOT NULL, \
  \origin TEXT NOT NULL DEFAULT 'directory:database/migrations/sqlite', \
  \checksum_sha256 TEXT NOT NULL CHECK (length(checksum_sha256) = 64 AND checksum_sha256 NOT GLOB '*[^0-9a-f]*'), \
  \transactional INTEGER NOT NULL CHECK (transactional IN (0, 1)), \
  \state TEXT NOT NULL CHECK (state IN ('applied', 'failed_dirty')), \
  \applied_at TEXT NULL, \
  \execution_ms INTEGER NULL\
  \);"

sqliteHistoryExists :: Sqlite.Connection -> IO Bool
sqliteHistoryExists conn = do
  rows <-
    querySqliteRows
      conn
      "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'schema_migrations'"
      []
  pure (not (null rows))

readSqliteHistory :: Sqlite.Connection -> IO [AppliedMigration]
readSqliteHistory conn = do
  exists <- sqliteHistoryExists conn
  if not exists
    then pure []
    else do
      rows <-
        querySqliteRows
          conn
          "SELECT version, filename, origin, checksum_sha256, transactional, state, applied_at, execution_ms \
          \FROM schema_migrations ORDER BY length(version), version"
          []
      pure (map decodeRow rows)
  where
    decodeRow
      [ PersistText v
        , PersistText f
        , PersistText o
        , PersistText c
        , PersistInt64 t
        , PersistText st
        , appliedVal
        , execVal
        ] =
        AppliedMigration
          { version = v
          , filename = f
          , origin = o
          , checksum = c
          , transactional = t /= 0
          , state = st
          , appliedAt = case appliedVal of
              PersistText ts -> iso8601ParseM (T.unpack ts)
              _ -> Nothing
          , executionMs = case execVal of
              PersistInt64 ms -> Just ms
              _ -> Nothing
          }
    decodeRow other =
      error ("Unexpected schema_migrations row shape in SQLite: " <> show other)

sqliteDirtyError :: Text -> Text -> Maybe MigrationError -> IO MigrationError
sqliteDirtyError version filename cause =
  pure
    ( DirtyNonTransactionalMigration
        filename
        []
        [ "DELETE FROM schema_migrations WHERE version = '"
            <> escapeSqlLiteral version
            <> "' AND state = 'failed_dirty';"
        ]
        cause
    )
  where
    escapeSqlLiteral = T.replace "'" "''"

isSqliteBusyError :: Sqlite.SqliteException -> Bool
isSqliteBusyError err =
  err.seError == Sqlite.ErrorBusy || err.seError == Sqlite.ErrorLocked

retrySqliteOnBusy :: Int -> IO a -> IO (a, Int64)
retrySqliteOnBusy timeoutMs action = do
  when (timeoutMs <= 0) $
    throwIO (InvalidMigrationConfig "The lock timeout must be positive.")
  start <- getMonotonicTimeNSec
  go start
  where
    go start = do
      res <- try @Sqlite.SqliteException action
      waited <- elapsedMs start <$> getMonotonicTimeNSec
      case res of
        Right val -> pure (val, waited)
        Left sqErr
          | isSqliteBusyError sqErr -> do
              let remaining = timeoutMs - fromIntegral waited
              when (remaining <= 0) $ throwIO (AdvisoryLockTimeout timeoutMs)
              threadDelay (min remaining 25 * 1000)
              go start
          | otherwise -> throwIO sqErr

{-# NOINLINE sqliteSidecarMutexMap #-}
sqliteSidecarMutexMap :: IORef (Map FilePath (MVar ()))
sqliteSidecarMutexMap = unsafePerformIO (newIORef Map.empty)

getSqliteSidecarMutex :: FilePath -> IO (MVar ())
getSqliteSidecarMutex key = do
  fresh <- newMVar ()
  atomicModifyIORef' sqliteSidecarMutexMap $ \m ->
    case Map.lookup key m of
      Just existing -> (m, existing)
      Nothing -> (Map.insert key fresh m, fresh)

withSqliteSidecarLock :: Text -> Int -> IO a -> IO (a, Int64)
withSqliteSidecarLock target timeoutMs action
  | isMemorySqliteTarget target = do
      val <- action
      pure (val, 0)
  | otherwise = do
      when (timeoutMs <= 0) $
        throwIO (InvalidMigrationConfig "The lock timeout must be positive.")
      let rawLockPath = T.unpack target <> ".migrate.lock"
          parentDir = takeDirectory rawLockPath
      unless (null parentDir || parentDir == ".") $
        createDirectoryIfMissing True parentDir
      canonDir <- canonicalizePath (if null parentDir then "." else parentDir)
      let lockPath = canonDir </> takeFileName rawLockPath
      mutex <- getSqliteSidecarMutex lockPath
      start <- getMonotonicTimeNSec
      mask $ \restore -> do
        waitMutex mutex start
        ( do
            bracket
              (openFd lockPath ReadWrite (defaultFileFlags {creat = Just 0o644}))
              closeFd
              $ \fd -> do
                waited <- waitLock fd start
                val <- restore action
                pure (val, waited)
          )
          `finally` putMVar mutex ()
  where
    waitMutex mutex start = do
      acquired <- tryTakeMVar mutex
      case acquired of
        Just () -> pure ()
        Nothing -> do
          waited <- elapsedMs start <$> getMonotonicTimeNSec
          let remaining = timeoutMs - fromIntegral waited
          when (remaining <= 0) $ throwIO (AdvisoryLockTimeout timeoutMs)
          threadDelay (min remaining 10 * 1000)
          waitMutex mutex start

    waitLock fd start = do
      res <- try @IOException (setLock fd (WriteLock, AbsoluteSeek, 0, 0))
      waited <- elapsedMs start <$> getMonotonicTimeNSec
      case res of
        Right () -> pure waited
        Left _ -> do
          let remaining = timeoutMs - fromIntegral waited
          when (remaining <= 0) $ throwIO (AdvisoryLockTimeout timeoutMs)
          threadDelay (min remaining 25 * 1000)
          waitLock fd start

executeSqliteSqlWithDiagnostics ::
  Maybe Int ->
  Sqlite.Connection ->
  Text ->
  Int ->
  ByteString ->
  IO ()
executeSqliteSqlWithDiagnostics mBusyTimeoutMs conn filename baseIdx sqlBytes = do
  let stmts = zip [baseIdx ..] (splitSqliteStatements (TE.decodeUtf8Lenient sqlBytes))
  void $
    forM stmts $ \(stmtIdx, stmtTxt) -> do
      let runStmt =
            case mBusyTimeoutMs of
              Nothing -> execSqlite conn stmtTxt
              Just timeoutMs -> void (retrySqliteOnBusy timeoutMs (execSqlite conn stmtTxt))
      res <- try @Sqlite.SqliteException runStmt
      case res of
        Right () -> pure ()
        Left sqErr ->
          let exc = T.take 240 (T.strip stmtTxt)
              loc =
                SqlErrorLocation
                  { sqlState = T.pack (show sqErr.seError)
                  , message = sqErr.seDetails
                  , detail =
                      if T.null sqErr.seFunctionName
                        then Nothing
                        else Just sqErr.seFunctionName
                  , hint = Nothing
                  , statementPosition = Nothing
                  , lineNumber = Nothing
                  , columnNumber = Nothing
                  , statementIndex = stmtIdx
                  , statementExcerpt = if T.null exc then Nothing else Just exc
                  }
           in throwIO (MigrationSqlError filename loc)

applySqliteMigrations :: MigrationConfig -> IO (Either MigrationError MigrationRunReport)
applySqliteMigrations cfg = try @MigrationError $ do
  target <- requireSqliteTarget cfg
  when (cfg.lockTimeoutMs <= 0) $
    throwIO (InvalidMigrationConfig "The lock timeout must be positive.")
  disk <- discoverMigrationsForDialect DbSqlite cfg.migrationSources
  _ <- ensureSqliteDatabaseFile cfg.databaseUrl
  ((pending, innerWaitMs), sidecarWaitMs) <-
    withSqliteSidecarLock target cfg.lockTimeoutMs $
      bracket (Sqlite.open target) Sqlite.close $ \conn -> do
        let remAfterSidecar = max 1 (cfg.lockTimeoutMs - 0)
        -- Short per-statement busy_timeout so our retry loop owns the exact lockTimeoutMs budget.
        execSqlite conn "PRAGMA busy_timeout = 25;"
        execSqlite conn "PRAGMA foreign_keys = ON;"
        execSqlite conn "PRAGMA synchronous = NORMAL;"
        (_, walWaitMs) <- retrySqliteOnBusy remAfterSidecar (execSqlite conn "PRAGMA journal_mode = WAL;")
        let remAfterWal = max 1 (remAfterSidecar - fromIntegral walWaitMs)
        -- Re-read schema_migrations and create the history table inside the sidecar lock + BEGIN IMMEDIATE.
        (pend, initWait) <- do
          (_, waitInit) <- retrySqliteOnBusy remAfterWal (execSqlite conn "BEGIN IMMEDIATE;")
          res <- try @SomeException $ do
            history <- readSqliteHistory conn
            p <- pendingMigrationsWith (\v f -> sqliteDirtyError v f Nothing) disk history
            unless (null p || not (null history)) $
              execSqlite conn sqliteHistoryTableDdl
            pure p
          case res of
            Left ex -> do
              _ <- try @SomeException (execSqlite conn "ROLLBACK;")
              throwIO ex
            Right p -> do
              execSqlite conn "COMMIT;"
              pure (p, waitInit)
        forM_ pend $ \file ->
          applySingleSqliteMigration conn cfg file
        pure (pend, walWaitMs + initWait)
  pure
    MigrationRunReport
      { databaseSchema = cfg.targetSchema
      , appliedFiles = map (.filename) pending
      , lockWaitMs = sidecarWaitMs + innerWaitMs
      }
  where
    forM_ xs f = void (forM xs f)

applySingleSqliteMigration ::
  Sqlite.Connection ->
  MigrationConfig ->
  DiscoveredMigration ->
  IO ()
applySingleSqliteMigration conn cfg file = do
  start <- getMonotonicTimeNSec
  let duration = elapsedMs start <$> getMonotonicTimeNSec
  if file.transactional
    then do
      _ <- retrySqliteOnBusy cfg.lockTimeoutMs (execSqlite conn "BEGIN IMMEDIATE;")
      res <- try @SomeException $ do
        executeSqliteSqlWithDiagnostics Nothing conn file.filename 1 file.sql
        ms <- duration
        now <- getCurrentTime
        execSqliteParams
          conn
          "INSERT INTO schema_migrations (version, filename, origin, checksum_sha256, transactional, state, applied_at, execution_ms) \
          \VALUES (?, ?, ?, ?, 1, 'applied', ?, ?)"
          [ PersistText file.version
          , PersistText file.filename
          , PersistText (renderMigrationOrigin file.origin)
          , PersistText file.checksum
          , PersistText (T.pack (iso8601Show now))
          , PersistInt64 ms
          ]
      case res of
        Left ex -> do
          _ <- try @SomeException (execSqlite conn "ROLLBACK;")
          throwIO ex
        Right () -> execSqlite conn "COMMIT;"
    else do
      _ <-
        retrySqliteOnBusy cfg.lockTimeoutMs $
          execSqliteParams
            conn
            "INSERT INTO schema_migrations (version, filename, origin, checksum_sha256, transactional, state) \
            \VALUES (?, ?, ?, ?, 0, 'failed_dirty')"
            [ PersistText file.version
            , PersistText file.filename
            , PersistText (renderMigrationOrigin file.origin)
            , PersistText file.checksum
            ]
      let blocks = zip [1 :: Int ..] (splitStatementBlocks file.sql)
      result <-
        try @MigrationError $
          forM blocks $ \(idx, (_, chunk)) ->
            executeSqliteSqlWithDiagnostics (Just cfg.lockTimeoutMs) conn file.filename idx chunk
      case result of
        Left err -> sqliteDirtyError file.version file.filename (Just err) >>= throwIO
        Right _ -> do
          ms <- duration
          now <- getCurrentTime
          _ <-
            retrySqliteOnBusy cfg.lockTimeoutMs $
              execSqliteParams
                conn
                "UPDATE schema_migrations SET state = 'applied', applied_at = ?, execution_ms = ? WHERE version = ?"
                [ PersistText (T.pack (iso8601Show now))
                , PersistInt64 ms
                , PersistText file.version
                ]
          pure ()

-- ---------------------------------------------------------------------------
-- migrationStatus (dual dialect)

migrationStatus :: MigrationConfig -> ByteString -> IO (Either MigrationError MigrationStatusReport)
migrationStatus cfg witness = try @MigrationError $ do
  let dialect = detectDatabaseDialect cfg.databaseUrl
  disk <- discoverMigrationsForDialect dialect cfg.migrationSources
  case dialect of
    DbPostgres ->
      withMigrationConnection cfg $ \conn ->
        PGTx.withTransactionMode (PGTx.TransactionMode PGTx.RepeatableRead PGTx.ReadOnly) conn $ do
          rows <- readHistory conn cfg.targetSchema False
          pending <- pendingMigrationsWith (\v f -> dirtyError conn cfg v f Nothing) disk rows
          pure (buildStatusReport dialect cfg witness disk rows pending)
    DbSqlite -> do
      target <- requireSqliteTarget cfg
      exists <- sqliteTargetExists target
      rows <-
        if not exists
          then pure []
          else withSqliteConn target defaultSqliteBusyTimeoutMs readSqliteHistory
      pending <- pendingMigrationsWith (\v f -> sqliteDirtyError v f Nothing) disk rows
      pure (buildStatusReport dialect cfg witness disk rows pending)

buildStatusReport ::
  DbDialect ->
  MigrationConfig ->
  ByteString ->
  [DiscoveredMigration] ->
  [AppliedMigration] ->
  [DiscoveredMigration] ->
  MigrationStatusReport
buildStatusReport dialect cfg witness disk rows pending =
  let applied = Map.fromList [(r.version, r) | r <- rows]
      items =
        [ let mRow = Map.lookup file.version applied
           in MigrationStatusItem
                { version = file.version
                , filename = file.filename
                , origin = fromMaybe (renderMigrationOrigin file.origin) (fmap (.origin) mRow)
                , status = maybe "pending" (.state) mRow
                , transactional = maybe file.transactional (.transactional) mRow
                , checksumSha256 = file.checksum
                , expectedChecksumSha256 = fmap (.checksum) mRow
                , checksumMatches = fmap ((== file.checksum) . (.checksum)) mRow
                , executionMs = mRow >>= (.executionMs)
                , appliedAt = mRow >>= (.appliedAt)
                }
        | file <- disk
        ]
      dirtyNames = [r.filename | r <- rows, r.state == "failed_dirty"]
      mismatchCount = length [() | itm <- items, itm.checksumMatches == Just False]
   in MigrationStatusReport
        { databaseSchema = cfg.targetSchema
        , migrationSources = zipWith (renderMigrationSource dialect) [1 :: Int ..] cfg.migrationSources
        , schemaFingerprint = TE.decodeUtf8 (fingerprintHistory witness rows)
        , summary =
            MigrationStatusSummary
              { appliedCount = length rows
              , pendingCount = length pending
              , dirtyCount = length dirtyNames
              , checksumMismatchCount = mismatchCount
              }
        , dirtyMigrations = dirtyNames
        , migrations = items
        }
