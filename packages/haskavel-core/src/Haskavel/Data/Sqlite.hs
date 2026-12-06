module Haskavel.Data.Sqlite (
  SqlitePragmaReport (..),
  defaultSqliteBusyTimeoutMs,
  sqlBackendDialect,
  isMemorySqliteTarget,
  ensureSqliteDatabaseFile,
  applyMandatoryPragmas,
  readSqlitePragmaReport,
  readSqlitePragmaReportFromBackend,
  openConfiguredSqliteConn,
  withSqliteConn,
  createConfiguredSqlitePool,
  createConfiguredSqlitePoolWithLogger,
  execSqlite,
  execSqliteScript,
  splitSqliteStatements,
  querySqliteRows,
  execSqliteParams,
  sqliteVersionText,
  classifySqliteQueryError,
) where

import Control.Exception (SomeException, bracket, fromException, onException)
import Control.Monad (unless)
import Control.Monad.Logger (Loc, LogLevel, LogSource)
import Control.Monad.Reader (runReaderT)
import Data.Char (isAlphaNum)
import Data.Int (Int64)
import Data.Pool (Pool, defaultPoolConfig, newPool, setNumStripes)
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist (PersistValue (..))
import Database.Persist.Postgresql (getSimpleConn)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql)
import Database.Persist.SqlBackend.Internal (connClose, connRDBMS)
import Database.Persist.Sqlite (
  SqliteConnectionInfo,
  mkSqliteConnectionInfo,
  wrapConnectionInfo,
 )
import Database.Sqlite qualified as Sqlite
import Haskavel.Config (PoolConfig (..))
import Haskavel.Config.Secret (
  DatabaseUrl,
  DbDialect (..),
  isMemorySqliteTarget,
  sqliteFilePathFromUrl,
 )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)
import System.IO (IOMode (AppendMode), withFile)
import System.Log.FastLogger (LogStr)

defaultSqliteBusyTimeoutMs :: Int
defaultSqliteBusyTimeoutMs = 5000

data SqlitePragmaReport = SqlitePragmaReport
  { pragmaForeignKeys :: !Bool
  , pragmaJournalMode :: !Text
  , pragmaSynchronous :: !Int
  , pragmaBusyTimeoutMs :: !Int
  }
  deriving stock (Eq, Show)

-- | Detects the active dialect of a checked-out Persistent SqlBackend.
sqlBackendDialect :: SqlBackend -> DbDialect
sqlBackendDialect backend =
  case getSimpleConn backend of
    Just _ -> DbPostgres
    Nothing
      | T.toLower (connRDBMS backend) == "sqlite" -> DbSqlite
      | otherwise -> DbPostgres

{- | Creates parent directories and an empty SQLite file when missing.
Returns True if a new file was created on disk, False if it already existed
or if the target is in-memory.
-}
ensureSqliteDatabaseFile :: DatabaseUrl -> IO Bool
ensureSqliteDatabaseFile dbUrl =
  case sqliteFilePathFromUrl dbUrl of
    Nothing -> pure False
    Just target
      | isMemorySqliteTarget target -> pure False
      | otherwise -> do
          let fp = T.unpack target
              parentDir = takeDirectory fp
          unless (null parentDir || parentDir == ".") $
            createDirectoryIfMissing True parentDir
          exists <- doesFileExist fp
          if exists
            then pure False
            else do
              withFile fp AppendMode (\_ -> pure ())
              pure True

-- | Executes a single SQLite statement without parameters.
execSqlite :: Sqlite.Connection -> Text -> IO ()
execSqlite conn sqlTxt = execSqliteParams conn sqlTxt []

{- | Splits a SQLite SQL script into individual non-empty executable statements,
respecting single-quoted strings, double-quoted identifiers, line/block comments,
and CREATE TRIGGER ... BEGIN ... CASE ... END ... END; blocks.
-}
splitSqliteStatements :: Text -> [Text]
splitSqliteStatements input =
  filter hasExecutableSql (map T.strip (go [] False (0 :: Int) "" (T.unpack input)))
  where
    isIdentChar c = isAlphaNum c || c == '_'

    flushWord wordRev seenTrig depth =
      case map toUpperAscii (reverse wordRev) of
        "TRIGGER" -> (True, depth)
        "BEGIN" | seenTrig -> (seenTrig, depth + 1)
        "CASE" | depth > 0 -> (seenTrig, depth + 1)
        "END" | depth > 0 -> (seenTrig, depth - 1)
        _ -> (seenTrig, depth)

    toUpperAscii c
      | c >= 'a' && c <= 'z' = toEnum (fromEnum c - 32)
      | otherwise = c

    go acc _ _ wordRev [] =
      let _ = wordRev
          finalStmt = T.pack (reverse acc)
       in [finalStmt | not (T.null (T.strip finalStmt))]
    -- Line comment -- ... \n
    go acc seenTrig depth wordRev ('-' : '-' : rest) =
      let (seenTrig', depth') = flushWord wordRev seenTrig depth
          (comment, afterComment) = break (== '\n') rest
          acc' = reverse comment <> "--" <> acc
       in case afterComment of
            ('\n' : more) -> go ('\n' : acc') seenTrig' depth' "" more
            _ -> go acc' seenTrig' depth' "" afterComment
    -- Block comment /* ... */
    go acc seenTrig depth wordRev ('/' : '*' : rest) =
      let (seenTrig', depth') = flushWord wordRev seenTrig depth
          (acc', afterComment) = consumeBlockComment ('*' : '/' : acc) rest
       in go acc' seenTrig' depth' "" afterComment
    -- Single-quoted string literal '...'
    go acc seenTrig depth wordRev ('\'' : rest) =
      let (seenTrig', depth') = flushWord wordRev seenTrig depth
          (acc', afterStr) = consumeQuoted '\'' ('\'' : acc) rest
       in go acc' seenTrig' depth' "" afterStr
    -- Double-quoted identifier "..."
    go acc seenTrig depth wordRev ('"' : rest) =
      let (seenTrig', depth') = flushWord wordRev seenTrig depth
          (acc', afterStr) = consumeQuoted '"' ('"' : acc) rest
       in go acc' seenTrig' depth' "" afterStr
    -- Semicolon terminates a statement only when outside trigger BEGIN..END blocks
    go acc seenTrig depth wordRev (';' : rest) =
      let (seenTrig', depth') = flushWord wordRev seenTrig depth
       in if depth' == 0
            then T.pack (reverse (';' : acc)) : go [] False 0 "" rest
            else go (';' : acc) seenTrig' depth' "" rest
    go acc seenTrig depth wordRev (c : rest)
      | isIdentChar c = go (c : acc) seenTrig depth (c : wordRev) rest
      | otherwise =
          let (seenTrig', depth') = flushWord wordRev seenTrig depth
           in go (c : acc) seenTrig' depth' "" rest

    consumeQuoted _ acc [] = (acc, [])
    consumeQuoted q acc (c : c2 : rest)
      | c == q && c2 == q = consumeQuoted q (c2 : c : acc) rest
    consumeQuoted q acc (c : rest)
      | c == q = (c : acc, rest)
      | otherwise = consumeQuoted q (c : acc) rest

    consumeBlockComment acc [] = (acc, [])
    consumeBlockComment acc ('*' : '/' : rest) = ('/' : '*' : acc, rest)
    consumeBlockComment acc (c : rest) = consumeBlockComment (c : acc) rest

    hasExecutableSql stmt =
      any
        (\ln -> let s = T.strip ln in not (T.null s) && not ("--" `T.isPrefixOf` s))
        (T.lines stmt)

-- | Executes every statement in a SQLite SQL script sequentially.
execSqliteScript :: Sqlite.Connection -> Text -> IO ()
execSqliteScript conn script = mapM_ (execSqlite conn) (splitSqliteStatements script)

-- | Runs all four mandatory Haskavel SQLite pragmas on an open connection.
applyMandatoryPragmas :: Int -> Sqlite.Connection -> IO ()
applyMandatoryPragmas busyTimeoutMs conn = do
  let clampedMs = max 100 busyTimeoutMs
  execSqlite conn ("PRAGMA busy_timeout = " <> T.pack (show clampedMs) <> ";")
  execSqlite conn "PRAGMA foreign_keys = ON;"
  execSqlite conn "PRAGMA journal_mode = WAL;"
  execSqlite conn "PRAGMA synchronous = NORMAL;"

-- | Executes a parameterized SQLite statement and returns all result rows strictly.
querySqliteRows :: Sqlite.Connection -> Text -> [PersistValue] -> IO [[PersistValue]]
querySqliteRows conn sqlTxt params =
  bracket (Sqlite.prepare conn sqlTxt) Sqlite.finalize $ \stmt -> do
    unless (null params) (Sqlite.bind stmt params)
    collectRows stmt []
  where
    collectRows stmt acc = do
      res <- Sqlite.step stmt
      case res of
        Sqlite.Done -> pure (reverse acc)
        Sqlite.Row -> do
          cols <- Sqlite.columns stmt
          collectRows stmt (cols : acc)

-- | Executes a parameterized SQLite statement ignoring any result rows.
execSqliteParams :: Sqlite.Connection -> Text -> [PersistValue] -> IO ()
execSqliteParams conn sqlTxt params =
  bracket (Sqlite.prepare conn sqlTxt) Sqlite.finalize $ \stmt -> do
    unless (null params) (Sqlite.bind stmt params)
    drain stmt
  where
    drain stmt = do
      res <- Sqlite.step stmt
      case res of
        Sqlite.Done -> pure ()
        Sqlite.Row -> drain stmt

readSingleInt :: Sqlite.Connection -> Text -> IO Int
readSingleInt conn sqlTxt = do
  rows <- querySqliteRows conn sqlTxt []
  case rows of
    [[PersistInt64 n]] -> pure (fromIntegral n)
    _ -> pure 0

readSingleText :: Sqlite.Connection -> Text -> IO Text
readSingleText conn sqlTxt = do
  rows <- querySqliteRows conn sqlTxt []
  case rows of
    [[PersistText t]] -> pure t
    _ -> pure ""

readSqlitePragmaReport :: Sqlite.Connection -> IO SqlitePragmaReport
readSqlitePragmaReport conn = do
  fk <- readSingleInt conn "PRAGMA foreign_keys;"
  jm <- readSingleText conn "PRAGMA journal_mode;"
  syncMode <- readSingleInt conn "PRAGMA synchronous;"
  busy <- readSingleInt conn "PRAGMA busy_timeout;"
  pure
    SqlitePragmaReport
      { pragmaForeignKeys = fk /= 0
      , pragmaJournalMode = T.toLower (T.strip jm)
      , pragmaSynchronous = syncMode
      , pragmaBusyTimeoutMs = busy
      }

readSqlitePragmaReportFromBackend :: SqlBackend -> IO SqlitePragmaReport
readSqlitePragmaReportFromBackend backend = do
  fkRows <- runReaderT (rawSql "PRAGMA foreign_keys" []) backend :: IO [Single Int64]
  jmRows <- runReaderT (rawSql "PRAGMA journal_mode" []) backend :: IO [Single Text]
  syncRows <- runReaderT (rawSql "PRAGMA synchronous" []) backend :: IO [Single Int64]
  busyRows <- runReaderT (rawSql "PRAGMA busy_timeout" []) backend :: IO [Single Int64]
  let fkVal = case fkRows of
        [Single n] -> n /= 0
        _ -> False
      jmVal = case jmRows of
        [Single t] -> T.toLower (T.strip t)
        _ -> ""
      syncVal = case syncRows of
        [Single n] -> fromIntegral n
        _ -> 0
      busyVal = case busyRows of
        [Single n] -> fromIntegral n
        _ -> 0
  pure
    SqlitePragmaReport
      { pragmaForeignKeys = fkVal
      , pragmaJournalMode = jmVal
      , pragmaSynchronous = syncVal
      , pragmaBusyTimeoutMs = busyVal
      }

sqliteVersionText :: Sqlite.Connection -> IO Text
sqliteVersionText conn = readSingleText conn "SELECT sqlite_version();"

openConfiguredSqliteConn :: Text -> Int -> IO Sqlite.Connection
openConfiguredSqliteConn target busyTimeoutMs = do
  conn <- Sqlite.open target
  applyMandatoryPragmas busyTimeoutMs conn `onException` Sqlite.close conn
  pure conn

withSqliteConn :: Text -> Int -> (Sqlite.Connection -> IO a) -> IO a
withSqliteConn target busyTimeoutMs =
  bracket (openConfiguredSqliteConn target busyTimeoutMs) Sqlite.close

noOpLogFunc :: Loc -> LogSource -> LogLevel -> LogStr -> IO ()
noOpLogFunc _ _ _ _ = pure ()

createConfiguredSqlitePool ::
  DatabaseUrl ->
  PoolConfig ->
  Int ->
  IO (Pool SqlBackend)
createConfiguredSqlitePool dbUrl poolCfg busyTimeoutMs =
  createConfiguredSqlitePoolWithLogger dbUrl poolCfg busyTimeoutMs noOpLogFunc

{- | Creates a bounded Pool SqlBackend where every physical SQLite connection runs
applyMandatoryPragmas before entering the pool. Enforces maxConnections = 1 for
:memory: targets so multiple checkouts never observe separate empty databases.
-}
createConfiguredSqlitePoolWithLogger ::
  DatabaseUrl ->
  PoolConfig ->
  Int ->
  (Loc -> LogSource -> LogLevel -> LogStr -> IO ()) ->
  IO (Pool SqlBackend)
createConfiguredSqlitePoolWithLogger dbUrl poolCfg busyTimeoutMs logFn = do
  target <-
    maybe
      (fail "Expected a sqlite: DatabaseUrl when creating a SQLite pool")
      pure
      (sqliteFilePathFromUrl dbUrl)
  let info :: SqliteConnectionInfo
      info = mkSqliteConnectionInfo target
      effectiveMax =
        if isMemorySqliteTarget target
          then 1
          else max 1 poolCfg.maxConnections
      idleSecs = realToFrac poolCfg.idleSeconds :: Double
      createBackend = do
        rawConn <- openConfiguredSqliteConn target busyTimeoutMs
        wrapConnectionInfo info rawConn logFn `onException` Sqlite.close rawConn
      destroyBackend = connClose
      basePoolCfg = defaultPoolConfig createBackend destroyBackend idleSecs effectiveMax
      finalPoolCfg =
        case poolCfg.stripeCount of
          Just n | not (isMemorySqliteTarget target) -> setNumStripes (Just (max 1 n)) basePoolCfg
          _ -> basePoolCfg
  newPool finalPoolCfg

-- | Extracts SQLite error tag and detail from an escaped exception for CLI error handlers.
classifySqliteQueryError :: SomeException -> Maybe (Text, Text)
classifySqliteQueryError ex =
  case fromException @Sqlite.SqliteException ex of
    Nothing -> Nothing
    Just sqErr ->
      let codeTxt = T.pack (show sqErr.seError)
          msgTxt =
            if T.null sqErr.seFunctionName
              then sqErr.seDetails
              else sqErr.seDetails <> " (" <> sqErr.seFunctionName <> ")"
       in Just (codeTxt, msgTxt)
