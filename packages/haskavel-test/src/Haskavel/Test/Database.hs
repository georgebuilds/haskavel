module Haskavel.Test.Database (
  -- * Isolation and configuration
  TestDbIsolation (..),
  TestDbConfig (..),
  defaultTestDbConfig,

  -- * Empty isolated schema (migration and schema-drift testing)
  withEmptyTestSchema,

  -- * Multi-connection migrated isolated test runner
  TestDbEnv (..),
  withIsolatedDbTest,
  withIsolatedTestDb,
  withAdminConn,

  -- * Type-level separated single-connection rollback test runner
  MigratedTestSchema,
  RollbackTestEnv (..),
  withMigratedSchema,
  withRollbackTxTest,
  runRollbackTxTest,

  -- * Zero-Docker SQLite test fixtures
  SqliteTestTarget (..),
  SqliteTestConfig (..),
  defaultSqliteTestConfig,
  withSqliteTestDb,
  withMigratedSqliteSchema,
  withSqliteRollbackTest,

  -- * SQL query counter and N+1 assertions
  QueryRecord (..),
  QueryCounter,
  newQueryCounter,
  resetQueryCounter,
  readExecutedQueries,
  recordRawQuery,
  withQueryCounter,
  assertMaxQueries,
  assertQueryCount,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (bracket, throwIO, uninterruptibleMask_)
import Control.Monad (unless, void, when)
import Control.Monad.Logger (Loc, LogLevel, LogSource, runLoggingT)
import Data.Pool (Pool, destroyAllResources, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Unique (hashUnique, newUnique)
import Database.Persist.Postgresql (SqlBackend, createPostgresqlPool)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Types (Identifier (..))
import GHC.Stack (HasCallStack)
import Haskavel.Auth.Throttle (postgresLoginThrottle)
import Haskavel.Config (
  AuthConfig (..),
  CoreConfig (..),
  DbDialect (..),
  PoolConfig (..),
  SessionDriver (..),
 )
import Haskavel.Config.Secret (
  DatabaseUrl,
  exposeDatabaseUrl,
  mkDatabaseUrl,
  mkSqliteDatabaseUrl,
 )
import Haskavel.Core.App (
  AppEnv (..),
  sessionConfigFromCore,
  throttleConfigFromCore,
 )
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationSource (..),
  applyMigrations,
 )
import Haskavel.Data.Sqlite (
  createConfiguredSqlitePoolWithLogger,
  defaultSqliteBusyTimeoutMs,
  withSqliteConn,
 )
import Haskavel.Data.Tx (TxM)
import Haskavel.Data.Tx.Internal (runRollbackTxOnBackend)
import Haskavel.Test.Fakes (TestHandles, mkTestAppEnv)
import Haskavel.Web.Session (postgresSessionStore)
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Log.FastLogger (LogStr, fromLogStr)
import Test.Hspec (expectationFailure)

data TestDbIsolation
  = IsolatedSchema !Text
  | IsolatedDatabase !Text
  deriving stock (Eq, Show)

data TestDbConfig = TestDbConfig
  { adminDatabaseUrl :: !DatabaseUrl
  , migrationSources :: ![MigrationSource]
  , isolation :: !TestDbIsolation
  , maxConnections :: !Int
  , lockTimeoutMs :: !Int
  }
  deriving stock (Show)

defaultLocalTestUrl :: Text
defaultLocalTestUrl = "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"

resolveDefaultMigrationsDir :: IO FilePath
resolveDefaultMigrationsDir = do
  inHere <- doesDirectoryExist "database/migrations"
  if inHere
    then pure "database/migrations"
    else do
      inStarter <- doesDirectoryExist "starter/database/migrations"
      pure (if inStarter then "starter/database/migrations" else "database/migrations")

{- | Reads TEST_DATABASE_URL, DATABASE_URL, or the default local URL
("postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test").
Default isolation: IsolatedSchema "test_s1_", maxConnections = 4, lockTimeoutMs = 30000.
-}
defaultTestDbConfig :: IO TestDbConfig
defaultTestDbConfig = do
  mTestUrl <- lookupEnv "TEST_DATABASE_URL"
  mDbUrl <- lookupEnv "DATABASE_URL"
  migDir <- resolveDefaultMigrationsDir
  let rawUrl = maybe defaultLocalTestUrl T.pack (mTestUrl <|> mDbUrl)
  pure
    TestDbConfig
      { adminDatabaseUrl = mkDatabaseUrl (TE.encodeUtf8 rawUrl)
      , migrationSources = [MigrationDirectory migDir]
      , isolation = IsolatedSchema "test_s1_"
      , maxConnections = 4
      , lockTimeoutMs = 30000
      }

stripQueryParam :: Text -> Text -> Text
stripQueryParam key url =
  case T.breakOn "?" url of
    (base, "") -> base
    (base, qWithMark) ->
      let prefix = key <> "="
          params = filter (not . (prefix `T.isPrefixOf`)) (T.splitOn "&" (T.drop 1 qWithMark))
       in if null params then base else base <> "?" <> T.intercalate "&" params

isPgUri :: Text -> Bool
isPgUri url = "postgresql://" `T.isPrefixOf` url || "postgres://" `T.isPrefixOf` url

buildScopedConnUrl :: Text -> Text -> Text -> DatabaseUrl
buildScopedConnUrl baseUrl schema appTag =
  if isPgUri baseUrl
    then
      let cleaned = stripQueryParam "options" (stripQueryParam "application_name" baseUrl)
          sep = if "?" `T.isInfixOf` cleaned then "&" else "?"
       in mkDatabaseUrl . TE.encodeUtf8 $
            cleaned
              <> sep
              <> "options=-c%20search_path%3D"
              <> schema
              <> "%2Cpublic&application_name="
              <> appTag
    else
      mkDatabaseUrl . TE.encodeUtf8 $
        baseUrl
          <> " options='-c search_path="
          <> schema
          <> ",public' application_name="
          <> appTag

replaceDatabaseInUrl :: Text -> Text -> Text
replaceDatabaseInUrl baseUrl newDb =
  if isPgUri baseUrl
    then
      let (scheme, afterSchemeWithSep) = T.breakOn "://" baseUrl
          afterScheme = T.drop 3 afterSchemeWithSep
          (authority, pathAndQuery) = T.breakOn "/" afterScheme
          (_, queryPart) = T.breakOn "?" pathAndQuery
       in scheme <> "://" <> authority <> "/" <> newDb <> queryPart
    else
      let filtered = filter (not . ("dbname=" `T.isPrefixOf`)) (T.words baseUrl)
       in T.unwords (filtered <> ["dbname=" <> newDb])

appendAppName :: Text -> Text -> DatabaseUrl
appendAppName baseUrl appTag =
  if isPgUri baseUrl
    then
      let cleaned = stripQueryParam "application_name" baseUrl
          sep = if "?" `T.isInfixOf` cleaned then "&" else "?"
       in mkDatabaseUrl (TE.encodeUtf8 (cleaned <> sep <> "application_name=" <> appTag))
    else mkDatabaseUrl (TE.encodeUtf8 (baseUrl <> " application_name=" <> appTag))

withEmptyTestTarget ::
  TestDbConfig ->
  (Text -> Text -> MigrationConfig -> DatabaseUrl -> IO a) ->
  IO a
withEmptyTestTarget cfg action = do
  let baseUrl = TE.decodeUtf8Lenient (exposeDatabaseUrl cfg.adminDatabaseUrl)
      adminClean = mkDatabaseUrl (TE.encodeUtf8 (stripQueryParam "application_name" baseUrl))
      withConn :: (PG.Connection -> IO b) -> IO b
      withConn f = bracket (PG.connectPostgreSQL (exposeDatabaseUrl adminClean)) PG.close f
  case cfg.isolation of
    IsolatedSchema prefix -> do
      let create = withConn $ \conn -> do
            uniq <- hashUnique <$> newUnique
            [PG.Only pid] <- PG.query_ conn "SELECT pg_backend_pid()" :: IO [PG.Only Int]
            let schema = T.toLower (prefix <> T.pack (show pid) <> "_" <> T.pack (show uniq))
            void $ PG.execute conn "CREATE SCHEMA ?" (PG.Only (Identifier schema))
            pure schema
          dropSchema schema =
            uninterruptibleMask_ . withConn $ \conn ->
              void $ PG.execute conn "DROP SCHEMA IF EXISTS ? CASCADE" (PG.Only (Identifier schema))
      bracket create dropSchema $ \schema -> do
        let appTag = "haskavel-" <> schema
            migCfg =
              MigrationConfig
                { databaseUrl = adminClean
                , migrationSources = cfg.migrationSources
                , targetSchema = schema
                , lockTimeoutMs = cfg.lockTimeoutMs
                }
            scoped = buildScopedConnUrl baseUrl schema appTag
        action schema appTag migCfg scoped
    IsolatedDatabase prefix -> do
      let create = withConn $ \conn -> do
            uniq <- hashUnique <$> newUnique
            [PG.Only pid] <- PG.query_ conn "SELECT pg_backend_pid()" :: IO [PG.Only Int]
            let dbName = T.toLower (prefix <> T.pack (show pid) <> "_" <> T.pack (show uniq))
            void $ PG.execute conn "CREATE DATABASE ?" (PG.Only (Identifier dbName))
            pure dbName
          dropDatabase dbName =
            uninterruptibleMask_ . withConn $ \conn -> do
              _ <-
                PG.query
                  conn
                  "SELECT pg_terminate_backend(pid) FROM pg_stat_activity WHERE datname = ? AND pid <> pg_backend_pid()"
                  (PG.Only dbName) ::
                  IO [PG.Only Bool]
              void $ PG.execute conn "DROP DATABASE IF EXISTS ?" (PG.Only (Identifier dbName))
      bracket create dropDatabase $ \dbName -> do
        let appTag = "haskavel-" <> dbName
            dbUrlText = replaceDatabaseInUrl (stripQueryParam "application_name" baseUrl) dbName
            dbUrl = mkDatabaseUrl (TE.encodeUtf8 dbUrlText)
            migCfg =
              MigrationConfig
                { databaseUrl = dbUrl
                , migrationSources = cfg.migrationSources
                , targetSchema = "public"
                , lockTimeoutMs = cfg.lockTimeoutMs
                }
            scoped = appendAppName dbUrlText appTag
        action dbName appTag migCfg scoped

{- | Creates an empty isolated schema (or database when configured) without applying migrations
and without wrapping in a transaction. Cleans up via DROP SCHEMA ... CASCADE in bracket.
-}
withEmptyTestSchema ::
  TestDbConfig ->
  (MigrationConfig -> DatabaseUrl -> IO a) ->
  IO a
withEmptyTestSchema cfg specBody =
  withEmptyTestTarget cfg (\_ _ migCfg scoped -> specBody migCfg scoped)

data TestDbEnv = TestDbEnv
  { schemaName :: !Text
  , appName :: !Text
  , adminUrl :: !DatabaseUrl
  , scopedUrl :: !DatabaseUrl
  , migrationCfg :: !MigrationConfig
  , dbPool :: !(Pool SqlBackend)
  , appEnv :: !AppEnv
  , testHandles :: !TestHandles
  , queryCounter :: !QueryCounter
  }

withIsolatedDbTest :: TestDbConfig -> (TestDbEnv -> IO a) -> IO a
withIsolatedDbTest cfg specBody =
  withEmptyTestTarget cfg $ \targetName appTag migCfg scoped -> do
    migRes <- applyMigrations migCfg
    either throwIO (const (pure ())) migRes
    counter <- newQueryCounter
    let poolSize = max 1 cfg.maxConnections
    bracket
      (runLoggingT (createPostgresqlPool (exposeDatabaseUrl scoped) poolSize) (sqlLogCallback counter))
      destroyAllResources
      $ \pool -> do
        (baseEnv, handles) <- mkTestAppEnv
        let updatedCoreCfg =
              CoreConfig
                { appEnv = baseEnv.config.appEnv
                , appName = baseEnv.config.appName
                , appBaseUrl = baseEnv.config.appBaseUrl
                , server = baseEnv.config.server
                , dbDialect = DbPostgres
                , databaseUrl = scoped
                , dbBusyTimeoutMs = baseEnv.config.dbBusyTimeoutMs
                , allowSqliteInProduction = False
                , sessionSecret = baseEnv.config.sessionSecret
                , assetVersion = baseEnv.config.assetVersion
                , pool =
                    PoolConfig
                      { maxConnections = poolSize
                      , idleSeconds = baseEnv.config.pool.idleSeconds
                      , stripeCount = baseEnv.config.pool.stripeCount
                      }
                , logLevel = baseEnv.config.logLevel
                , auth = baseEnv.config.auth {sessionDriver = SessionDriverPostgres}
                , mail = baseEnv.config.mail
                , queue = baseEnv.config.queue
                , schedule = baseEnv.config.schedule
                , cache = baseEnv.config.cache
                , rateLimit = baseEnv.config.rateLimit
                , allowLocalStateInProduction = baseEnv.config.allowLocalStateInProduction
                , observability = baseEnv.config.observability
                }
            pgSessions = postgresSessionStore pool baseEnv.clock (sessionConfigFromCore updatedCoreCfg)
            pgThrottle = postgresLoginThrottle pool baseEnv.clock (throttleConfigFromCore updatedCoreCfg)
            env =
              AppEnv
                { config = updatedCoreCfg
                , dbPool = Just pool
                , clock = baseEnv.clock
                , logger = baseEnv.logger
                , mailer = baseEnv.mailer
                , storage = baseEnv.storage
                , sessionStore = pgSessions
                , passwordHasher = baseEnv.passwordHasher
                , loginThrottle = pgThrottle
                , cache = baseEnv.cache
                , rateLimiter = baseEnv.rateLimiter
                , tracer = baseEnv.tracer
                , metrics = baseEnv.metrics
                , principalLoader = baseEnv.principalLoader
                , shutdown = baseEnv.shutdown
                , assetVersion = baseEnv.assetVersion
                }
        specBody
          TestDbEnv
            { schemaName = targetName
            , appName = appTag
            , adminUrl = migCfg.databaseUrl
            , scopedUrl = scoped
            , migrationCfg = migCfg
            , dbPool = pool
            , appEnv = env
            , testHandles = handles
            , queryCounter = counter
            }

withIsolatedTestDb :: Int -> (TestDbEnv -> IO a) -> IO a
withIsolatedTestDb maxConns specBody = do
  cfg <- defaultTestDbConfig
  withIsolatedDbTest
    TestDbConfig
      { adminDatabaseUrl = cfg.adminDatabaseUrl
      , migrationSources = cfg.migrationSources
      , isolation = cfg.isolation
      , maxConnections = max 1 maxConns
      , lockTimeoutMs = cfg.lockTimeoutMs
      }
    specBody

withAdminConn :: TestDbEnv -> (PG.Connection -> IO a) -> IO a
withAdminConn tenv action =
  bracket (PG.connectPostgreSQL (exposeDatabaseUrl tenv.scopedUrl)) PG.close action

{- | Opaque handle to a pre-migrated isolated schema with a single dedicated connection
reserved for rollback-scoped tests.
-}
data MigratedTestSchema = MigratedTestSchema
  { migratedSchemaName :: !Text
  , migratedPool :: !(Pool SqlBackend)
  , migratedQueryCounter :: !QueryCounter
  }

-- | Environment passed to rollback-scoped tests. Intentionally omits Pool SqlBackend and AppEnv.
data RollbackTestEnv = RollbackTestEnv
  { rollbackSchemaName :: !Text
  , rollbackQueryCounter :: !QueryCounter
  , rollbackTestHandles :: !TestHandles
  }

withMigratedSchema :: TestDbConfig -> (MigratedTestSchema -> IO a) -> IO a
withMigratedSchema cfg specBody =
  withEmptyTestTarget cfg $ \targetName _ migCfg scoped -> do
    migRes <- applyMigrations migCfg
    either throwIO (const (pure ())) migRes
    counter <- newQueryCounter
    bracket
      (runLoggingT (createPostgresqlPool (exposeDatabaseUrl scoped) 1) (sqlLogCallback counter))
      destroyAllResources
      $ \pool ->
        specBody
          MigratedTestSchema
            { migratedSchemaName = targetName
            , migratedPool = pool
            , migratedQueryCounter = counter
            }

runRollbackTxTest :: MigratedTestSchema -> (RollbackTestEnv -> TxM a) -> IO a
runRollbackTxTest schema action = do
  (_, handles) <- mkTestAppEnv
  let renv =
        RollbackTestEnv
          { rollbackSchemaName = schema.migratedSchemaName
          , rollbackQueryCounter = schema.migratedQueryCounter
          , rollbackTestHandles = handles
          }
  withResource schema.migratedPool $ \backend ->
    runRollbackTxOnBackend backend (action renv)

withRollbackTxTest :: TestDbConfig -> (RollbackTestEnv -> TxM a) -> IO a
withRollbackTxTest cfg action =
  withMigratedSchema cfg (\schema -> runRollbackTxTest schema action)

-- * Zero-Docker SQLite test fixtures

data SqliteTestTarget
  = SqliteTempFile
  | SqliteInMemory
  deriving stock (Eq, Show)

data SqliteTestConfig = SqliteTestConfig
  { sqliteMigrationSources :: ![MigrationSource]
  , sqliteTarget :: !SqliteTestTarget
  , sqliteMaxConnections :: !Int
  , sqliteBusyTimeoutMs :: !Int
  }
  deriving stock (Show)

defaultSqliteTestConfig :: IO SqliteTestConfig
defaultSqliteTestConfig = do
  migDir <- resolveDefaultMigrationsDir
  pure
    SqliteTestConfig
      { sqliteMigrationSources = [MigrationDirectory migDir]
      , sqliteTarget = SqliteTempFile
      , sqliteMaxConnections = 2
      , sqliteBusyTimeoutMs = defaultSqliteBusyTimeoutMs
      }

withSqliteTestTarget ::
  SqliteTestConfig ->
  (Text -> DatabaseUrl -> MigrationConfig -> IO a) ->
  IO a
withSqliteTestTarget cfg action =
  case cfg.sqliteTarget of
    SqliteTempFile ->
      withSystemTempDirectory "haskavel-sqlite-test" $ \tmpDir -> do
        let dbPath = tmpDir </> "test.sqlite"
            dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
            migCfg =
              MigrationConfig
                { databaseUrl = dbUrl
                , migrationSources = cfg.sqliteMigrationSources
                , targetSchema = "main"
                , lockTimeoutMs = max 1000 cfg.sqliteBusyTimeoutMs
                }
        action "main" dbUrl migCfg
    SqliteInMemory -> do
      uniq <- hashUnique <$> newUnique
      let memUri = "file:lh_mem_" <> T.pack (show uniq) <> "?mode=memory&cache=shared"
          dbUrl = mkSqliteDatabaseUrl memUri
          migCfg =
            MigrationConfig
              { databaseUrl = dbUrl
              , migrationSources = cfg.sqliteMigrationSources
              , targetSchema = "main"
              , lockTimeoutMs = max 1000 cfg.sqliteBusyTimeoutMs
              }
      -- Hold an idle anchor connection so the named shared-cache in-memory DB stays alive
      -- across applyMigrations and pool creation, and is freed cleanly on bracket exit.
      withSqliteConn memUri cfg.sqliteBusyTimeoutMs $ \_anchor ->
        action "main" dbUrl migCfg

-- | Disposable migrated SQLite database with full TestDbEnv, AppEnv, and QueryCounter.
withSqliteTestDb :: SqliteTestConfig -> (TestDbEnv -> IO a) -> IO a
withSqliteTestDb cfg specBody =
  withSqliteTestTarget cfg $ \schemaName dbUrl migCfg -> do
    migRes <- applyMigrations migCfg
    either throwIO (const (pure ())) migRes
    counter <- newQueryCounter
    let poolSize =
          case cfg.sqliteTarget of
            SqliteInMemory -> 1
            SqliteTempFile -> max 1 cfg.sqliteMaxConnections
        poolCfg = PoolConfig {maxConnections = poolSize, idleSeconds = 30, stripeCount = Nothing}
    bracket
      (createConfiguredSqlitePoolWithLogger dbUrl poolCfg cfg.sqliteBusyTimeoutMs (sqlLogCallback counter))
      destroyAllResources
      $ \pool -> do
        (baseEnv, handles) <- mkTestAppEnv
        let updatedCoreCfg =
              CoreConfig
                { appEnv = baseEnv.config.appEnv
                , appName = baseEnv.config.appName
                , appBaseUrl = baseEnv.config.appBaseUrl
                , server = baseEnv.config.server
                , dbDialect = DbSqlite
                , databaseUrl = dbUrl
                , dbBusyTimeoutMs = cfg.sqliteBusyTimeoutMs
                , allowSqliteInProduction = False
                , sessionSecret = baseEnv.config.sessionSecret
                , assetVersion = baseEnv.config.assetVersion
                , pool = poolCfg
                , logLevel = baseEnv.config.logLevel
                , auth = baseEnv.config.auth {sessionDriver = SessionDriverPostgres}
                , mail = baseEnv.config.mail
                , queue = baseEnv.config.queue
                , schedule = baseEnv.config.schedule
                , cache = baseEnv.config.cache
                , rateLimit = baseEnv.config.rateLimit
                , allowLocalStateInProduction = baseEnv.config.allowLocalStateInProduction
                , observability = baseEnv.config.observability
                }
            sqlSessions = postgresSessionStore pool baseEnv.clock (sessionConfigFromCore updatedCoreCfg)
            sqlThrottle = postgresLoginThrottle pool baseEnv.clock (throttleConfigFromCore updatedCoreCfg)
            env =
              AppEnv
                { config = updatedCoreCfg
                , dbPool = Just pool
                , clock = baseEnv.clock
                , logger = baseEnv.logger
                , mailer = baseEnv.mailer
                , storage = baseEnv.storage
                , sessionStore = sqlSessions
                , passwordHasher = baseEnv.passwordHasher
                , loginThrottle = sqlThrottle
                , cache = baseEnv.cache
                , rateLimiter = baseEnv.rateLimiter
                , tracer = baseEnv.tracer
                , metrics = baseEnv.metrics
                , principalLoader = baseEnv.principalLoader
                , shutdown = baseEnv.shutdown
                , assetVersion = baseEnv.assetVersion
                }
        specBody
          TestDbEnv
            { schemaName = schemaName
            , appName = "haskavel-sqlite-test"
            , adminUrl = dbUrl
            , scopedUrl = dbUrl
            , migrationCfg = migCfg
            , dbPool = pool
            , appEnv = env
            , testHandles = handles
            , queryCounter = counter
            }

-- | Pre-migrated single-connection SQLite handle for fast per-example rollback tests.
withMigratedSqliteSchema :: SqliteTestConfig -> (MigratedTestSchema -> IO a) -> IO a
withMigratedSqliteSchema cfg specBody =
  withSqliteTestTarget cfg $ \schemaName dbUrl migCfg -> do
    migRes <- applyMigrations migCfg
    either throwIO (const (pure ())) migRes
    counter <- newQueryCounter
    let poolCfg = PoolConfig {maxConnections = 1, idleSeconds = 30, stripeCount = Nothing}
    bracket
      (createConfiguredSqlitePoolWithLogger dbUrl poolCfg cfg.sqliteBusyTimeoutMs (sqlLogCallback counter))
      destroyAllResources
      $ \pool ->
        specBody
          MigratedTestSchema
            { migratedSchemaName = schemaName
            , migratedPool = pool
            , migratedQueryCounter = counter
            }

-- | One-shot rollback-scoped SQLite test (wraps action in BEGIN IMMEDIATE ... ROLLBACK).
withSqliteRollbackTest :: SqliteTestConfig -> (RollbackTestEnv -> TxM a) -> IO a
withSqliteRollbackTest cfg action =
  withMigratedSqliteSchema cfg (\schema -> runRollbackTxTest schema action)

-- * SQL query capture and N+1 assertions

data QueryRecord = QueryRecord
  { querySql :: !Text
  , queryParams :: !Text
  }
  deriving stock (Eq, Show)

newtype QueryCounter = QueryCounter
  { queryRecordsVar :: TVar [QueryRecord]
  }

newQueryCounter :: IO QueryCounter
newQueryCounter = QueryCounter <$> newTVarIO []

resetQueryCounter :: QueryCounter -> IO ()
resetQueryCounter counter = atomically (writeTVar counter.queryRecordsVar [])

readExecutedQueries :: QueryCounter -> IO [QueryRecord]
readExecutedQueries counter = readTVarIO counter.queryRecordsVar

recordRawQuery :: QueryCounter -> Text -> Text -> IO ()
recordRawQuery counter sqlTxt paramsTxt =
  unless (isTxControlSql sqlTxt) $
    atomically (modifyTVar' counter.queryRecordsVar (<> [QueryRecord sqlTxt paramsTxt]))

isTxControlSql :: Text -> Bool
isTxControlSql raw =
  let upper = T.toUpper (T.strip raw)
   in any
        (`T.isPrefixOf` upper)
        [ "BEGIN"
        , "COMMIT"
        , "ROLLBACK"
        , "SAVEPOINT"
        , "RELEASE SAVEPOINT"
        , "SET TRANSACTION"
        , "DEALLOCATE"
        , "PRAGMA"
        ]

sqlLogCallback :: QueryCounter -> Loc -> LogSource -> LogLevel -> LogStr -> IO ()
sqlLogCallback counter _ logSource _ logStr =
  when (logSource == "SQL") $ do
    let rendered = TE.decodeUtf8Lenient (fromLogStr logStr)
        (sqlPart, paramsPart) = splitSqlAndParams rendered
    recordRawQuery counter sqlPart paramsPart

splitSqlAndParams :: Text -> (Text, Text)
splitSqlAndParams rendered =
  case T.breakOnEnd "; [" rendered of
    ("", _) -> (T.strip rendered, "")
    (prefixWithDelim, rest) ->
      (T.strip (T.dropEnd 3 prefixWithDelim), "[" <> T.strip rest)

withQueryCounter :: QueryCounter -> IO a -> IO (a, [QueryRecord])
withQueryCounter counter action = do
  resetQueryCounter counter
  res <- action
  queries <- readExecutedQueries counter
  pure (res, queries)

formatQueryDump :: [QueryRecord] -> String
formatQueryDump queries =
  unlines
    [ "  "
        <> show idx
        <> ". "
        <> T.unpack q.querySql
        <> (if T.null q.queryParams then "" else "  -- params: " <> T.unpack q.queryParams)
    | (idx, q) <- zip [1 :: Int ..] queries
    ]

assertMaxQueries :: HasCallStack => QueryCounter -> Int -> IO a -> IO a
assertMaxQueries counter maxAllowed action = do
  (res, queries) <- withQueryCounter counter action
  when (length queries > maxAllowed) $
    expectationFailure
      ( "Expected at most "
          <> show maxAllowed
          <> " SQL queries, but executed "
          <> show (length queries)
          <> ":\n"
          <> formatQueryDump queries
      )
  pure res

assertQueryCount :: HasCallStack => QueryCounter -> Int -> IO a -> IO a
assertQueryCount counter expectedCount action = do
  (res, queries) <- withQueryCounter counter action
  when (length queries /= expectedCount) $
    expectationFailure
      ( "Expected exactly "
          <> show expectedCount
          <> " SQL queries, but executed "
          <> show (length queries)
          <> ":\n"
          <> formatQueryDump queries
      )
  pure res
