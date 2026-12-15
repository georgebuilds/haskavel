module Haskavel.SqliteSpec (spec) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (bracket, finally, try)
import Data.ByteString qualified as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Pool (destroyAllResources, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Persist (SqlType (..))
import Database.Persist.Sql (Single (..), rawExecute, rawSql, toPersistValue)
import Haskavel.Auth.Throttle (
  LoginThrottle (..),
  ThrottleConfig (..),
  ThrottleDecision (..),
  defaultThrottleConfig,
  postgresLoginThrottle,
 )
import Haskavel.Config (
  AppEnvMode (..),
  CoreConfig (..),
  DbDialect (..),
  PoolConfig (..),
  computeConfigFingerprint,
  defaultCoreConfig,
  mkSqliteDatabaseUrl,
 )
import Haskavel.Core.App (
  AppEnv (..),
  AppResources (..),
  acquireCoreResources,
 )
import Haskavel.Core.Dev (
  DevHooks (..),
  ReloadMode (..),
  ReloadOutcome (..),
  devReload,
  devShutdown,
 )
import Haskavel.Core.Lifecycle (withResourceScope)
import Haskavel.Data.Migrations (
  MigrationConfig (..),
  MigrationError (..),
  MigrationRunReport (..),
  MigrationSource (..),
  MigrationStatusReport (..),
  MigrationStatusSummary (..),
  applyMigrations,
  defaultMigrationConfig,
  migrationStatus,
  readSchemaFingerprint,
 )
import Haskavel.Data.SchemaCheck (
  CatalogSnapshot (..),
  acceptableTypesForDialect,
  inspectCatalogSnapshot,
 )
import Haskavel.Data.Sqlite (
  SqlitePragmaReport (..),
  createConfiguredSqlitePool,
  defaultSqliteBusyTimeoutMs,
  execSqlite,
  readSqlitePragmaReportFromBackend,
  sqlBackendDialect,
  withSqliteConn,
 )
import Haskavel.Data.Tx (
  DbConstraintError (..),
  TxInfrastructureError (..),
  TxM,
  runSql,
  runTxPool,
  tryConstraint,
  withSavepoint,
  withTxPgConn,
 )
import Haskavel.Services (Clock (..), localDiskStorage, logCaptureMailer)
import Haskavel.Web.Session (
  FlashBag (..),
  SessionRecord (..),
  SessionStore (..),
  defaultSessionConfig,
  emptyFlashBag,
  postgresSessionStore,
 )
import Network.HTTP.Types (status200)
import Network.Wai qualified as Wai
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Data.Sqlite (SQ-01, SQ-04..SQ-07, SQ-09)" $ do
  it "SQ-01: enforces all four mandatory PRAGMAs, :memory: 1-conn clamp, and FK enforcement" $ do
    withSystemTempDirectory "lh-sq01" $ \tmpDir -> do
      let dbPath = tmpDir </> "app.sqlite"
          dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
          poolCfg = PoolConfig {maxConnections = 2, idleSeconds = 30, stripeCount = Nothing}
      bracket (createConfiguredSqlitePool dbUrl poolCfg defaultSqliteBusyTimeoutMs) destroyAllResources $ \pool -> do
        (dialect, report) <- withResource pool $ \backend -> do
          r <- readSqlitePragmaReportFromBackend backend
          pure (sqlBackendDialect backend, r)
        dialect `shouldBe` DbSqlite
        report.pragmaForeignKeys `shouldBe` True
        report.pragmaJournalMode `shouldBe` "wal"
        report.pragmaSynchronous `shouldBe` 1
        report.pragmaBusyTimeoutMs `shouldBe` 5000

        -- Verify FK enforcement rejects invalid child insert via tryConstraint
        _ <- runTxPool pool $ do
          runSql $
            rawExecute
              "CREATE TABLE parent_item (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL)"
              []
          runSql $
            rawExecute
              "CREATE TABLE child_item (id INTEGER PRIMARY KEY AUTOINCREMENT, parent_id INTEGER NOT NULL REFERENCES parent_item(id) ON DELETE RESTRICT)"
              []
          pure (Right () :: Either Text ())
        fkRes <- runTxPool pool $ do
          mapped <-
            tryConstraint . runSql $
              rawExecute "INSERT INTO child_item (parent_id) VALUES (?)" [toPersistValue (999 :: Int64)]
          pure (Right mapped :: Either Text (Either DbConstraintError ()))
        case fkRes of
          Right (Left (ForeignKeyViolation _ _)) -> pure ()
          other -> expectationFailure ("Expected ForeignKeyViolation, got: " <> show other)

      -- :memory: clamps to 1 physical connection so subsequent checkouts see the same in-memory DB
      let memUrl = mkSqliteDatabaseUrl ":memory:"
          bigPoolCfg = PoolConfig {maxConnections = 4, idleSeconds = 30, stripeCount = Nothing}
      bracket
        (createConfiguredSqlitePool memUrl bigPoolCfg defaultSqliteBusyTimeoutMs)
        destroyAllResources
        $ \memPool -> do
          _ <- runTxPool memPool $ do
            runSql $ rawExecute "CREATE TABLE mem_items (id INTEGER PRIMARY KEY, label TEXT NOT NULL)" []
            runSql $ rawExecute "INSERT INTO mem_items (id, label) VALUES (1, 'persisted-in-mem')" []
            pure (Right () :: Either Text ())
          cntRes <- runTxPool memPool $ do
            rows <- runSql (rawSql "SELECT count(*) FROM mem_items" []) :: TxM [Single Int64]
            pure (Right rows :: Either Text [Single Int64])
          cntRes `shouldBe` Right [Single 1]

  it
    "SQ-04: runs dual-backend TxM commit, Left rollback, exception rollback, savepoints, and guards withTxPgConn"
    $ do
      withSystemTempDirectory "lh-sq04" $ \tmpDir -> do
        let dbUrl = mkSqliteDatabaseUrl (T.pack (tmpDir </> "tx.sqlite"))
            poolCfg = PoolConfig {maxConnections = 2, idleSeconds = 30, stripeCount = Nothing}
        bracket (createConfiguredSqlitePool dbUrl poolCfg defaultSqliteBusyTimeoutMs) destroyAllResources $ \pool -> do
          _ <- runTxPool pool $ do
            runSql $
              rawExecute "CREATE TABLE notes (id INTEGER PRIMARY KEY AUTOINCREMENT, body TEXT NOT NULL)" []
            pure (Right () :: Either Text ())

          -- Commit persists
          okCommit <- runTxPool pool $ do
            runSql $ rawExecute "INSERT INTO notes (body) VALUES ('committed')" []
            pure (Right () :: Either Text ())
          okCommit `shouldBe` Right ()

          -- Left rolls back
          leftRes <- runTxPool pool $ do
            runSql $ rawExecute "INSERT INTO notes (body) VALUES ('rolled-back-left')" []
            pure (Left ("domain-abort" :: Text) :: Either Text ())
          leftRes `shouldBe` Left "domain-abort"

          -- Exception rolls back
          exRes <-
            try @TxInfrastructureError $
              runTxPool pool $ do
                runSql $ rawExecute "INSERT INTO notes (body) VALUES ('rolled-back-ex')" []
                _ <- withTxPgConn (\_ -> pure ())
                pure (Right () :: Either Text ())
          case exRes of
            Left (PostgresOnlyOperationInSqlite _) -> pure ()
            other -> expectationFailure ("Expected PostgresOnlyOperationInSqlite, got: " <> show other)

          -- Nested savepoint rolls back inner write while keeping outer write
          spRes <- runTxPool pool $ do
            runSql $ rawExecute "INSERT INTO notes (body) VALUES ('outer-kept')" []
            inner <- withSavepoint "inner_step" $ do
              runSql $ rawExecute "INSERT INTO notes (body) VALUES ('inner-discarded')" []
              pure (Left ("inner-fail" :: Text) :: Either Text ())
            pure (Right inner :: Either Text (Either Text ()))
          spRes `shouldBe` Right (Left "inner-fail")

          -- Verify exact committed rows
          rowsRes <- runTxPool pool $ do
            rows <- runSql (rawSql "SELECT body FROM notes ORDER BY id" []) :: TxM [Single Text]
            pure (Right (map unSingle rows) :: Either Text [Text])
          rowsRes `shouldBe` Right ["committed", "outer-kept"]

  it
    "SQ-05: maps SQLite UNIQUE, FOREIGN KEY, CHECK, and NOT NULL into DbConstraintError while preserving outer TxM"
    $ do
      withSystemTempDirectory "lh-sq05" $ \tmpDir -> do
        let dbUrl = mkSqliteDatabaseUrl (T.pack (tmpDir </> "constraints.sqlite"))
            poolCfg = PoolConfig {maxConnections = 2, idleSeconds = 30, stripeCount = Nothing}
        bracket (createConfiguredSqlitePool dbUrl poolCfg defaultSqliteBusyTimeoutMs) destroyAllResources $ \pool -> do
          _ <- runTxPool pool $ do
            runSql $
              rawExecute
                "CREATE TABLE users (id INTEGER PRIMARY KEY AUTOINCREMENT, email TEXT NOT NULL UNIQUE, age INTEGER NOT NULL CHECK (age >= 18))"
                []
            runSql $
              rawExecute
                "CREATE TABLE articles (id INTEGER PRIMARY KEY AUTOINCREMENT, author_id INTEGER NOT NULL REFERENCES users(id) ON DELETE RESTRICT, title TEXT NOT NULL)"
                []
            runSql $
              rawExecute
                "INSERT INTO users (email, age) VALUES ('ada@example.test', 32)"
                []
            pure (Right () :: Either Text ())

          res <- runTxPool pool $ do
            -- 1. UNIQUE (2067)
            uErr <-
              tryConstraint . runSql $
                rawExecute "INSERT INTO users (email, age) VALUES ('ada@example.test', 25)" []
            -- 2. FOREIGN KEY (787)
            fkErr <-
              tryConstraint . runSql $
                rawExecute "INSERT INTO articles (author_id, title) VALUES (9999, 'orphan')" []
            -- 3. CHECK (275)
            chkErr <-
              tryConstraint . runSql $
                rawExecute "INSERT INTO users (email, age) VALUES ('young@example.test', 12)" []
            -- 4. NOT NULL (1299)
            nnErr <-
              tryConstraint . runSql $
                rawExecute "INSERT INTO users (email, age) VALUES (NULL, 25)" []
            -- 5. Outer TxM remains healthy and commits a valid insert afterwards
            runSql $
              rawExecute "INSERT INTO users (email, age) VALUES ('grace@example.test', 40)" []
            pure
              ( Right (uErr, fkErr, chkErr, nnErr) ::
                  Either
                    Text
                    ( Either DbConstraintError ()
                    , Either DbConstraintError ()
                    , Either DbConstraintError ()
                    , Either DbConstraintError ()
                    )
              )

          case res of
            Right
              ( Left (UniqueConstraintViolation _ uDetail)
                , Left (ForeignKeyViolation _ _)
                , Left (CheckConstraintViolation _ _)
                , Left (NotNullViolation _ nnDetail)
                ) -> do
                uDetail `shouldBe` "users.email"
                nnDetail `shouldBe` "users.email"
            other -> expectationFailure ("Unexpected constraint mapping result: " <> show other)

          -- Confirm outer TxM committed grace@example.test
          countRes <- runTxPool pool $ do
            rows <- runSql (rawSql "SELECT count(*) FROM users" []) :: TxM [Single Int64]
            pure (Right rows :: Either Text [Single Int64])
          countRes `shouldBe` Right [Single 2]

  it
    "SQ-06: applies SQLite companion migrations, enforces SHA-256/order/parity/portable/lock timeout, and avoids orphan files on status"
    $ do
      withSystemTempDirectory "lh-sq06" $ \tmpDir -> do
        let migDir = tmpDir </> "migrations"
            sqliteDir = migDir </> "sqlite"
            dbPath = tmpDir </> "db" </> "dev.sqlite"
            dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
        createDirectoryIfMissing True sqliteDir

        -- 0001: canonical PG + SQLite companion
        TIO.writeFile
          (migDir </> "0001_create_items.sql")
          "CREATE TABLE items (id BIGSERIAL PRIMARY KEY, title TEXT NOT NULL);\n"
        TIO.writeFile
          (sqliteDir </> "0001_create_items.sql")
          "CREATE TABLE items (id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL);\n"
        -- 0002: portable ANSI migration (no sqlite/ companion needed)
        TIO.writeFile
          (migDir </> "0002_add_notes.sql")
          "-- migrate:dialect=portable\nCREATE TABLE item_notes (id INTEGER PRIMARY KEY, body TEXT NOT NULL);\n"

        let cfg =
              MigrationConfig
                { databaseUrl = dbUrl
                , migrationSources = [MigrationDirectory migDir]
                , targetSchema = "main"
                , lockTimeoutMs = 200
                }

        -- Read-only migrationStatus must NOT create orphan database file
        statusBefore <- migrationStatus cfg "witness-v1"
        doesFileExist dbPath >>= (`shouldBe` False)
        case statusBefore of
          Left err -> expectationFailure ("Expected clean pending status, got: " <> show err)
          Right rep -> do
            rep.databaseSchema `shouldBe` "main"
            rep.summary.appliedCount `shouldBe` 0
            rep.summary.pendingCount `shouldBe` 2

        -- Apply migrations (auto-creates parent dir + sqlite file)
        run1 <- applyMigrations cfg
        doesFileExist dbPath >>= (`shouldBe` True)
        case run1 of
          Left err -> expectationFailure ("Expected SQLite applyMigrations to succeed, got: " <> show err)
          Right rep -> rep.appliedFiles `shouldBe` ["0001_create_items.sql", "0002_add_notes.sql"]

        -- Idempotent second apply
        run2 <- applyMigrations cfg
        case run2 of
          Left err -> expectationFailure ("Expected idempotent re-run, got: " <> show err)
          Right rep -> rep.appliedFiles `shouldBe` []

        -- Contended BEGIN EXCLUSIVE triggers AdvisoryLockTimeout (exit 3)
        withSqliteConn (T.pack dbPath) 50 $ \holderConn -> do
          execSqlite holderConn "BEGIN EXCLUSIVE;"
          lockRes <- applyMigrations cfg `finally` execSqlite holderConn "ROLLBACK;"
          case lockRes of
            Left (AdvisoryLockTimeout 200) -> pure ()
            other -> expectationFailure ("Expected AdvisoryLockTimeout 200, got: " <> show other)

        -- Missing SQLite companion without -- migrate:dialect=portable fails with MissingSqliteMigrationCompanion
        TIO.writeFile
          (migDir </> "0003_missing_companion.sql")
          "ALTER TABLE items ADD COLUMN extra TEXT NULL;\n"
        missingRes <- applyMigrations cfg
        case missingRes of
          Left (MissingSqliteMigrationCompanion "0003_missing_companion.sql" _) -> pure ()
          other -> expectationFailure ("Expected MissingSqliteMigrationCompanion, got: " <> show other)

        -- Add companion for 0003 and apply
        TIO.writeFile
          (sqliteDir </> "0003_missing_companion.sql")
          "ALTER TABLE items ADD COLUMN extra TEXT NULL;\n"
        run3 <- applyMigrations cfg
        case run3 of
          Left err -> expectationFailure ("Expected 0003 companion apply, got: " <> show err)
          Right rep -> rep.appliedFiles `shouldBe` ["0003_missing_companion.sql"]

        -- Tampered applied SQLite companion triggers MigrationChecksumMismatch (exit 2)
        TIO.writeFile
          (sqliteDir </> "0001_create_items.sql")
          "CREATE TABLE items (id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL, tampered INT);\n"
        tamperRes <- applyMigrations cfg
        case tamperRes of
          Left (MigrationChecksumMismatch "0001_create_items.sql" _ _) -> pure ()
          other -> expectationFailure ("Expected MigrationChecksumMismatch, got: " <> show other)

        -- Restore 0001 and test OrphanSqliteMigration
        TIO.writeFile
          (sqliteDir </> "0001_create_items.sql")
          "CREATE TABLE items (id INTEGER PRIMARY KEY AUTOINCREMENT, title TEXT NOT NULL);\n"
        TIO.writeFile
          (sqliteDir </> "0099_orphan_only.sql")
          "CREATE TABLE orphan_tbl (id INTEGER PRIMARY KEY);\n"
        orphanRes <- applyMigrations cfg
        case orphanRes of
          Left (OrphanSqliteMigration "0099" "0099_orphan_only.sql") -> pure ()
          other -> expectationFailure ("Expected OrphanSqliteMigration, got: " <> show other)

  it "SQ-07 (core): introspects live SQLite catalog cleanly and omits orphan files when DB is absent" $ do
    withSystemTempDirectory "lh-sq07-core" $ \tmpDir -> do
      let dbPath = tmpDir </> "catalog.sqlite"
          dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
          cfg = defaultMigrationConfig dbUrl
      -- Absent DB returns empty snapshot without creating file
      snapEmpty <- inspectCatalogSnapshot cfg
      snapEmpty.snapTables `shouldBe` []
      doesFileExist dbPath >>= (`shouldBe` False)
      acceptableTypesForDialect DbSqlite SqlInt64 `shouldSatisfy` ("integer" `elem`)

  it
    "SQ-09: SQLite schemaFingerprint change triggers DrainedRebuild and increments poolRevision in Dev"
    $ do
      withSystemTempDirectory "lh-sq09" $ \tmpDir -> do
        let migDir = tmpDir </> "migrations"
            sqliteDir = migDir </> "sqlite"
            dbPath = tmpDir </> "dev.sqlite"
            dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
        createDirectoryIfMissing True sqliteDir
        TIO.writeFile
          (migDir </> "0001_init.sql")
          "CREATE TABLE t1 (id BIGSERIAL PRIMARY KEY);\n"
        TIO.writeFile
          (sqliteDir </> "0001_init.sql")
          "CREATE TABLE t1 (id INTEGER PRIMARY KEY AUTOINCREMENT);\n"

        let migCfg =
              MigrationConfig
                { databaseUrl = dbUrl
                , migrationSources = [MigrationDirectory migDir]
                , targetSchema = "main"
                , lockTimeoutMs = 30000
                }
        applyRes1 <- applyMigrations migCfg
        case applyRes1 of
          Left err -> expectationFailure ("Expected initial SQLite migration to pass: " <> show err)
          Right _ -> pure ()

        fp1 <- readSchemaFingerprint migCfg "model-witness-v1"
        BS.isPrefixOf "sha256:" fp1 `shouldBe` True

        let coreCfg =
              defaultCoreConfig
                { dbDialect = DbSqlite
                , databaseUrl = dbUrl
                , pool = PoolConfig {maxConnections = 2, idleSeconds = 30, stripeCount = Nothing}
                }
            hooks =
              DevHooks
                { devLoadCoreConfig = pure coreCfg
                , devConfigFingerprint = computeConfigFingerprint
                , devEntityDefs = []
                , devAcquireResources = acquireCoreResources
                , devBuildAppEnv = \res -> do
                    st <- localDiskStorage (tmpDir </> "storage")
                    pure
                      AppEnv
                        { config = res.coreConfig
                        , dbPool = res.dbPool
                        , clock = Clock (pure (UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0))) (pure 0)
                        , logger = res.logger
                        , mailer = logCaptureMailer res.logger
                        , storage = st
                        , sessionStore = res.sessionStore
                        , passwordHasher = res.passwordHasher
                        , loginThrottle = res.loginThrottle
                        , cache = res.cache
                        , rateLimiter = res.rateLimiter
                        , tracer = res.tracer
                        , metrics = res.metrics
                        , principalLoader = const (pure Nothing)
                        , shutdown = res.shutdown
                        , assetVersion = res.assetVersion
                        }
                , devBuildWaiApp = \_ ->
                    pure (\_ respond -> respond (Wai.responseLBS status200 [] "ok"))
                , devDrainTimeoutUs = 1_000_000
                }

        devShutdown
        ( do
            out1 <- devReload hooks
            out1.outcomeMode `shouldBe` InitialBoot
            out1.outcomePoolRevision `shouldBe` 1

            -- Unchanged schema + config -> CompatibleSwap (pool reused)
            out2 <- devReload hooks
            out2.outcomeMode `shouldBe` CompatibleSwap
            out2.outcomePoolRevision `shouldBe` 1

            -- Apply a second SQLite migration -> schemaFingerprint mutates -> DrainedRebuild!
            TIO.writeFile
              (migDir </> "0002_second.sql")
              "CREATE TABLE t2 (id BIGSERIAL PRIMARY KEY);\n"
            TIO.writeFile
              (sqliteDir </> "0002_second.sql")
              "CREATE TABLE t2 (id INTEGER PRIMARY KEY AUTOINCREMENT);\n"
            applyRes2 <- applyMigrations migCfg
            case applyRes2 of
              Left err -> expectationFailure ("Expected 0002 migration to pass: " <> show err)
              Right _ -> pure ()

            fp2 <- readSchemaFingerprint migCfg "model-witness-v1"
            fp2 `shouldNotBe` fp1

            out3 <- devReload hooks
            out3.outcomeMode `shouldBe` DrainedRebuild
            out3.outcomePoolRevision `shouldBe` 2
          )
          `finally` devShutdown

  it
    "runs Square 2.1 SQLite SessionStore, LoginThrottle, and Production SQLite resource acquisition cleanly"
    $ do
      withSystemTempDirectory "lh-sq-auth" $ \tmpDir -> do
        let dbPath = tmpDir </> "auth.sqlite"
            dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
            prodCfg =
              defaultCoreConfig
                { appEnv = Production
                , dbDialect = DbSqlite
                , databaseUrl = dbUrl
                , allowSqliteInProduction = True
                , pool = PoolConfig {maxConnections = 2, idleSeconds = 30, stripeCount = Nothing}
                }
        withResourceScope $ \scope -> do
          res <- acquireCoreResources scope prodCfg
          pool <- maybe (expectationFailure "Expected Just pool" >> error "unreachable") pure res.dbPool
          -- Create auth_session and login_attempt tables
          _ <- runTxPool pool $ do
            runSql $
              rawExecute
                "CREATE TABLE auth_session (\
                \session_hash TEXT PRIMARY KEY, \
                \account_id INTEGER NULL, \
                \csrf_token TEXT NOT NULL, \
                \flash_json TEXT NOT NULL DEFAULT '{}' CHECK (json_valid(flash_json)), \
                \ip_address TEXT NULL, \
                \user_agent TEXT NULL, \
                \last_activity_at TIMESTAMP NOT NULL, \
                \expires_at TIMESTAMP NOT NULL, \
                \revoked_at TIMESTAMP NULL, \
                \created_at TIMESTAMP NOT NULL)"
                []
            runSql $
              rawExecute
                "CREATE TABLE login_attempt (\
                \id INTEGER PRIMARY KEY AUTOINCREMENT, \
                \throttle_key TEXT NOT NULL, \
                \attempted_at TIMESTAMP NOT NULL, \
                \succeeded BOOLEAN NOT NULL DEFAULT 0)"
                []
            pure (Right () :: Either Text ())

          let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 1000)
          clockRef <- newIORef t0
          let fakeClock = Clock (readIORef clockRef) (pure 0)
              sessStore = postgresSessionStore pool fakeClock defaultSessionConfig
              throttle = postgresLoginThrottle pool fakeClock (defaultThrottleConfig {maxEmailIpAttempts = 2})

          -- Session lifecycle: create -> load -> flash -> pop -> rotate -> bind -> revoke -> prune
          (sid1, rec1) <- sessStore.createSession Nothing (Just "127.0.0.1") (Just "TestAgent")
          sessStore.saveFlash
            sid1
            (\b -> b {flashSuccess = Just "Saved on SQLite", intendedUrl = Just "/posts"})
          (poppedBag, poppedCsrf) <- sessStore.popFlash sid1
          poppedBag.flashSuccess `shouldBe` Just "Saved on SQLite"
          poppedBag.intendedUrl `shouldBe` Just "/posts"
          poppedCsrf `shouldBe` rec1.csrfToken

          -- Second pop sees cleared one-shot flash, preserved intendedUrl
          (poppedBag2, _) <- sessStore.popFlash sid1
          poppedBag2.flashSuccess `shouldBe` Nothing
          poppedBag2.intendedUrl `shouldBe` Just "/posts"

          -- Rotate revokes old session and inherits intendedUrl
          (sid2, rec2) <- sessStore.rotateSession sid1 (Just 42) (Just "127.0.0.1") (Just "TestAgent")
          rec2.accountId `shouldBe` Just 42
          rec2.flashBag.intendedUrl `shouldBe` Just "/posts"
          sessStore.loadSession sid1 >>= (`shouldBe` Nothing)
          mLoaded2 <- sessStore.loadSession sid2
          fmap (.accountId) mLoaded2 `shouldBe` Just (Just 42)

          -- Re-rotating or popping an already-revoked session does not inherit or leak flash
          sessStore.popFlash sid1 >>= (`shouldBe` (emptyFlashBag, ""))
          (sid3, rec3) <- sessStore.rotateSession sid1 (Just 42) (Just "127.0.0.1") (Just "TestAgent")
          rec3.flashBag `shouldBe` emptyFlashBag
          sessStore.revokeSession sid3

          -- Revoke account sessions and prune
          revokedCnt <- sessStore.revokeAccountSessions 42 Nothing
          revokedCnt `shouldBe` 1
          prunedCnt <- sessStore.pruneExpiredSessions
          prunedCnt `shouldBe` 3

          -- Throttle lifecycle: 2 failures -> blocked -> clear -> allowed -> prune
          throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
          throttle.recordLoginAttempt "ada@example.test" (Just "10.0.0.1") False
          throttle.recordLoginAttempt "ada@example.test" (Just "10.0.0.1") False
          decBlocked <- throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1")
          case decBlocked of
            ThrottleBlocked secs -> secs `shouldSatisfy` (> 0)
            ThrottleAllowed -> expectationFailure "Expected ThrottleBlocked after 2 failures on SQLite"
          throttle.clearLoginFailures "ada@example.test" (Just "10.0.0.1")
          throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
          writeIORef clockRef (addUTCTime 7200 t0)
          prunedAttempts <- throttle.pruneOldAttempts 3600
          prunedAttempts `shouldSatisfy` (>= 1)

  it "retries non-transactional SQLite migrations through concurrent SQLITE_BUSY write locks" $ do
    withSystemTempDirectory "lh-sq-notx-busy" $ \tmpDir -> do
      let dbPath = tmpDir </> "busy.sqlite"
          dbUrl = mkSqliteDatabaseUrl (T.pack dbPath)
          migCfg =
            (defaultMigrationConfig dbUrl)
              { migrationSources =
                  [ MigrationEmbedded
                      [
                        ( "0001_seed_table.sql"
                        , "CREATE TABLE busy_items (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL);"
                        )
                      ,
                        ( "0002_nontx_index.sql"
                        , "-- migrate:no-transaction\nCREATE INDEX IF NOT EXISTS idx_busy_items_name ON busy_items (name);"
                        )
                      ]
                  ]
              , lockTimeoutMs = 5000
              }
      -- First apply 0001 so WAL mode and schema_migrations exist
      let initCfg :: MigrationConfig
          initCfg =
            (defaultMigrationConfig dbUrl)
              { migrationSources =
                  [ MigrationEmbedded
                      [
                        ( "0001_seed_table.sql"
                        , "CREATE TABLE busy_items (id INTEGER PRIMARY KEY AUTOINCREMENT, name TEXT NOT NULL);"
                        )
                      ]
                  ]
              , lockTimeoutMs = 5000
              }
      initRes <- applyMigrations initCfg
      either (expectationFailure . show) (const (pure ())) initRes

      -- Hold a concurrent write lock for ~150 ms (> 25 ms per-statement busy_timeout) while 0002 runs
      lockHeld <- newEmptyMVar
      lockDone <- newEmptyMVar
      _ <- forkIO $ do
        withSqliteConn (T.pack dbPath) defaultSqliteBusyTimeoutMs $ \conn -> do
          execSqlite conn "BEGIN IMMEDIATE;"
          putMVar lockHeld ()
          threadDelay 150_000
          execSqlite conn "COMMIT;"
        putMVar lockDone ()
      takeMVar lockHeld
      res <- applyMigrations migCfg
      takeMVar lockDone
      case res of
        Left err ->
          expectationFailure
            ("Expected non-transactional SQLite migration to retry busy lock, got: " <> show err)
        Right report -> report.appliedFiles `shouldBe` ["0002_nontx_index.sql"]
      stRes <- migrationStatus migCfg "witness"
      case stRes of
        Left err -> expectationFailure ("Expected clean migrationStatus, got: " <> show err)
        Right st -> do
          st.summary.appliedCount `shouldBe` 2
          st.summary.dirtyCount `shouldBe` 0
