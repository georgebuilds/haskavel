module Haskavel.ConfigSpec (spec) where

import Control.Exception (bracket)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Config (
  AppEnvMode (..),
  CacheConfig (..),
  CacheDriverMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  CoreConfig (..),
  DbDialect (..),
  PoolConfig (..),
  RateLimitConfig (..),
  RateLimitDriverMode (..),
  ScheduleConfig (..),
  ServerConfig (..),
  computeConfigFingerprint,
  configSourceFromList,
  decodeCoreConfig,
  loadConfigSource,
  mkSqliteDatabaseUrl,
  parseDotEnv,
  renderConfigErrors,
  renderRedactedSummary,
  runEnvReader,
  sqliteFilePathFromUrl,
 )
import Haskavel.Config.Secret (
  eqSecretBytes,
  eqSecretText,
  exposeDatabaseUrl,
  mkDatabaseUrl,
  mkSecret,
  redactDatabaseUrl,
 )
import Haskavel.Core.App (validateExtensionConfigs)
import Haskavel.Extension (Extension (..), composeExtensions, emptyExtension)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Env qualified as PosixEnv
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

withEnvVar :: String -> Maybe String -> IO a -> IO a
withEnvVar key newVal action =
  bracket
    (lookupEnv key)
    (\old -> maybe (PosixEnv.unsetEnv key) (\v -> PosixEnv.setEnv key v True) old)
    (\_ -> maybe (PosixEnv.unsetEnv key) (\v -> PosixEnv.setEnv key v True) newVal >> action)

validProdEnv :: [(Text, Text)]
validProdEnv =
  [ ("APP_ENV", "production")
  , ("APP_BASE_URL", "https://app.example.com")
  ,
    ( "DATABASE_URL"
    , "postgresql://prod_user:SuperSecretPass99@db.example.com:5432/app_prod?sslmode=require"
    )
  , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
  , ("MAIL_FROM_ADDRESS", "noreply@app.example.com")
  ]

spec :: Spec
spec = describe "Haskavel.Config (C-01..C-06)" $ do
  it "C-01: accumulates all core config errors in a single applicative pass" $ do
    let badSrc =
          configSourceFromList
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://app.example.com")
            , ("PORT", "not-a-port")
            , ("DB_POOL_MAX_CONNECTIONS", "999")
            , ("TRUST_PROXY_HEADERS", "maybe")
            ]
    case runEnvReader badSrc decodeCoreConfig of
      Right _ -> expectationFailure "Expected Left [ConfigError]"
      Left errs -> do
        let keys = map (.errKey) errs
        keys `shouldSatisfy` ("PORT" `elem`)
        keys `shouldSatisfy` ("DB_POOL_MAX_CONNECTIONS" `elem`)
        keys `shouldSatisfy` ("TRUST_PROXY_HEADERS" `elem`)
        keys `shouldSatisfy` ("DATABASE_URL" `elem`)
        keys `shouldSatisfy` ("SESSION_SECRET" `elem`)
        length errs `shouldSatisfy` (>= 5)

  it "C-02: parses .env syntax and enforces live-env precedence over .env" $ do
    let sampleDotEnv =
          T.unlines
            [ "# Full line comment"
            , ""
            , "APP_NAME=\"Quoted App\\nLine2\""
            , "export PORT=4100 # inline comment"
            , "SINGLE_VAL='raw # hash and spaces'"
            , "OVERRIDDEN_KEY=from-dotenv"
            , "EMPTY_LIVE_KEY=from-dotenv"
            ]
    case parseDotEnv ".env" sampleDotEnv of
      Left errs -> expectationFailure ("Unexpected parseDotEnv failure: " <> show errs)
      Right parsed -> do
        Map.lookup "APP_NAME" parsed `shouldBe` Just "Quoted App\nLine2"
        Map.lookup "PORT" parsed `shouldBe` Just "4100"
        Map.lookup "SINGLE_VAL" parsed `shouldBe` Just "raw # hash and spaces"
        Map.lookup "OVERRIDDEN_KEY" parsed `shouldBe` Just "from-dotenv"

    -- Unclosed quote fails with DotEnvParseError
    case parseDotEnv "bad.env" "BROKEN=\"unclosed" of
      Right _ -> expectationFailure "Expected DotEnvParseError"
      Left errs -> map (.errKind) errs `shouldBe` [DotEnvParseError]

    -- Missing default .env succeeds cleanly; explicit missing file fails with DotEnvParseError
    withSystemTempDirectory "haskavel-cfg" $ \tmpDir -> do
      let envFile = tmpDir </> "app.env"
          missingFile = tmpDir </> "does-not-exist.env"
      TIO.writeFile envFile sampleDotEnv

      missingRes <- loadConfigSource (Just missingFile)
      case missingRes of
        Right _ -> expectationFailure "Expected DotEnvParseError for missing explicit env file"
        Left errs -> map (.errKind) errs `shouldBe` [DotEnvParseError]

      withEnvVar "OVERRIDDEN_KEY" (Just "from-live-env") $
        withEnvVar "EMPTY_LIVE_KEY" (Just "") $ do
          loaded <- loadConfigSource (Just envFile)
          case loaded of
            Left errs -> expectationFailure ("Expected config source, got: " <> show errs)
            Right src -> do
              src.lookupConfigKey "OVERRIDDEN_KEY" `shouldBe` Just (SourceProcessEnv, "from-live-env")
              src.lookupConfigKey "EMPTY_LIVE_KEY" `shouldBe` Just (SourceProcessEnv, "")
              src.lookupConfigKey "PORT" `shouldBe` Just (SourceDotEnv envFile, "4100")

  it "C-03: enforces production non-default secrets and minimum 32-byte SESSION_SECRET" $ do
    -- Missing DATABASE_URL and SESSION_SECRET in production
    let missingSecrets =
          configSourceFromList
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://app.example.com")
            ]
    case runEnvReader missingSecrets decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault errors"
      Left errs -> do
        let byKey = [(e.errKey, e.errKind) | e <- errs]
        byKey `shouldSatisfy` (("DATABASE_URL", UnsafeProductionDefault) `elem`)
        byKey `shouldSatisfy` (("SESSION_SECRET", UnsafeProductionDefault) `elem`)

    -- Short SESSION_SECRET (< 32 bytes)
    let shortSecret =
          configSourceFromList
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://app.example.com")
            , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
            , ("SESSION_SECRET", "too-short-secret")
            , ("MAIL_FROM_ADDRESS", "noreply@app.example.com")
            ]
    case runEnvReader shortSecret decodeCoreConfig of
      Right _ -> expectationFailure "Expected InvalidEnvValue for short SESSION_SECRET"
      Left errs -> do
        let byKey = [(e.errKey, e.errKind, e.errRedacted) | e <- errs]
        byKey `shouldBe` [("SESSION_SECRET", InvalidEnvValue, True)]

    -- Known development placeholder SESSION_SECRET rejected in production
    let placeholderSecret =
          configSourceFromList
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://app.example.com")
            , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
            , ("SESSION_SECRET", "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
            , ("MAIL_FROM_ADDRESS", "noreply@app.example.com")
            ]
    case runEnvReader placeholderSecret decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault for placeholder SESSION_SECRET"
      Left errs ->
        map (\e -> (e.errKey, e.errKind)) errs `shouldBe` [("SESSION_SECRET", UnsafeProductionDefault)]

    -- Valid production config succeeds
    case runEnvReader (configSourceFromList validProdEnv) decodeCoreConfig of
      Left errs -> expectationFailure ("Expected valid production config, got: " <> show errs)
      Right cfg -> do
        cfg.appEnv `shouldBe` Production
        cfg.server.host `shouldBe` "0.0.0.0"
        cfg.pool.maxConnections `shouldBe` 10

  it "C-04: redacts Secret and DatabaseUrl across Show, summaries, and error output" $ do
    let rawSecret = "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890"
        rawDbPass = "SuperSecretPass99"
    case runEnvReader (configSourceFromList validProdEnv) decodeCoreConfig of
      Left errs -> expectationFailure ("Unexpected decode error: " <> show errs)
      Right cfg -> do
        show cfg.sessionSecret `shouldBe` "<REDACTED>"
        show cfg `shouldSatisfy` (not . (rawSecret `isInfixOf`))
        show cfg `shouldSatisfy` (not . (rawDbPass `isInfixOf`))
        show cfg.databaseUrl `shouldSatisfy` ("<REDACTED>" `isInfixOf`)
        show cfg.databaseUrl `shouldSatisfy` (not . (rawDbPass `isInfixOf`))
        let summary = renderRedactedSummary cfg
        summary `shouldSatisfy` (not . T.isInfixOf (T.pack rawSecret))
        summary `shouldSatisfy` (not . T.isInfixOf (T.pack rawDbPass))
        summary `shouldSatisfy` T.isInfixOf "<REDACTED>"

    -- Error output never echoes a short secret value
    let leakCandidate = "short-secret-never-echo"
        badSecretSrc =
          configSourceFromList
            [ ("APP_ENV", "production")
            , ("APP_BASE_URL", "https://app.example.com")
            , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
            , ("SESSION_SECRET", T.pack leakCandidate)
            ]
    case runEnvReader badSecretSrc decodeCoreConfig of
      Right _ -> expectationFailure "Expected short secret error"
      Left errs -> do
        let rendered = renderConfigErrors errs
        rendered `shouldSatisfy` (not . T.isInfixOf (T.pack leakCandidate))

    -- Libpq password redaction and constant-time equality
    redactDatabaseUrl "host=127.0.0.1 user=app password=hidden_pw dbname=prod"
      `shouldBe` "host=127.0.0.1 user=app password=<REDACTED> dbname=prod"
    eqSecretBytes (mkSecret "abc") (mkSecret "abc") `shouldBe` True
    eqSecretBytes (mkSecret "abc") (mkSecret "abd") `shouldBe` False
    eqSecretText (mkSecret "token-1") (mkSecret "token-1") `shouldBe` True
    eqSecretText (mkSecret "token-1") (mkSecret "token-2") `shouldBe` False

  it "C-05: computes stable SHA-256 ConfigFingerprint sensitive to DB, pool, and secret changes" $ do
    case runEnvReader (configSourceFromList validProdEnv) decodeCoreConfig of
      Left errs -> expectationFailure ("Unexpected decode error: " <> show errs)
      Right cfg -> do
        let fp1 = computeConfigFingerprint cfg
            fp2 = computeConfigFingerprint cfg
            fpDb =
              computeConfigFingerprint
                cfg {databaseUrl = mkDatabaseUrl "postgresql://other:pw@db.example.com:5432/other"}
            fpPool =
              computeConfigFingerprint
                cfg {pool = cfg.pool {maxConnections = cfg.pool.maxConnections + 1}}
            fpSecret =
              computeConfigFingerprint
                cfg {sessionSecret = mkSecret "another-secret-with-at-least-32-bytes-of-entropy-abcdef"}
        fp1 `shouldBe` fp2
        fpDb `shouldNotBe` fp1
        fpPool `shouldNotBe` fp1
        fpSecret `shouldNotBe` fp1
        -- Verify database URL exposure still returns original bytes
        exposeDatabaseUrl cfg.databaseUrl
          `shouldBe` "postgresql://prod_user:SuperSecretPass99@db.example.com:5432/app_prod?sslmode=require"

  it "C-06: accumulates extension extConfig errors together with core config errors" $ do
    let ext1 =
          (emptyExtension "billing")
            { extConfig = \_ ->
                Left
                  [ ConfigError
                      { errKind = ExtensionConfigError
                      , errKey = "BILLING_API_KEY"
                      , errSource = SourceProcessEnv
                      , errExpected = "non-blank API key"
                      , errMessage = "Missing billing API key"
                      , errRedacted = True
                      }
                  ]
            }
        ext2 =
          (emptyExtension "analytics")
            { extConfig = \_ ->
                Left
                  [ ConfigError
                      { errKind = ExtensionConfigError
                      , errKey = "ANALYTICS_SITE_ID"
                      , errSource = SourceProcessEnv
                      , errExpected = "site identifier"
                      , errMessage = "Missing analytics site ID"
                      , errRedacted = False
                      }
                  ]
            }
    case composeExtensions [ext1, ext2] of
      Left regErrs -> expectationFailure ("Unexpected extension error: " <> show regErrs)
      Right reg -> do
        let src = configSourceFromList [("PORT", "invalid")]
            coreRes = runEnvReader src decodeCoreConfig
            extRes = validateExtensionConfigs reg src
            combinedErrs =
              either id (const []) coreRes <> either id (const []) extRes
        map (.errKey) combinedErrs `shouldBe` ["PORT", "BILLING_API_KEY", "ANALYTICS_SITE_ID"]

  it "SQ-02: resolves DbDialect precedence, SQLite URLs, PG backwards compatibility, and fingerprint" $ do
    -- Default DB_CONNECTION=sqlite uses database/database.sqlite and pool max 2 in dev
    case runEnvReader (configSourceFromList [("DB_CONNECTION", "sqlite")]) decodeCoreConfig of
      Left errs -> expectationFailure ("Expected SQLite dev config, got: " <> show errs)
      Right cfg -> do
        cfg.dbDialect `shouldBe` DbSqlite
        sqliteFilePathFromUrl cfg.databaseUrl `shouldBe` Just "database/database.sqlite"
        cfg.pool.maxConnections `shouldBe` 2
        cfg.dbBusyTimeoutMs `shouldBe` 5000
        redactDatabaseUrl (exposeDatabaseUrl cfg.databaseUrl) `shouldBe` "sqlite:database/database.sqlite"

    -- Explicit DB_DATABASE normalizes absolute paths into sqlite:///abs/path
    let absSrc = configSourceFromList [("DB_CONNECTION", "sqlite"), ("DB_DATABASE", "/tmp/my-app.sqlite")]
    case runEnvReader absSrc decodeCoreConfig of
      Left errs -> expectationFailure ("Expected absolute SQLite path config, got: " <> show errs)
      Right cfg -> do
        cfg.dbDialect `shouldBe` DbSqlite
        exposeDatabaseUrl cfg.databaseUrl `shouldBe` "sqlite:///tmp/my-app.sqlite"
        sqliteFilePathFromUrl cfg.databaseUrl `shouldBe` Just "/tmp/my-app.sqlite"

    -- Unset DB_CONNECTION with sqlite: DATABASE_URL infers DbSqlite
    case runEnvReader
      (configSourceFromList [("DATABASE_URL", "sqlite:///tmp/inferred.sqlite")])
      decodeCoreConfig of
      Left errs -> expectationFailure ("Expected inferred SQLite config, got: " <> show errs)
      Right cfg -> do
        cfg.dbDialect `shouldBe` DbSqlite
        sqliteFilePathFromUrl cfg.databaseUrl `shouldBe` Just "/tmp/inferred.sqlite"

    -- Unset DB_CONNECTION with DB_DATABASE (and no DATABASE_URL) infers DbSqlite
    case runEnvReader (configSourceFromList [("DB_DATABASE", "database/local.sqlite")]) decodeCoreConfig of
      Left errs -> expectationFailure ("Expected DB_DATABASE inferred SQLite config, got: " <> show errs)
      Right cfg -> do
        cfg.dbDialect `shouldBe` DbSqlite
        sqliteFilePathFromUrl cfg.databaseUrl `shouldBe` Just "database/local.sqlite"

    -- Unset DB_CONNECTION with postgresql:// DATABASE_URL stays DbPostgres (Stage 1 parity)
    case runEnvReader
      (configSourceFromList [("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:5432/app")])
      decodeCoreConfig of
      Left errs -> expectationFailure ("Expected PostgreSQL dev config, got: " <> show errs)
      Right cfg -> do
        cfg.dbDialect `shouldBe` DbPostgres
        cfg.pool.maxConnections `shouldBe` 4

    -- Dialect mismatch errors
    let pgWithSqliteUrl =
          configSourceFromList
            [ ("DB_CONNECTION", "postgres")
            , ("DATABASE_URL", "sqlite:database/database.sqlite")
            ]
    case runEnvReader pgWithSqliteUrl decodeCoreConfig of
      Right _ -> expectationFailure "Expected mismatch error for DB_CONNECTION=postgres + sqlite: URL"
      Left errs -> map (.errKind) errs `shouldSatisfy` (InvalidEnvValue `elem`)

    let sqliteWithPgUrl =
          configSourceFromList
            [ ("DB_CONNECTION", "sqlite")
            , ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:5432/app")
            ]
    case runEnvReader sqliteWithPgUrl decodeCoreConfig of
      Right _ -> expectationFailure "Expected mismatch error for DB_CONNECTION=sqlite + postgresql:// URL"
      Left errs -> map (.errKind) errs `shouldSatisfy` (InvalidEnvValue `elem`)

    -- ConfigFingerprint changes on dialect, path, and busy timeout changes
    case runEnvReader
      (configSourceFromList [("DB_CONNECTION", "sqlite"), ("DB_DATABASE", "database/a.sqlite")])
      decodeCoreConfig of
      Left errs -> expectationFailure ("Unexpected SQLite config error: " <> show errs)
      Right cfgA -> do
        let fpA = computeConfigFingerprint cfgA
            fpPath = computeConfigFingerprint cfgA {databaseUrl = mkSqliteDatabaseUrl "database/b.sqlite"}
            fpBusy = computeConfigFingerprint cfgA {dbBusyTimeoutMs = 8000}
            fpDialect = computeConfigFingerprint cfgA {dbDialect = DbPostgres}
        fpPath `shouldNotBe` fpA
        fpBusy `shouldNotBe` fpA
        fpDialect `shouldNotBe` fpA
        redactDatabaseUrl "sqlite:database/app.sqlite?password=secret"
          `shouldBe` "sqlite:database/app.sqlite<REDACTED_QUERY>"

  it "SQ-03: enforces Production SQLite safety guards and Stage 3 queue/lock exclusions" $ do
    let baseProdSqlite =
          [ ("APP_ENV", "production")
          , ("APP_BASE_URL", "https://app.example.com")
          , ("DB_CONNECTION", "sqlite")
          , ("DB_DATABASE", "/var/lib/app/prod.sqlite")
          , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
          , ("MAIL_FROM_ADDRESS", "noreply@app.example.com")
          ]
    -- Rejected without ALLOW_SQLITE_PRODUCTION=true
    case runEnvReader (configSourceFromList baseProdSqlite) decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault for SQLite in Production"
      Left errs -> do
        let pairs = [(e.errKey, e.errKind) | e <- errs]
        pairs `shouldSatisfy` (("ALLOW_SQLITE_PRODUCTION", UnsafeProductionDefault) `elem`)

    -- Rejected with :memory: even when ALLOW_SQLITE_PRODUCTION=true
    let prodMemSqlite =
          [ ("APP_ENV", "production")
          , ("APP_BASE_URL", "https://app.example.com")
          , ("DB_CONNECTION", "sqlite")
          , ("DB_DATABASE", ":memory:")
          , ("ALLOW_SQLITE_PRODUCTION", "true")
          , ("SESSION_SECRET", "prod-unique-session-secret-key-with-plenty-of-entropy-1234567890")
          , ("MAIL_FROM_ADDRESS", "noreply@app.example.com")
          ]
    case runEnvReader (configSourceFromList prodMemSqlite) decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault for :memory: in Production"
      Left errs -> map (.errKind) errs `shouldSatisfy` (UnsafeProductionDefault `elem`)

    -- Accepted when ALLOW_SQLITE_PRODUCTION=true and persistent path is configured
    case runEnvReader
      (configSourceFromList (("ALLOW_SQLITE_PRODUCTION", "true") : baseProdSqlite))
      decodeCoreConfig of
      Left errs -> expectationFailure ("Expected single-node Production SQLite to decode, got: " <> show errs)
      Right cfg -> do
        cfg.appEnv `shouldBe` Production
        cfg.dbDialect `shouldBe` DbSqlite
        cfg.allowSqliteInProduction `shouldBe` True
        cfg.pool.maxConnections `shouldBe` 2

    -- Stage 3 multi-worker queue and distributed lock flags always reject SQLite
    let prodQueueSqlite =
          ("QUEUE_WORKERS_ENABLED", "true")
            : ("ALLOW_SQLITE_PRODUCTION", "true")
            : baseProdSqlite
    case runEnvReader (configSourceFromList prodQueueSqlite) decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault for QUEUE_WORKERS_ENABLED on SQLite"
      Left errs ->
        [(e.errKey, e.errKind) | e <- errs]
          `shouldSatisfy` (("QUEUE_WORKERS_ENABLED", UnsafeProductionDefault) `elem`)

    let prodLockSqlite =
          ("SCHEDULER_DISTRIBUTED_LOCKS", "true")
            : ("ALLOW_SQLITE_PRODUCTION", "true")
            : baseProdSqlite
    case runEnvReader (configSourceFromList prodLockSqlite) decodeCoreConfig of
      Right _ -> expectationFailure "Expected UnsafeProductionDefault for SCHEDULER_DISTRIBUTED_LOCKS on SQLite"
      Left errs ->
        [(e.errKey, e.errKind) | e <- errs]
          `shouldSatisfy` (("SCHEDULER_DISTRIBUTED_LOCKS", UnsafeProductionDefault) `elem`)

  it
    "S-01: validates TRUSTED_PROXY_CIDRS, rejects malformed CIDRs, and requires non-empty CIDRs in Production when TRUST_PROXY_HEADERS=true"
    $ do
      -- Invalid CIDR entries emit InvalidEnvValue
      let badCidrSrc =
            configSourceFromList
              [ ("TRUSTED_PROXY_CIDRS", "10.0.0.0/8, not-a-cidr, 192.168.1.1/33")
              ]
      case runEnvReader badCidrSrc decodeCoreConfig of
        Right _ -> expectationFailure "Expected InvalidEnvValue for malformed TRUSTED_PROXY_CIDRS"
        Left errs -> do
          all (\e -> e.errKind == InvalidEnvValue && e.errKey == "TRUSTED_PROXY_CIDRS") errs `shouldBe` True
          length errs `shouldBe` 2

      -- Production + TRUST_PROXY_HEADERS=true + empty TRUSTED_PROXY_CIDRS fails with UnsafeProductionDefault
      let unsafeProdProxy =
            ("TRUST_PROXY_HEADERS", "true") : validProdEnv
      case runEnvReader (configSourceFromList unsafeProdProxy) decodeCoreConfig of
        Right _ ->
          expectationFailure "Expected UnsafeProductionDefault for empty TRUSTED_PROXY_CIDRS in Production"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("TRUSTED_PROXY_CIDRS", UnsafeProductionDefault) `elem`)

      -- Valid IPv4 + IPv6 CIDRs decode cleanly and alter ConfigFingerprint
      let validProdProxy =
            ("TRUST_PROXY_HEADERS", "true")
              : ("TRUSTED_PROXY_CIDRS", "10.0.0.0/8, 127.0.0.1/32, ::1/128")
              : validProdEnv
      case ( runEnvReader (configSourceFromList validProdEnv) decodeCoreConfig
           , runEnvReader (configSourceFromList validProdProxy) decodeCoreConfig
           ) of
        (Right cfgBase, Right cfgProxy) -> do
          cfgProxy.server.trustProxyHeaders `shouldBe` True
          cfgProxy.server.trustedProxyCidrs `shouldBe` ["10.0.0.0/8", "127.0.0.1/32", "::1/128"]
          computeConfigFingerprint cfgProxy `shouldNotBe` computeConfigFingerprint cfgBase
          renderRedactedSummary cfgProxy `shouldSatisfy` T.isInfixOf "10.0.0.0/8"
        other -> expectationFailure ("Expected both production configs to decode, got: " <> show other)

  it
    "CF-01..CF-04: decodes Square 3.2 scheduler/cache/rate-limit config, fingerprint, summary, and guards"
    $ do
      -- CF-01: defaults in Development vs Production and explicit decoding of all 11 env vars
      case runEnvReader (configSourceFromList []) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected default dev config, got: " <> show errs)
        Right devCfg -> do
          devCfg.schedule.schedulerDistributedLocks `shouldBe` False
          devCfg.schedule.schedulerTickSeconds `shouldBe` 15
          devCfg.schedule.schedulerLeaseSeconds `shouldBe` 120
          devCfg.cache.cacheDriver `shouldBe` CacheDriverMemory
          devCfg.cache.cacheDefaultTtlSeconds `shouldBe` 300
          devCfg.rateLimit.rateLimitDriver `shouldBe` RateLimitDriverMemory
          devCfg.rateLimit.apiMaxRequests `shouldBe` 60
          devCfg.rateLimit.apiWindowSeconds `shouldBe` 60
          devCfg.rateLimit.webMaxRequests `shouldBe` 120
          devCfg.rateLimit.webWindowSeconds `shouldBe` 60
          devCfg.allowLocalStateInProduction `shouldBe` False

      let customEnv =
            [ ("SCHEDULER_DISTRIBUTED_LOCKS", "true")
            , ("SCHEDULER_TICK_SECONDS", "30")
            , ("SCHEDULER_LEASE_SECONDS", "240")
            , ("CACHE_DRIVER", "postgres")
            , ("CACHE_DEFAULT_TTL_SECONDS", "600")
            , ("RATE_LIMIT_DRIVER", "postgres")
            , ("RATE_LIMIT_API_MAX_REQUESTS", "90")
            , ("RATE_LIMIT_API_WINDOW_SECONDS", "45")
            , ("RATE_LIMIT_WEB_MAX_REQUESTS", "180")
            , ("RATE_LIMIT_WEB_WINDOW_SECONDS", "120")
            , ("ALLOW_LOCAL_STATE_IN_PRODUCTION", "false")
            ]
      case ( runEnvReader (configSourceFromList []) decodeCoreConfig
           , runEnvReader (configSourceFromList customEnv) decodeCoreConfig
           ) of
        (Right baseCfg, Right customCfg) -> do
          customCfg.schedule.schedulerDistributedLocks `shouldBe` True
          customCfg.schedule.schedulerTickSeconds `shouldBe` 30
          customCfg.schedule.schedulerLeaseSeconds `shouldBe` 240
          customCfg.cache.cacheDriver `shouldBe` CacheDriverPostgres
          customCfg.cache.cacheDefaultTtlSeconds `shouldBe` 600
          customCfg.rateLimit.rateLimitDriver `shouldBe` RateLimitDriverPostgres
          customCfg.rateLimit.apiMaxRequests `shouldBe` 90
          customCfg.rateLimit.apiWindowSeconds `shouldBe` 45
          customCfg.rateLimit.webMaxRequests `shouldBe` 180
          customCfg.rateLimit.webWindowSeconds `shouldBe` 120
          computeConfigFingerprint customCfg `shouldNotBe` computeConfigFingerprint baseCfg
          let summary = renderRedactedSummary customCfg
          summary `shouldSatisfy` T.isInfixOf "CacheDriverPostgres"
          summary `shouldSatisfy` T.isInfixOf "RateLimitDriverPostgres"
          summary `shouldSatisfy` T.isInfixOf "90/45s"
          summary `shouldSatisfy` T.isInfixOf "180/120s"
        other -> expectationFailure ("Expected both configs to decode, got: " <> show other)

      -- Invalid bounds accumulate applicatively in one pass
      let invalidBounds =
            configSourceFromList
              [ ("SCHEDULER_TICK_SECONDS", "0")
              , ("SCHEDULER_LEASE_SECONDS", "2")
              , ("CACHE_DRIVER", "memcached")
              , ("CACHE_DEFAULT_TTL_SECONDS", "0")
              , ("RATE_LIMIT_DRIVER", "memcached")
              , ("RATE_LIMIT_API_MAX_REQUESTS", "0")
              , ("RATE_LIMIT_API_WINDOW_SECONDS", "999999")
              , ("RATE_LIMIT_WEB_MAX_REQUESTS", "200000")
              , ("RATE_LIMIT_WEB_WINDOW_SECONDS", "0")
              ]
      case runEnvReader invalidBounds decodeCoreConfig of
        Right _ -> expectationFailure "Expected invalid bounds errors"
        Left errs -> do
          let keys = map (.errKey) errs
          keys `shouldSatisfy` ("SCHEDULER_TICK_SECONDS" `elem`)
          keys `shouldSatisfy` ("SCHEDULER_LEASE_SECONDS" `elem`)
          keys `shouldSatisfy` ("CACHE_DRIVER" `elem`)
          keys `shouldSatisfy` ("CACHE_DEFAULT_TTL_SECONDS" `elem`)
          keys `shouldSatisfy` ("RATE_LIMIT_DRIVER" `elem`)
          keys `shouldSatisfy` ("RATE_LIMIT_API_MAX_REQUESTS" `elem`)
          keys `shouldSatisfy` ("RATE_LIMIT_API_WINDOW_SECONDS" `elem`)
          keys `shouldSatisfy` ("RATE_LIMIT_WEB_MAX_REQUESTS" `elem`)
          keys `shouldSatisfy` ("RATE_LIMIT_WEB_WINDOW_SECONDS" `elem`)

      -- CF-02: Production defaults to postgres & distributed locks, and rejects memory drivers without opt-in
      case runEnvReader (configSourceFromList validProdEnv) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected valid prod config, got: " <> show errs)
        Right prodCfg -> do
          prodCfg.schedule.schedulerDistributedLocks `shouldBe` True
          prodCfg.cache.cacheDriver `shouldBe` CacheDriverPostgres
          prodCfg.rateLimit.rateLimitDriver `shouldBe` RateLimitDriverPostgres

      let prodMemBlocked =
            ("CACHE_DRIVER", "memory")
              : ("RATE_LIMIT_DRIVER", "memory")
              : validProdEnv
      case runEnvReader (configSourceFromList prodMemBlocked) decodeCoreConfig of
        Right _ ->
          expectationFailure "Expected UnsafeProductionDefault for memory cache & rate limit in Production"
        Left errs -> do
          let pairs = [(e.errKey, e.errKind) | e <- errs]
          pairs `shouldSatisfy` (("CACHE_DRIVER", UnsafeProductionDefault) `elem`)
          pairs `shouldSatisfy` (("RATE_LIMIT_DRIVER", UnsafeProductionDefault) `elem`)

      -- CF-03: Production permits memory drivers when ALLOW_LOCAL_STATE_IN_PRODUCTION=true
      let prodMemOptIn =
            ("ALLOW_LOCAL_STATE_IN_PRODUCTION", "true")
              : prodMemBlocked
      case runEnvReader (configSourceFromList prodMemOptIn) decodeCoreConfig of
        Left errs -> expectationFailure ("Expected opted-in local prod config to decode, got: " <> show errs)
        Right optInCfg -> do
          optInCfg.allowLocalStateInProduction `shouldBe` True
          optInCfg.cache.cacheDriver `shouldBe` CacheDriverMemory
          optInCfg.rateLimit.rateLimitDriver `shouldBe` RateLimitDriverMemory

      -- CF-04: SQLite rejects SCHEDULER_DISTRIBUTED_LOCKS=true even in Development
      let devSqliteLocks =
            configSourceFromList
              [ ("DB_CONNECTION", "sqlite")
              , ("SCHEDULER_DISTRIBUTED_LOCKS", "true")
              ]
      case runEnvReader devSqliteLocks decodeCoreConfig of
        Right _ -> expectationFailure "Expected UnsafeProductionDefault for SCHEDULER_DISTRIBUTED_LOCKS on SQLite"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("SCHEDULER_DISTRIBUTED_LOCKS", UnsafeProductionDefault) `elem`)

  it "H-06: redacts slashless PostgreSQL URIs and quoted or spaced libpq password tokens" $ do
    let rSlashless = redactDatabaseUrl "postgresql://admin@db.internal:5432?password=supersecret&dbname=app"
    rSlashless `shouldSatisfy` (not . T.isInfixOf "supersecret")
    rSlashless `shouldBe` "postgresql://admin@db.internal:5432<REDACTED_QUERY>"

    let rSslPass = redactDatabaseUrl "postgresql://admin@db.internal?sslpassword=keysecret&sslmode=require"
    rSslPass `shouldSatisfy` (not . T.isInfixOf "keysecret")
    rSslPass `shouldBe` "postgresql://admin@db.internal<REDACTED_QUERY>"

    let rPassfile = redactDatabaseUrl "postgresql://admin@db.internal/app?passfile=/etc/pgpass"
    rPassfile `shouldSatisfy` (not . T.isInfixOf "/etc/pgpass")
    rPassfile `shouldBe` "postgresql://admin@db.internal/app<REDACTED_QUERY>"

    let rQuoted = redactDatabaseUrl "host=db password='my secret pass' dbname=app"
    rQuoted `shouldBe` "host=db password=<REDACTED> dbname=app"

    let rEscaped = redactDatabaseUrl "host=db password='a\\'b c' sslpassword = 'top secret' user=app"
    rEscaped `shouldBe` "host=db password=<REDACTED> sslpassword=<REDACTED> user=app"

    let rSpaced = redactDatabaseUrl "host=db password = supersecret dbname=app"
    rSpaced `shouldBe` "host=db password=<REDACTED> dbname=app"

  it
    "H-04, M-01, M-05: rejects sha256(test) placeholder, pool=1 with distributed locks, and integer wraparound"
    $ do
      let prodPlaceholder =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("APP_BASE_URL", "https://prod.example.com")
              , ("DATABASE_URL", "postgresql://u:p@db.example.com:5432/prod")
              , ("SESSION_SECRET", "9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08")
              , ("MAIL_FROM_ADDRESS", "noreply@prod.example.com")
              ]
      case runEnvReader prodPlaceholder decodeCoreConfig of
        Right _ -> expectationFailure "Expected UnsafeProductionDefault for sha256(test) SESSION_SECRET"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("SESSION_SECRET", UnsafeProductionDefault) `elem`)

      let pool1DistLocks =
            configSourceFromList
              [ ("DB_CONNECTION", "postgres")
              , ("DB_POOL_MAX_CONNECTIONS", "1")
              , ("SCHEDULER_DISTRIBUTED_LOCKS", "true")
              ]
      case runEnvReader pool1DistLocks decodeCoreConfig of
        Right _ -> expectationFailure "Expected InvalidEnvValue for pool=1 with SCHEDULER_DISTRIBUTED_LOCKS=true"
        Left errs ->
          [(e.errKey, e.errKind) | e <- errs]
            `shouldSatisfy` (("DB_POOL_MAX_CONNECTIONS", InvalidEnvValue) `elem`)

      let wrappedInts =
            configSourceFromList
              [ ("AUTH_ARGON2_MEMORY_KIB", "4294968320") -- 2^32 + 1024
              , ("HTTP_MAX_BODY_BYTES", "18446744073709551616") -- 2^64
              ]
      case runEnvReader wrappedInts decodeCoreConfig of
        Right _ -> expectationFailure "Expected overflowed integer env vars to fail validation"
        Left errs -> do
          let keys = map (.errKey) errs
          keys `shouldSatisfy` ("AUTH_ARGON2_MEMORY_KIB" `elem`)
          keys `shouldSatisfy` ("HTTP_MAX_BODY_BYTES" `elem`)
