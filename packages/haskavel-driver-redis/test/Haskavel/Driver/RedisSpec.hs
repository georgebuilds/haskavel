module Haskavel.Driver.RedisSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.STM (
  atomically,
  isEmptyTBQueue,
  modifyTVar',
  newTQueueIO,
  newTVarIO,
  readTVarIO,
  tryReadTQueue,
  writeTQueue,
 )
import Control.Exception (try)
import Data.Aeson (Value (..), decode, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Database.Redis qualified as R
import Haskavel.Auth.Tokens (exposeOpaqueToken, generateOpaqueToken)
import Haskavel.Broadcast (
  BroadcastMessage (..),
  ChannelType (..),
  mkChannel,
  publishBroadcast,
  subscribeBrokerChannel,
 )
import Haskavel.Cache (
  CacheBackendScope (..),
  CacheError (..),
  CacheStore (..),
  mkCacheKey,
 )
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
  defaultCoreConfig,
  defaultObservabilityConfig,
 )
import Haskavel.Core.Lifecycle (newShutdownHandle, withResourceScope)
import Haskavel.Driver.Redis
import Haskavel.Extension (CliCommand (..), Extension (..))
import Haskavel.Observability (
  MetricSample (..),
  RequestObservabilityRuntime (..),
  defaultErrorPageRenderer,
  inMemoryMetrics,
  noopTracer,
  readyzWaiAppWithProbes,
  unMetricName,
  withRequestObservabilityMiddleware,
 )
import Haskavel.RateLimit (
  RateLimitDecision (..),
  RateLimitRule (..),
  RateLimiter (..),
  withRateLimitMiddlewareWithPolicy,
 )
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..), Logger (..), noopLogger)
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Haskavel.Web.Session (
  FlashBag (..),
  SessionConfig (..),
  SessionId (..),
  SessionRecord (..),
  SessionStore (..),
  defaultSessionConfig,
 )
import Network.HTTP.Types (hContentType, methodGet, status200, status429, status503)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (stderr, stdout)
import System.IO.Silently (hCapture)
import Test.Hspec

mkTestClock :: UTCTime -> IO (Clock, UTCTime -> IO ())
mkTestClock initial = do
  ref <- newIORef initial
  let clk = Clock {nowUtc = readIORef ref, monotonicNsec = pure 1_000_000}
  pure (clk, writeIORef ref)

mkCaptureLogger :: IO (Logger, IO [LogEntry])
mkCaptureLogger = do
  logsVar <- newTVarIO ([] :: [LogEntry])
  let logger =
        Logger
          { minLogLevel = LogDebug
          , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
          }
  pure (logger, readTVarIO logsVar)

freshPrefix :: Text -> IO RedisKeyPrefix
freshPrefix tag = do
  tok <- T.take 8 . exposeOpaqueToken <$> generateOpaqueToken
  let raw = "test:" <> tag <> ":" <> tok <> ":"
  case mkRedisKeyPrefix raw of
    Right p -> pure p
    Left err -> error ("Failed to create test prefix: " <> T.unpack err)

withLiveValkey :: Text -> (RedisConfig -> RedisConn -> RedisKeyPrefix -> IO ()) -> IO ()
withLiveValkey tag action = do
  mUrl <- lookupEnv "VALKEY_URL"
  case mUrl of
    Nothing -> pendingWith "Set VALKEY_URL to run live Valkey 8 tests"
    Just rawUrl -> do
      prefix <- freshPrefix tag
      let src =
            configSourceFromList
              [ ("REDIS_URL", T.pack rawUrl)
              , ("REDIS_KEY_PREFIX", unRedisKeyPrefix prefix)
              , ("REDIS_MAX_CONNECTIONS", "8")
              , ("REDIS_CONNECT_TIMEOUT_MS", "2000")
              , ("REDIS_COMMAND_TIMEOUT_MS", "2000")
              ]
      case parseRedisConfigForMode Test src of
        Left errs -> expectationFailure ("Failed to parse VALKEY_URL: " <> show errs)
        Right cfg ->
          withResourceScope $ \scope -> do
            conn <- acquireRedisConn scope cfg
            action cfg conn prefix

countValkeyClients :: RedisConn -> IO Int
countValkeyClients conn = do
  res <-
    runRedisWithTimeout conn (R.sendRequest ["CLIENT", "LIST"] :: R.Redis (Either R.Reply ByteString))
  case res of
    Right bs -> pure (length (filter (not . T.null . T.strip) (T.lines (TE.decodeUtf8Lenient bs))))
    Left reply -> error ("CLIENT LIST failed: " <> show reply)

waitUntil :: Int -> Int -> IO Bool -> IO Bool
waitUntil 0 _ _ = pure False
waitUntil attempts delayUs checkFn = do
  ok <- checkFn
  if ok
    then pure True
    else do
      threadDelay delayUs
      waitUntil (attempts - 1) delayUs checkFn

spec :: Spec
spec = do
  describe "Haskavel.Driver.Redis.Config (S5.2-03, S5.2-14)" $ do
    it "redacts RedisUrl and passwords across Show, redactRedisUrl, errors, and redis:status --json" $ do
      let secretPass = "SuperSecretValkeyPass991!"
          rawUrl = "rediss://alice:" <> secretPass <> "@valkey.internal:6380/2"
          src =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("REDIS_URL", rawUrl)
              , ("REDIS_KEY_PREFIX", "prod:app:")
              , ("REDIS_MAX_CONNECTIONS", "24")
              ]
      case parseRedisConfig src of
        Left errs -> expectationFailure ("Expected valid production rediss config, got: " <> show errs)
        Right cfg -> do
          let shown = T.pack (show cfg)
              redacted = redactRedisUrl rawUrl
          shown `shouldNotSatisfy` T.isInfixOf secretPass
          redacted `shouldNotSatisfy` T.isInfixOf secretPass
          redacted `shouldBe` "rediss://alice:<REDACTED>@valkey.internal:6380/2"
          redactRedisUrl "rediss://alice:secret@valkey.internal:6380/0?token=topsecret"
            `shouldBe` "rediss://alice:<REDACTED>@valkey.internal:6380/0"
          redactRedisUrl "rediss://alice:secret@valkey.internal:6380?note=a@b"
            `shouldBe` "rediss://alice:<REDACTED>@valkey.internal:6380"
          cfg.redisSchemeTls `shouldBe` True
          cfg.redisHost `shouldBe` "valkey.internal"
          cfg.redisPort `shouldBe` 6380
          cfg.redisDatabase `shouldBe` 2
          cfg.redisMaxConnections `shouldBe` 24
          -- Exercise redis:status --json CLI command and ensure zero credential leakage
          let ext = redisExtensionWithConfig cfg
          case filter (\c -> c.cmdName == "redis:status") ext.extCommands of
            [statusCmd] -> do
              (outStr, exitCode) <- hCapture [stdout] (statusCmd.cmdRun ["--json"])
              exitCode `shouldBe` ExitSuccess
              let outTxt = T.pack outStr
              outTxt `shouldNotSatisfy` T.isInfixOf secretPass
              case decode (LBS.fromStrict (TE.encodeUtf8 outTxt)) of
                Just (Object obj) -> do
                  KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                  KM.lookup "tls" obj `shouldBe` Just (Bool True)
                  KM.lookup "hasAuth" obj `shouldBe` Just (Bool True)
                  KM.lookup "keyPrefix" obj `shouldBe` Just (String "prod:app:")
                other -> expectationFailure ("Expected JSON object from redis:status, got: " <> show other)
            _ -> expectationFailure "Expected redis:status command in redisExtension"

    it "enforces trailing-colon REDIS_KEY_PREFIX, bounded settings, and Production plaintext TLS guard" $ do
      mkRedisKeyPrefix "app" `shouldSatisfy` either (const True) (const False)
      fmap unRedisKeyPrefix (mkRedisKeyPrefix "app:") `shouldBe` Right "app:"
      mkRedisKeyPrefix "" `shouldSatisfy` either (const True) (const False)
      mkRedisKeyPrefix "bad prefix:" `shouldSatisfy` either (const True) (const False)
      mkRedisKeyPrefix (T.replicate 65 "a" <> ":") `shouldSatisfy` either (const True) (const False)

      let prodPlainSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("REDIS_URL", "redis://:PlainSecret123@127.0.0.1:6379/0")
              ]
      case parseRedisConfig prodPlainSrc of
        Right _ -> expectationFailure "Expected Production plaintext redis:// to fail"
        Left errs -> do
          map (.errKind) errs `shouldSatisfy` (UnsafeProductionDefault `elem`)
          T.pack (show errs) `shouldNotSatisfy` T.isInfixOf "PlainSecret123"

      let prodPlainOptInSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("REDIS_URL", "redis://:PlainSecret123@127.0.0.1:6379/0")
              , ("REDIS_ALLOW_INSECURE_PLAINTEXT", "true")
              ]
      case parseRedisConfig prodPlainOptInSrc of
        Left errs -> expectationFailure ("Expected explicit plaintext opt-in to succeed, got: " <> show errs)
        Right cfg -> cfg.redisAllowInsecurePlaintext `shouldBe` True

      let badBoundsSrc =
            configSourceFromList
              [ ("REDIS_URL", "redis://127.0.0.1:6379/0")
              , ("REDIS_KEY_PREFIX", "no_trailing_colon")
              , ("REDIS_MAX_CONNECTIONS", "0")
              , ("REDIS_CONNECT_TIMEOUT_MS", "10")
              , ("REDIS_COMMAND_TIMEOUT_MS", "5")
              ]
      case parseRedisConfig badBoundsSrc of
        Right _ -> expectationFailure "Expected invalid bounds to fail"
        Left errs -> do
          let keys = map (.errKey) errs
          keys `shouldSatisfy` ("REDIS_KEY_PREFIX" `elem`)
          keys `shouldSatisfy` ("REDIS_MAX_CONNECTIONS" `elem`)
          keys `shouldSatisfy` ("REDIS_CONNECT_TIMEOUT_MS" `elem`)
          keys `shouldSatisfy` ("REDIS_COMMAND_TIMEOUT_MS" `elem`)

  describe "Haskavel.Driver.Redis.Cache (S5.2-06)" $ do
    it
      "enforces SharedExternal scope, TTL < 1ms CacheInvalidTtl, put/get/delete/expiry, and corrupt JSON self-heal"
      $ withLiveValkey "cache"
      $ \_ conn prefix -> do
        (logger, readLogs) <- mkCaptureLogger
        (clk, _) <- mkTestClock (UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 0))
        (metrics, _, _) <- inMemoryMetrics clk 64
        let store = redisCacheStoreWithObs conn prefix logger metrics
        store.cacheScope `shouldBe` SharedExternal "redis"

        k1 <- either (error . show) pure (mkCacheKey "posts:featured")
        -- TTL < 1ms throws CacheInvalidTtl deterministically
        badTtlRes <- try @CacheError (store.cachePut k1 (String "x") 0.0005)
        badTtlRes `shouldBe` Left (CacheInvalidTtl 0.0005)

        -- Put / Get / Delete
        store.cachePut k1 (object ["count" .= (7 :: Int)]) 5
        store.cacheGet k1 `shouldReturn` Just (object ["count" .= (7 :: Int)])
        store.cacheDelete k1
        store.cacheGet k1 `shouldReturn` Nothing

        -- Short TTL expiry
        kExp <- either (error . show) pure (mkCacheKey "posts:short_ttl")
        store.cachePut kExp (String "ephemeral") 0.12
        store.cacheGet kExp `shouldReturn` Just (String "ephemeral")
        threadDelay 220_000
        store.cacheGet kExp `shouldReturn` Nothing

        -- Corrupt JSON self-heal: deletes corrupt key and returns Nothing
        kCorrupt <- either (error . show) pure (mkCacheKey "posts:corrupt")
        let fullCorruptKey = redisCacheFullKey prefix kCorrupt
        _ <- runRedisWithTimeout conn (R.psetex fullCorruptKey 10_000 "{not-valid-json")
        store.cacheGet kCorrupt `shouldReturn` Nothing
        rawAfter <- runRedisWithTimeout conn (R.get fullCorruptKey)
        rawAfter `shouldBe` Right Nothing
        logs <- readLogs
        any (\e -> e.logMessage == "cache.redis.corrupt_payload") logs `shouldBe` True

        -- Complete a fresh write after the reader observes corruption and before repair.
        let replacement = String "fresh"
            writer = logger {writeLog = \_ -> store.cachePut kCorrupt replacement 5}
            reader = redisCacheStoreWithObs conn prefix writer metrics
        _ <- runRedisWithTimeout conn (R.psetex fullCorruptKey 10_000 "{not-valid-json")
        reader.cacheGet kCorrupt `shouldReturn` Nothing
        store.cacheGet kCorrupt `shouldReturn` Just replacement

  describe "Haskavel.Driver.Redis.Session (S5.2-07, S5.2-08, S5.2-09)" $ do
    it
      "stores hashed keys, rotates atomically, and matches PostgreSQL Clock idle/absolute/touch semantics"
      $ withLiveValkey "sess"
      $ \_ conn prefix -> do
        let t0 = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 1000)
        (clk, setTime) <- mkTestClock t0
        let sessCfg =
              defaultSessionConfig
                { idleTimeout = 60
                , absoluteLifetime = 150
                , touchInterval = 10
                }
            store = redisSessionStore conn prefix clk sessCfg

        (sid, rec0) <- store.createSession (Just 42) (Just "203.0.113.5") (Just "HaskavelTest/1.0")
        rec0.accountId `shouldBe` Just 42
        rec0.lastActivityAt `shouldBe` t0
        rec0.expiresAt `shouldBe` addUTCTime 150 t0

        -- Raw cookie SessionId must NEVER appear in Redis keys
        allKeysRes <- runRedisWithTimeout conn (R.keys (TE.encodeUtf8 (unRedisKeyPrefix prefix <> "*")))
        case allKeysRes of
          Right ks ->
            any (TE.encodeUtf8 sid.unSessionId `BS8.isInfixOf`) ks `shouldBe` False
          Left reply -> expectationFailure ("KEYS failed: " <> show reply)

        -- Touch throttling: within touchInterval (5s < 10s), lastActivityAt does NOT advance
        setTime (addUTCTime 5 t0)
        mRec1 <- store.loadSession sid
        fmap (.lastActivityAt) mRec1 `shouldBe` Just t0

        -- Beyond touchInterval (15s >= 10s), lastActivityAt advances to t0 + 15
        let t15 = addUTCTime 15 t0
        setTime t15
        mRec2 <- store.loadSession sid
        fmap (.lastActivityAt) mRec2 `shouldBe` Just t15

        -- Keep active across t15 + 50 (t65), t115, t145 -> still active
        setTime (addUTCTime 65 t0)
        (isJust <$> store.loadSession sid) `shouldReturn` True
        setTime (addUTCTime 115 t0)
        (isJust <$> store.loadSession sid) `shouldReturn` True
        setTime (addUTCTime 145 t0)
        (isJust <$> store.loadSession sid) `shouldReturn` True

        -- Absolute lifetime expiry despite continuous activity (t0 + 151 > expiresAt)
        setTime (addUTCTime 151 t0)
        store.loadSession sid `shouldReturn` Nothing

        -- Idle expiry: new session untouched for > 60s expires
        setTime t0
        (sidIdle, _) <- store.createSession Nothing Nothing Nothing
        setTime (addUTCTime 61 t0)
        store.loadSession sidIdle `shouldReturn` Nothing

        -- Atomic rotation invalidates old key and inherits flash + intendedUrl
        setTime t0
        (sidOld, _) <- store.createSession Nothing (Just "198.51.100.1") Nothing
        store.saveFlash
          sidOld
          (\b -> b {flashNotice = Just "Please sign in", intendedUrl = Just "/posts/new"})
        (sidNew, recNew) <- store.rotateSession sidOld (Just 99) (Just "198.51.100.1") Nothing
        sidNew `shouldNotBe` sidOld
        recNew.accountId `shouldBe` Just 99
        recNew.flashBag.flashNotice `shouldBe` Just "Please sign in"
        recNew.flashBag.intendedUrl `shouldBe` Just "/posts/new"
        store.loadSession sidOld `shouldReturn` Nothing
        (isJust <$> store.loadSession sidNew) `shouldReturn` True

    it
      "preserves all 50 concurrent saveFlash updates via CAS and pops flash strictly once without cjson corruption"
      $ withLiveValkey "flash"
      $ \_ conn prefix -> do
        let t0 = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 2000)
        (clk, _) <- mkTestClock t0
        let store = redisSessionStore conn prefix clk defaultSessionConfig
        (sid, _) <- store.createSession (Just 7) Nothing Nothing

        -- 50 parallel CAS writers adding distinct keys to oldInput + empty array in pendingErrors
        _ <- forConcurrently [1 :: Int .. 50] $ \i ->
          store.saveFlash sid $ \bag ->
            bag
              { oldInput = Map.insert ("k" <> T.pack (show i)) ("v" <> T.pack (show i)) bag.oldInput
              , pendingErrors = KM.insert "emptyArr" (Aeson.Array mempty) bag.pendingErrors
              , intendedUrl = Just "/dashboard"
              }

        mLoaded <- store.loadSession sid
        case mLoaded of
          Nothing -> expectationFailure "Expected session to exist after concurrent saveFlash"
          Just rec -> do
            Map.size rec.flashBag.oldInput `shouldBe` 50
            KM.lookup "emptyArr" rec.flashBag.pendingErrors `shouldBe` Just (Aeson.Array mempty)
            rec.flashBag.intendedUrl `shouldBe` Just "/dashboard"

        -- 16 concurrent popFlash callers: strictly ONE sees the 50-key flash bag
        poppedList <- forConcurrently [1 :: Int .. 16] (\_ -> store.popFlash sid)
        let winners = filter (\(bag, _) -> Map.size bag.oldInput == 50) poppedList
            empties = filter (\(bag, _) -> Map.null bag.oldInput) poppedList
        length winners `shouldBe` 1
        length empties `shouldBe` 15
        case winners of
          [(winBag, csrf)] -> do
            T.null csrf `shouldBe` False
            KM.lookup "emptyArr" winBag.pendingErrors `shouldBe` Just (Aeson.Array mempty)
            winBag.intendedUrl `shouldBe` Just "/dashboard"
          _ -> expectationFailure "Expected strictly one popFlash winner"

        -- intendedUrl stays preserved after one-shot popFlash (parity with postgresSessionStore)
        mAfterPop <- store.loadSession sid
        fmap (.flashBag.intendedUrl) mAfterPop `shouldBe` Just (Just "/dashboard")
        fmap (Map.size . (.flashBag.oldInput)) mAfterPop `shouldBe` Just 0

    it "prunes expired ZSET entries and returns strictly live counts from revokeAccountSessions" $
      withLiveValkey "zset" $ \_ conn prefix -> do
        let t0 = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 3000)
        (clk, setTime) <- mkTestClock t0
        let sessCfg = defaultSessionConfig {idleTimeout = 120, absoluteLifetime = 60}
            store = redisSessionStore conn prefix clk sessCfg

        -- Create 1 session at t0 (expires at t0 + 60)
        (sidExpired, _) <- store.createSession (Just 55) Nothing Nothing
        -- Advance clock to t0 + 70 and create 2 fresh live sessions for account 55
        let t70 = addUTCTime 70 t0
        setTime t70
        (sidLive1, _) <- store.createSession (Just 55) Nothing Nothing
        (sidLive2, _) <- store.createSession (Just 55) Nothing Nothing

        -- Verify ZSET swept sidExpired when sidLive1/sidLive2 were added
        let zsetKey = redisAccountSessionsKey prefix 55
        zcardRes <- runRedisWithTimeout conn (R.zcard zsetKey)
        zcardRes `shouldBe` Right 2

        -- Revoke all except sidLive1: must return strictly live revoked count = 1
        revoked1 <- store.revokeAccountSessions 55 (Just sidLive1)
        revoked1 `shouldBe` 1
        (isJust <$> store.loadSession sidLive1) `shouldReturn` True
        store.loadSession sidLive2 `shouldReturn` Nothing
        store.loadSession sidExpired `shouldReturn` Nothing

        -- Revoke remaining account sessions (simulating account deletion)
        revoked2 <- store.revokeAccountSessions 55 Nothing
        revoked2 `shouldBe` 1
        store.loadSession sidLive1 `shouldReturn` Nothing

  describe "Haskavel.Driver.Redis.RateLimit (S5.2-10)" $ do
    it
      "enforces exact fixed-window quota under 50-way concurrency, self-heals PTTL < 0, and hashes keys"
      $ withLiveValkey "rl"
      $ \_ conn prefix -> do
        let limiter = redisRateLimiter conn prefix
            rule =
              RateLimitRule
                { ruleName = "api"
                , ruleMaxRequests = 10
                , ruleWindowSeconds = 10
                , ruleMatcher = const True
                , ruleKeyExtractor = const (pure "ip:198.51.100.77")
                }
        limiter.rateLimitScope `shouldBe` SharedExternal "redis"

        decisions <-
          forConcurrently [1 :: Int .. 50] (\_ -> limiter.checkAndIncrementRateLimit rule "ip:198.51.100.77")
        let allowed = [remCnt | RateLimitAllowed remCnt _ <- decisions]
            exceeded = [retryDelta | RateLimitExceeded retryDelta <- decisions]
        length allowed `shouldBe` 10
        length exceeded `shouldBe` 40
        all (>= 1) exceeded `shouldBe` True

        -- Raw IP must NEVER appear in Redis keys
        keysRes <- runRedisWithTimeout conn (R.keys (TE.encodeUtf8 (unRedisKeyPrefix prefix <> "rl:*")))
        case keysRes of
          Right ks -> do
            null ks `shouldBe` False
            any ("198.51.100.77" `BS8.isInfixOf`) ks `shouldBe` False
          Left reply -> expectationFailure ("KEYS failed: " <> show reply)

        -- PTTL < 0 self-heal: manually PERSIST a key and confirm next increment restores TTL
        let fullKey = redisRateLimitFullKey prefix "api" "ip:198.51.100.77"
        _ <- runRedisWithTimeout conn (R.persist fullKey)
        pttlBefore <- runRedisWithTimeout conn (R.pttl fullKey)
        pttlBefore `shouldBe` Right (-1)
        _ <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.77"
        pttlAfter <- runRedisWithTimeout conn (R.pttl fullKey)
        case pttlAfter of
          Right ms -> ms `shouldSatisfy` (> 0)
          Left reply -> expectationFailure ("PTTL failed: " <> show reply)

        -- WAI middleware emits 429 + Retry-After
        (clk, _) <- mkTestClock (UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 4000))
        (logger, _) <- mkCaptureLogger
        (metrics, _, _) <- inMemoryMetrics clk 64
        let okApp _ respond = respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{}")
            mwApp = withRateLimitMiddlewareWithPolicy False metrics limiter clk logger [rule] okApp
        resp <- runSession (request (setPath defaultRequest "/api/posts")) mwApp
        simpleStatus resp `shouldBe` status429
        lookup "Retry-After" (simpleHeaders resp) `shouldSatisfy` isJust

  describe "Haskavel.Driver.Redis.PubSub (S5.2-12)" $ do
    it "delivers prefixed PSUBSCRIBE messages on a dedicated connection and cleans up without leaking" $
      withLiveValkey "pubsub" $ \cfg conn prefix -> do
        (logger, _) <- mkCaptureLogger
        receivedQ <- newTQueueIO
        withResourceScope $ \psScope -> do
          ps <- acquireRedisPubSubConn psScope cfg logger
          unsub <-
            psubscribePrefix ps prefix $ \logicalChan payload ->
              atomically (writeTQueue receivedQ (logicalChan, payload))
          ready <- waitPubSubReady ps 3
          ready `shouldBe` True
          nRecv <- publishChannel conn prefix "posts.updated" "{\"id\":42}"
          nRecv `shouldSatisfy` (>= 1)
          gotIt <-
            waitUntil 40 50_000 $ do
              mMsg <- atomically (tryReadTQueue receivedQ)
              case mMsg of
                Just ("posts.updated", "{\"id\":42}") -> pure True
                _ -> pure False
          gotIt `shouldBe` True
          unsub

    it
      "S5.3-06: acquireRedisBroadcastBroker adapts RedisPubSubConn onto BroadcastTransport over live Valkey 8"
      $ withLiveValkey "broadcast"
      $ \cfg conn _ ->
        withResourceScope $ \innerScope -> do
          ps <- acquireRedisPubSubConn innerScope cfg noopLogger
          broker <- acquireRedisBroadcastBroker innerScope conn ps noopLogger
          ready <- waitPubSubReady ps 3
          ready `shouldBe` True
          ch <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
          (evQ, unsub) <- subscribeBrokerChannel broker (Set.singleton ch) Nothing 16
          let msg =
                BroadcastMessage
                  { broadcastChannel = ch
                  , broadcastEvent = "valkey.ping"
                  , broadcastProps = Nothing
                  , broadcastPayload = Just (String "ok")
                  , broadcastExcludeSocketId = Nothing
                  }
          publishBroadcast broker msg
          gotIt <-
            waitUntil 40 50_000 $ do
              emptyQ <- atomically (isEmptyTBQueue evQ)
              pure (not emptyQ)
          gotIt `shouldBe` True
          unsub

  describe "Haskavel.Driver.Redis Pool Lifecycle & CLI Probes (S5.2-13, S5.2-14)" $ do
    it "returns Valkey CLIENT LIST count to baseline within 2s after leaving withResourceScope" $
      withLiveValkey "pool" $ \cfg probeConn _ -> do
        baseline <- countValkeyClients probeConn
        let sizedCfg = cfg {redisMaxConnections = 4}
        withResourceScope $ \innerScope -> do
          innerConn <- acquireRedisConn innerScope sizedCfg
          _ <- forConcurrently [1 :: Int .. 4] (\_ -> runRedisWithTimeout innerConn R.ping)
          duringCount <- countValkeyClients probeConn
          duringCount `shouldSatisfy` (> baseline)
        returned <-
          waitUntil 40 50_000 $ do
            afterCount <- countValkeyClients probeConn
            pure (afterCount <= baseline)
        returned `shouldBe` True

    it "passes live redis:check --json and redis:status --json without leaking passwords" $
      withLiveValkey "cli" $ \cfg _ _ -> do
        -- Reject passwordless connection to password-protected Valkey immediately at startup (NOAUTH)
        case cfg.redisPassword of
          Just _ -> do
            let noAuthUrl =
                  "redis://" <> cfg.redisHost <> ":" <> T.pack (show cfg.redisPort) <> "/0"
                noAuthSrc = configSourceFromList [("REDIS_URL", noAuthUrl), ("REDIS_KEY_PREFIX", "noauth:")]
            noAuthCfg <- either (error . show) pure (parseRedisConfigForMode Test noAuthSrc)
            noAuthRes <- try @RedisDriverError (connectRedisConn noAuthCfg)
            case noAuthRes of
              Right c -> do
                closeRedisConn c
                expectationFailure
                  "Expected passwordless connectRedisConn against requirepass Valkey to fail with RedisAuthError"
              Left err -> err.redisErrKind `shouldBe` RedisAuthError
          Nothing -> pure ()
        let ext = redisExtensionWithConfig cfg
        case ( filter (\c -> c.cmdName == "redis:status") ext.extCommands
             , filter (\c -> c.cmdName == "redis:check") ext.extCommands
             ) of
          ([statusCmd], [checkCmd]) -> do
            (statusOut, statusCode) <- hCapture [stdout, stderr] (statusCmd.cmdRun ["--json"])
            statusCode `shouldBe` ExitSuccess
            (checkOut, checkCode) <- hCapture [stdout, stderr] (checkCmd.cmdRun ["--json"])
            checkCode `shouldBe` ExitSuccess
            case decode (LBS.fromStrict (TE.encodeUtf8 (T.pack checkOut))) of
              Just (Object obj) -> do
                KM.lookup "schemaVersion" obj `shouldBe` Just (Number 1)
                KM.lookup "ok" obj `shouldBe` Just (Bool True)
                KM.lookup "pingOk" obj `shouldBe` Just (Bool True)
                KM.lookup "roundTripOk" obj `shouldBe` Just (Bool True)
              other -> expectationFailure ("Unexpected redis:check JSON: " <> show other)
            case cfg.redisPassword of
              Just _ -> do
                let rawPass = T.takeWhile (/= '@') (T.drop 1 (snd (T.breakOn ":" (T.drop 8 (exposeRedisUrl cfg.redisUrl)))))
                if not (T.null rawPass)
                  then do
                    T.pack statusOut `shouldNotSatisfy` T.isInfixOf rawPass
                    T.pack checkOut `shouldNotSatisfy` T.isInfixOf rawPass
                  else pure ()
              Nothing -> pure ()
          _ -> expectationFailure "Expected redis:status and redis:check commands"

  describe "Haskavel.Driver.Redis Outage Policy & Readiness (S5.2-11)" $ do
    it
      "degrades cache to miss+warn, rate-limit to fail-open/fail-closed 503, sessions to 503, and readyz to 503"
      $ do
        -- Construct a RedisConn pointing to a closed loopback port (simulated outage)
        let deadSrc =
              configSourceFromList
                [ ("REDIS_URL", "redis://127.0.0.1:1/0")
                , ("REDIS_KEY_PREFIX", "outage:")
                , ("REDIS_CONNECT_TIMEOUT_MS", "200")
                , ("REDIS_COMMAND_TIMEOUT_MS", "200")
                ]
        deadCfg <- either (error . show) pure (parseRedisConfigForMode Test deadSrc)
        let deadInfo = buildHedisConnectInfo deadCfg 1 Nothing
        deadRaw <- R.connect deadInfo
        let deadConn = RedisConn {redisRawConn = deadRaw, redisConfig = deadCfg}
        let t0 = UTCTime (fromGregorian 2026 12 6) (secondsToDiffTime 5000)
        (clk, _) <- mkTestClock t0
        (logger, readLogs) <- mkCaptureLogger
        (metrics, readMetrics, _) <- inMemoryMetrics clk 64

        -- 1. Cache degrades to miss + warn + metric (no exception / no 500)
        let cacheStore = redisCacheStoreWithObs deadConn deadCfg.redisKeyPrefix logger metrics
        k <- either (error . show) pure (mkCacheKey "outage:key")
        cacheStore.cacheGet k `shouldReturn` Nothing
        cacheLogs <- readLogs
        any (\e -> e.logMessage == "cache.redis.backend_error" && e.logLevel == LogWarn) cacheLogs
          `shouldBe` True
        ms1 <- readMetrics
        any (\s -> unMetricName s.metricName == "cache.backend.error") ms1 `shouldBe` True

        -- 2. Rate limiter obeys fail-open (200) vs fail-closed (503) + warn + metric
        let limiter = redisRateLimiter deadConn deadCfg.redisKeyPrefix
            rule =
              RateLimitRule
                { ruleName = "api"
                , ruleMaxRequests = 5
                , ruleWindowSeconds = 60
                , ruleMatcher = const True
                , ruleKeyExtractor = const (pure "ip:203.0.113.9")
                }
            okApp _ respond = respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{\"ok\":true}")
            openApp = withRateLimitMiddlewareWithPolicy False metrics limiter clk logger [rule] okApp
            closedApp = withRateLimitMiddlewareWithPolicy True metrics limiter clk logger [rule] okApp

        openResp <- runSession (request (setPath defaultRequest "/api/posts")) openApp
        simpleStatus openResp `shouldBe` status200

        closedResp <- runSession (request (setPath defaultRequest "/api/posts")) closedApp
        simpleStatus closedResp `shouldBe` status503

        ms2 <- readMetrics
        length (filter (\s -> unMetricName s.metricName == "rate_limit.backend.error") ms2)
          `shouldSatisfy` (>= 2)

        -- 3. Session outage returns 503 Service Unavailable via observability middleware (never 500 or guest)
        let sessStore = redisSessionStore deadConn deadCfg.redisKeyPrefix clk defaultSessionConfig
            obsRt =
              RequestObservabilityRuntime
                { obsAppEnv = Production
                , obsConfig = defaultObservabilityConfig Production "haskavel"
                , obsClock = clk
                , obsLogger = logger
                , obsTracer = noopTracer
                , obsMetrics = metrics
                , obsSecretAudit = defaultSecretAuditConfig defaultCoreConfig
                , obsErrorRenderer = defaultErrorPageRenderer "haskavel"
                }
            sessionProtectedApp _ respond = do
              _ <- sessStore.loadSession (SessionId "some-signed-session-id")
              respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{}")
            wrappedSessApp = withRequestObservabilityMiddleware obsRt sessionProtectedApp
        sessResp <- runSession (request (setPath defaultRequest "/api/auth/me")) wrappedSessApp
        simpleStatus sessResp `shouldBe` status503

        -- 4. /readyz with readyzWaiAppWithProbes returns 503 with checks.redis == "unreachable"
        sh <- newShutdownHandle
        let readyzApp =
              readyzWaiAppWithProbes
                (defaultObservabilityConfig Production "haskavel")
                sh
                [ ("database", pure (Right 0.5))
                , ("redis", checkRedisReadiness clk 0.25 deadConn)
                ]
        rzResp <-
          runSession (request (setPath defaultRequest {Wai.requestMethod = methodGet} "/readyz")) readyzApp
        simpleStatus rzResp `shouldBe` status503
        case decode (simpleBody rzResp) of
          Just (Object obj) -> do
            KM.lookup "status" obj `shouldBe` Just (String "not_ready")
            case KM.lookup "checks" obj of
              Just (Object checks) -> do
                KM.lookup "database" checks `shouldBe` Just (String "ok")
                KM.lookup "redis" checks `shouldBe` Just (String "unreachable")
              other -> expectationFailure ("Expected checks object, got: " <> show other)
          other -> expectationFailure ("Unexpected /readyz JSON: " <> show other)

        closeRedisConn deadConn

  describe "Haskavel.Driver.Redis Live TLS & Cluster Guards (S5.2-04, S5.2-05)" $ do
    it
      "validates real rediss:// TLS with REDIS_CA_FILE, rejects system store, and rejects hostname mismatch"
      $ do
        mTlsUrl <- lookupEnv "VALKEY_TLS_URL"
        mCaFile <- lookupEnv "VALKEY_CA_FILE"
        mMismatchUrl <- lookupEnv "VALKEY_TLS_MISMATCH_URL"
        case (mTlsUrl, mCaFile) of
          (Just rawTlsUrl, Just caPath) -> do
            -- 1. Positive: connects with REDIS_CA_FILE
            let okSrc =
                  configSourceFromList
                    [ ("APP_ENV", "production")
                    , ("REDIS_URL", T.pack rawTlsUrl)
                    , ("REDIS_CA_FILE", T.pack caPath)
                    , ("REDIS_KEY_PREFIX", "tls_ok:")
                    ]
            okCfg <- either (error . show) pure (parseRedisConfig okSrc)
            okRes <- checkRedisConnectivity okCfg
            case okRes of
              Right rep -> do
                rep.checkTls `shouldBe` True
                rep.checkPingOk `shouldBe` True
                rep.checkRoundTripOk `shouldBe` True
              Left err -> expectationFailure ("Expected TLS check with REDIS_CA_FILE to pass, got: " <> show err)

            -- 2. Negative: omitting REDIS_CA_FILE (system trust store) must fail TLS verification
            let sysSrc =
                  configSourceFromList
                    [ ("APP_ENV", "production")
                    , ("REDIS_URL", T.pack rawTlsUrl)
                    , ("REDIS_KEY_PREFIX", "tls_sys:")
                    ]
            sysCfg <- either (error . show) pure (parseRedisConfig sysSrc)
            sysRes <- checkRedisConnectivity sysCfg
            case sysRes of
              Right rep -> expectationFailure ("Expected untrusted test CA to fail under system store, got: " <> show rep)
              Left err -> err.redisErrKind `shouldBe` RedisTlsError

            -- 3. Negative: hostname mismatch with same REDIS_CA_FILE must fail TLS verification
            let mismatchRaw = maybe (T.replace "localhost" "127.0.0.1" (T.pack rawTlsUrl)) T.pack mMismatchUrl
                mismatchSrc =
                  configSourceFromList
                    [ ("APP_ENV", "production")
                    , ("REDIS_URL", mismatchRaw)
                    , ("REDIS_CA_FILE", T.pack caPath)
                    , ("REDIS_KEY_PREFIX", "tls_mismatch:")
                    ]
            mismatchCfg <- either (error . show) pure (parseRedisConfig mismatchSrc)
            mismatchRes <- checkRedisConnectivity mismatchCfg
            case mismatchRes of
              Right rep -> expectationFailure ("Expected TLS hostname mismatch to fail, got: " <> show rep)
              Left err -> err.redisErrKind `shouldBe` RedisTlsError
          _ -> pendingWith "Set VALKEY_TLS_URL and VALKEY_CA_FILE to run live rediss:// TLS tests"

    it "rejects cluster-enabled Valkey cleanly at startup with RedisClusterUnsupported" $ do
      mClusterUrl <- lookupEnv "VALKEY_CLUSTER_URL"
      case mClusterUrl of
        Nothing -> pendingWith "Set VALKEY_CLUSTER_URL to run live Redis Cluster guard test"
        Just rawUrl -> do
          let src =
                configSourceFromList
                  [ ("REDIS_URL", T.pack rawUrl)
                  , ("REDIS_KEY_PREFIX", "cluster_probe:")
                  ]
          cfg <- either (error . show) pure (parseRedisConfigForMode Test src)
          res <- try @RedisDriverError (connectRedisConn cfg)
          case res of
            Right conn -> do
              closeRedisConn conn
              expectationFailure "Expected cluster-enabled Valkey to be rejected"
            Left err -> err.redisErrKind `shouldBe` RedisClusterUnsupported
          -- Suppress unused import warning on catMaybes if needed
          length (catMaybes [Just (1 :: Int)]) `shouldBe` 1
