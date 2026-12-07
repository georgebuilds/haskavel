module Haskavel.BroadcastSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (bracket, throwIO, try)
import Data.Aeson (Value (..), eitherDecodeStrict', object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (Argon2Params (..), newPasswordHasher, productionArgon2Params)
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Auth.Throttle (ThrottleConfig (..), inMemoryLoginThrottle)
import Haskavel.Broadcast (
  BroadcastConfig (..),
  BroadcastDriverMode (..),
  BroadcastError (..),
  BroadcastMessage (..),
  Channel (..),
  ChannelType (..),
  broadcastStreamMount,
  channelWireKey,
  closeBroadcastBroker,
  decodeBroadcastEnvelopeBytes,
  defaultBroadcastConfig,
  defaultBroadcastStreamConfig,
  defaultMaxBroadcastPayloadBytes,
  emptyChannelRegistry,
  encodeBroadcastEnvelopeBytes,
  mkChannel,
  newInMemoryBroadcastBroker,
  parseBroadcastConfigForMode,
  parseChannelWireKey,
  publishBroadcast,
  registerPrivateChannel,
  registerPublicChannel,
  triggerBrokerResync,
 )
import Haskavel.Cache (newLocalMemoryCache)
import Haskavel.Config (
  AppEnvMode (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  CoreConfig (..),
  DbDialect (..),
  defaultCoreConfig,
  defaultObservabilityConfig,
 )
import Haskavel.Core.App (AppEnv (..), sessionConfigFromCore)
import Haskavel.Core.Lifecycle (
  newShutdownHandle,
  requestShutdown,
  withRequestTimeoutExcept,
 )
import Haskavel.Observability (
  MetricSample (..),
  MetricsSink (..),
  RequestObservabilityRuntime (..),
  defaultErrorPageRenderer,
  inMemoryMetrics,
  noopTracer,
  unMetricName,
  withRequestObservabilityMiddleware,
 )
import Haskavel.RateLimit (
  defaultBroadcastRateLimitRule,
  isBroadcastStreamRequest,
  newLocalMemoryRateLimiter,
  withRateLimitMiddlewareWithPolicy,
 )
import Haskavel.Routing (mountSubApp)
import Haskavel.Services (
  Clock (..),
  Mailer (..),
  localDiskStorage,
  noopLogger,
  systemClock,
 )
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Haskavel.Web.Session (
  SessionConfig (..),
  SessionRecord (..),
  SessionStore (..),
  SessionStoreUnavailable (..),
  defaultSessionConfig,
  newInMemorySessionStore,
  sessionCookieName,
  signSessionToken,
  withReadOnlySessionLoad,
 )
import Network.HTTP.Types (
  hContentType,
  hCookie,
  status200,
  status401,
  status403,
  status404,
  status503,
  status504,
 )
import Network.Socket (
  AddrInfo (..),
  Socket,
  SocketType (Stream),
  close,
  connect,
  defaultHints,
  getAddrInfo,
  openSocket,
 )
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mkConfigSource :: [(Text, Text)] -> ConfigSource
mkConfigSource pairs =
  let m = Map.fromList [(k, (SourceProcessEnv, v)) | (k, v) <- pairs]
   in ConfigSource {lookupConfigKey = \k -> Map.lookup k m}

mkStubAppEnv :: SessionStore -> (Int -> IO (Maybe Principal)) -> IO AppEnv
mkStubAppEnv sessStore lookupAcct = do
  cacheStore <- newLocalMemoryCache systemClock 128
  rl <- newLocalMemoryRateLimiter systemClock
  throttle <-
    inMemoryLoginThrottle
      systemClock
      ThrottleConfig {maxEmailIpAttempts = 10, maxIpAttempts = 20, windowSeconds = 60}
  sh <- newShutdownHandle
  hasher <- newPasswordHasher 2 (productionArgon2Params {memoryKiB = 8192, iterations = 1})
  stubStorage <- localDiskStorage "/tmp"
  pure
    AppEnv
      { config = defaultCoreConfig
      , dbPool = Nothing
      , clock = systemClock
      , logger = noopLogger
      , mailer = Mailer {sendMail = \_ -> pure ()}
      , storage = stubStorage
      , sessionStore = sessStore
      , passwordHasher = hasher
      , loginThrottle = throttle
      , cache = cacheStore
      , rateLimiter = rl
      , tracer = noopTracer
      , metrics = MetricsSink {recordMetric = \_ _ _ -> pure ()}
      , principalLoader = \acctId -> lookupAcct (fromIntegral acctId)
      , shutdown = sh
      , assetVersion = "test-v1"
      }

openTcpLocal :: Int -> IO Socket
openTcpLocal port = do
  let hints = defaultHints {addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) -> do
      sock <- openSocket addr
      connect sock (addrAddress addr)
      pure sock

readUntilContains :: Socket -> ByteString -> Int -> IO ByteString
readUntilContains sock needle timeoutMicros = go BS.empty
  where
    go acc
      | needle `BS.isInfixOf` acc = pure acc
      | otherwise = do
          mChunk <- timeout timeoutMicros (recv sock 4096)
          case mChunk of
            Nothing -> pure acc
            Just chunk
              | BS.null chunk -> pure acc
              | otherwise -> go (acc <> chunk)

readUntilEof :: Socket -> Int -> IO ByteString
readUntilEof sock timeoutMicros = go BS.empty
  where
    go acc = do
      mChunk <- timeout timeoutMicros (recv sock 4096)
      case mChunk of
        Nothing -> pure acc
        Just chunk
          | BS.null chunk -> pure acc
          | otherwise -> go (acc <> chunk)

spec :: Spec
spec = describe "Haskavel.Broadcast (S5.3-02..S5.3-06 unit and live SSE)" $ do
  it
    "validates channel wire keys, rejects unsupported channel types, and round-trips Inertia 3.11 __inertia envelopes"
    $ do
      pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
      priv <- either (fail . T.unpack) pure (mkChannel PrivateChannel "accounts.42")
      parseChannelWireKey (channelWireKey pub) `shouldBe` Right pub
      parseChannelWireKey (channelWireKey priv) `shouldBe` Right priv
      parseChannelWireKey "presence:room.1" `shouldSatisfy` either (const True) (const False)
      parseChannelWireKey "encrypted-private:secret" `shouldSatisfy` either (const True) (const False)
      mkChannel PublicChannel "bad name with spaces" `shouldSatisfy` either (const True) (const False)

      let msg =
            BroadcastMessage
              { broadcastChannel = priv
              , broadcastEvent = "post.updated"
              , broadcastProps = Just (KM.fromList [("title", String "Live Title")])
              , broadcastPayload = Just (object ["count" .= (3 :: Int)])
              , broadcastExcludeSocketId = Just "sock_abc"
              }
          raw = encodeBroadcastEnvelopeBytes msg
      case eitherDecodeStrict' @Value raw of
        Right (Object o) -> do
          case KM.lookup "__inertia" o of
            Just (Object io) -> do
              KM.lookup "event" io `shouldBe` Just (String "post.updated")
              KM.lookup "socketId" io `shouldBe` Just (String "sock_abc")
            other -> expectationFailure ("Expected __inertia object, got: " <> show other)
        other -> expectationFailure ("Expected JSON object, got: " <> show other)
      decodeBroadcastEnvelopeBytes raw `shouldBe` Right msg

  it "rejects BROADCAST_DRIVER=pgnotify on SQLite and memory in Production unless explicitly allowed" $ do
    parseBroadcastConfigForMode Development DbSqlite (mkConfigSource [("BROADCAST_DRIVER", "pgnotify")])
      `shouldSatisfy` either (const True) (const False)
    parseBroadcastConfigForMode Production DbSqlite (mkConfigSource [])
      `shouldSatisfy` either (const True) (const False)
    parseBroadcastConfigForMode
      Production
      DbSqlite
      (mkConfigSource [("ALLOW_LOCAL_STATE_IN_PRODUCTION", "true")])
      `shouldSatisfy` either (const False) (\c -> c.broadcastDriver == BroadcastInMemory)
    parseBroadcastConfigForMode Production DbPostgres (mkConfigSource [("BROADCAST_DRIVER", "memory")])
      `shouldSatisfy` either (const True) (const False)
    parseBroadcastConfigForMode
      Production
      DbPostgres
      (mkConfigSource [("BROADCAST_DRIVER", "memory"), ("ALLOW_LOCAL_STATE_IN_PRODUCTION", "true")])
      `shouldSatisfy` either (const False) (\c -> c.broadcastDriver == BroadcastInMemory)
    parseBroadcastConfigForMode Development DbPostgres (mkConfigSource [("BROADCAST_DRIVER", "redis")])
      `shouldSatisfy` either (const False) (\c -> c.broadcastDriver == BroadcastExternal "redis")

  it "enforces 7 KiB payload cap on publishBroadcast" $ do
    broker <- newInMemoryBroadcastBroker
    pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
    let bigMsg =
          BroadcastMessage
            { broadcastChannel = pub
            , broadcastEvent = "oversized"
            , broadcastProps = Nothing
            , broadcastPayload = Just (String (T.replicate (defaultMaxBroadcastPayloadBytes + 64) "x"))
            , broadcastExcludeSocketId = Nothing
            }
    res <-
      bracket (pure ()) (const (closeBroadcastBroker broker)) $ \_ ->
        try @BroadcastError (publishBroadcast broker bigMsg)
    case res of
      Left (BroadcastPayloadTooLarge actual limit) -> do
        limit `shouldBe` defaultMaxBroadcastPayloadBytes
        actual `shouldSatisfy` (> limit)
      other -> expectationFailure ("Expected BroadcastPayloadTooLarge, got: " <> show other)

  it
    "S5.3-02: fails closed on guest private auth (401), unauthorized principal (403), unregistered channel (403), and omits permissive CORS"
    $ do
      sessStore <- newInMemorySessionStore systemClock (sessionConfigFromCore defaultCoreConfig)
      let alice =
            Principal
              { principalId = "10"
              , principalAccountId = Just 10
              , principalEmail = Just "alice@example.test"
              , principalDisplayName = Just "Alice"
              , principalRoles = ["member"]
              , principalEmailVerified = True
              , principalSessionId = Nothing
              }
      env <- mkStubAppEnv sessStore (\aid -> pure (if aid == 10 then Just alice else Nothing))
      broker <- newInMemoryBroadcastBroker
      let registry =
            registerPrivateChannel
              ("accounts." `T.isPrefixOf`)
              ( \p ch ->
                  if ch.channelName == "accounts." <> p.principalId
                    then pure (Right ())
                    else pure (Left (PolicyForbidden "broadcast.subscribe" "forbidden"))
              )
              (registerPublicChannel (== "announcements") emptyChannelRegistry)
          scfg = defaultBroadcastStreamConfig broker registry env (defaultBroadcastConfig Development DbSqlite)
          app = mountSubApp [broadcastStreamMount scfg] (\_ r -> r (Wai.responseLBS status404 [] "not found"))

      -- Guest on private channel -> 401
      rGuest <-
        runSession
          (request (setPath defaultRequest "/broadcasting/stream?channels=private:accounts.10"))
          app
      simpleStatus rGuest `shouldBe` status401

      -- Unregistered channel type -> 403
      rPresence <-
        runSession
          (request (setPath defaultRequest "/broadcasting/stream?channels=presence:room.1"))
          app
      simpleStatus rPresence `shouldBe` status403

      -- Unregistered public channel name -> 403
      rUnknown <-
        runSession
          (request (setPath defaultRequest "/broadcasting/stream?channels=public:secret-feed"))
          app
      simpleStatus rUnknown `shouldBe` status403

      -- Arbitrary subpaths under /broadcasting/stream/* must be rejected with 404
      rSubpath <-
        runSession
          (request (setPath defaultRequest "/broadcasting/stream/extra?channels=public:announcements"))
          app
      simpleStatus rSubpath `shouldBe` status404

      -- Authenticated Alice requesting Bob's private channel -> 403
      (sid, _) <- sessStore.createSession (Just 10) Nothing Nothing
      let cookieVal = sessionCookieName <> "=" <> signSessionToken defaultCoreConfig.sessionSecret sid
          bobReq =
            (setPath defaultRequest "/broadcasting/stream?channels=private:accounts.99")
              { Wai.requestHeaders = [(hCookie, cookieVal)]
              }
      rBob <- runSession (request bobReq) app
      simpleStatus rBob `shouldBe` status403
      lookup "Access-Control-Allow-Origin" (simpleHeaders rBob) `shouldBe` Nothing
      closeBroadcastBroker broker

  it
    "S5.3-04: stream survives 3 * HTTP_REQUEST_TIMEOUT_SECONDS, emits heartbeats, honors X-Socket-Id, skips duration histogram distortion, and drains on ShutdownHandle"
    $ do
      sessStore <- newInMemorySessionStore systemClock (sessionConfigFromCore defaultCoreConfig)
      env <- mkStubAppEnv sessStore (const (pure Nothing))
      broker <- newInMemoryBroadcastBroker
      (metricsSink, readRecordedMetrics, _) <- inMemoryMetrics systemClock 256
      let registry = registerPublicChannel (== "announcements") emptyChannelRegistry
          bCfg =
            (defaultBroadcastConfig Development DbSqlite)
              { broadcastHeartbeatInterval = 0.06
              , broadcastRetryMs = 1500
              }
          scfg = defaultBroadcastStreamConfig broker registry env bCfg
          rlRule = defaultBroadcastRateLimitRule 10 60 (const (pure "ip:127.0.0.1"))
          obsRt =
            RequestObservabilityRuntime
              { obsAppEnv = Development
              , obsConfig = defaultObservabilityConfig Development "haskavel"
              , obsClock = systemClock
              , obsLogger = noopLogger
              , obsTracer = noopTracer
              , obsMetrics = metricsSink
              , obsSecretAudit = defaultSecretAuditConfig defaultCoreConfig
              , obsErrorRenderer = defaultErrorPageRenderer "Haskavel"
              }
          slowNormalApp :: Wai.Application
          slowNormalApp req respond =
            case Wai.pathInfo req of
              ["slow"] -> do
                threadDelay 400_000
                respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "slow")
              _ -> respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "ok")
          waiApp =
            withRequestObservabilityMiddleware obsRt
              . withRateLimitMiddlewareWithPolicy False metricsSink env.rateLimiter systemClock noopLogger [rlRule]
              . withRequestTimeoutExcept isBroadcastStreamRequest 0.12 noopLogger
              $ mountSubApp [broadcastStreamMount scfg] slowNormalApp

      -- Confirm non-SSE route still times out with 504
      rSlow <- runSession (request (setPath defaultRequest "/slow")) waiApp
      simpleStatus rSlow `shouldBe` status504

      Warp.testWithApplication (pure waiApp) $ \port -> do
        bracket (openTcpLocal port) close $ \sock -> do
          sendAll
            sock
            "GET /broadcasting/stream?channels=public:announcements&socketId=sock_self HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"
          initialBytes <- readUntilContains sock "event: connected" 2_000_000
          initialBytes `shouldSatisfy` ("text/event-stream" `BS.isInfixOf`)
          initialBytes `shouldSatisfy` ("no-cache, no-transform" `BS.isInfixOf`)
          initialBytes `shouldSatisfy` ("X-Accel-Buffering: no" `BS.isInfixOf`)
          initialBytes `shouldSatisfy` ("retry: 1500" `BS.isInfixOf`)
          initialBytes `shouldSatisfy` (not . ("Access-Control-Allow-Origin" `BS.isInfixOf`))

          -- Wait past 3 * 0.12s = 0.36s (wait 0.45s) to prove timeout exemption + heartbeat emission
          hbBytes <- readUntilContains sock ": heartbeat" 1_000_000
          hbBytes `shouldSatisfy` (": heartbeat" `BS.isInfixOf`)
          threadDelay 420_000

          pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
          -- Broadcast excluded for sock_self must NOT arrive; broadcast from sock_other MUST arrive
          publishBroadcast
            broker
            BroadcastMessage
              { broadcastChannel = pub
              , broadcastEvent = "self.ignored"
              , broadcastProps = Nothing
              , broadcastPayload = Just (String "skip-me")
              , broadcastExcludeSocketId = Just "sock_self"
              }
          publishBroadcast
            broker
            BroadcastMessage
              { broadcastChannel = pub
              , broadcastEvent = "post.published"
              , broadcastProps = Just (KM.fromList [("count", Number 7)])
              , broadcastPayload = Nothing
              , broadcastExcludeSocketId = Just "sock_other"
              }
          evBytes <- readUntilContains sock "post.published" 1_500_000
          evBytes `shouldSatisfy` ("event: inertia.live" `BS.isInfixOf`)
          evBytes `shouldSatisfy` ("post.published" `BS.isInfixOf`)
          evBytes `shouldSatisfy` (not . ("self.ignored" `BS.isInfixOf`))

          -- Trigger resync and verify event: resync
          triggerBrokerResync broker
          resyncBytes <- readUntilContains sock "event: resync" 1_500_000
          resyncBytes `shouldSatisfy` ("event: resync" `BS.isInfixOf`)

          -- Request shutdown and prove stream closes cleanly immediately
          requestShutdown env.shutdown
          _ <- readUntilEof sock 1_500_000
          pure ()

      threadDelay 50_000
      recordedMetrics <- readRecordedMetrics
      -- Only the /slow 504 request should have recorded http.request.duration_ms (not the SSE stream)
      let durationMetrics = filter (\m -> unMetricName m.metricName == "http.request.duration_ms") recordedMetrics
      length durationMetrics `shouldBe` 1
      closeBroadcastBroker broker

  it "S5.3-05: revokeAccountSessions closes an open private SSE stream with event: revoked" $ do
    sessStore <- newInMemorySessionStore systemClock (sessionConfigFromCore defaultCoreConfig)
    let alice =
          Principal
            { principalId = "10"
            , principalAccountId = Just 10
            , principalEmail = Just "alice@example.test"
            , principalDisplayName = Just "Alice"
            , principalRoles = ["member"]
            , principalEmailVerified = True
            , principalSessionId = Nothing
            }
    env <- mkStubAppEnv sessStore (\aid -> pure (if aid == 10 then Just alice else Nothing))
    broker <- newInMemoryBroadcastBroker
    let registry =
          registerPrivateChannel
            ("accounts." `T.isPrefixOf`)
            ( \p ch ->
                if ch.channelName == "accounts." <> p.principalId
                  then pure (Right ())
                  else pure (Left (PolicyForbidden "broadcast.subscribe" "forbidden"))
            )
            emptyChannelRegistry
        bCfg =
          (defaultBroadcastConfig Development DbSqlite)
            { broadcastHeartbeatInterval = 5
            , broadcastRevocationCheckInterval = 0.05
            }
        scfg = defaultBroadcastStreamConfig broker registry env bCfg
        waiApp = mountSubApp [broadcastStreamMount scfg] (\_ r -> r (Wai.responseLBS status200 [] "ok"))

    (sid, _) <- sessStore.createSession (Just 10) Nothing Nothing
    let cookieHdr = BS8.unpack (sessionCookieName <> "=" <> signSessionToken defaultCoreConfig.sessionSecret sid)

    Warp.testWithApplication (pure waiApp) $ \port ->
      bracket (openTcpLocal port) close $ \sock -> do
        sendAll
          sock
          ( BS8.pack $
              "GET /broadcasting/stream?channels=private:accounts.10 HTTP/1.1\r\n"
                <> "Host: 127.0.0.1\r\n"
                <> "Cookie: "
                <> cookieHdr
                <> "\r\n\r\n"
          )
        connected <- readUntilContains sock "event: connected" 2_000_000
        connected `shouldSatisfy` ("event: connected" `BS.isInfixOf`)

        withAsync (threadDelay 50_000 >> sessStore.revokeAccountSessions 10 Nothing) $ \_ -> do
          rest <- readUntilEof sock 2_000_000
          rest `shouldSatisfy` ("event: revoked" `BS.isInfixOf`)

    closeBroadcastBroker broker

  it
    "client-side SSE disconnect exits cleanly without polluting http.request.duration_ms or http.errors.unhandled"
    $ do
      sessStore <- newInMemorySessionStore systemClock (sessionConfigFromCore defaultCoreConfig)
      env <- mkStubAppEnv sessStore (\_ -> pure Nothing)
      broker <- newInMemoryBroadcastBroker
      (obsSink, readRecordedMetrics, _) <- inMemoryMetrics systemClock 256
      let obsRt =
            RequestObservabilityRuntime
              { obsAppEnv = Development
              , obsConfig = defaultObservabilityConfig Development "haskavel"
              , obsClock = systemClock
              , obsLogger = noopLogger
              , obsTracer = noopTracer
              , obsMetrics = obsSink
              , obsSecretAudit = defaultSecretAuditConfig defaultCoreConfig
              , obsErrorRenderer = defaultErrorPageRenderer "Haskavel"
              }
          registry = registerPublicChannel (== "announcements") emptyChannelRegistry
          bCfg =
            (defaultBroadcastConfig Development DbSqlite)
              { broadcastHeartbeatInterval = 0.03
              }
          scfg = defaultBroadcastStreamConfig broker registry env bCfg
          waiApp =
            withRequestObservabilityMiddleware obsRt $
              mountSubApp [broadcastStreamMount scfg] (\_ r -> r (Wai.responseLBS status200 [] "ok"))

      Warp.testWithApplication (pure waiApp) $ \port -> do
        sock <- openTcpLocal port
        sendAll
          sock
          "GET /broadcasting/stream?channels=public:announcements HTTP/1.1\r\nHost: 127.0.0.1\r\n\r\n"
        connected <- readUntilContains sock "event: connected" 2_000_000
        connected `shouldSatisfy` ("event: connected" `BS.isInfixOf`)
        -- Abruptly close client socket before server sends next heartbeat/event
        close sock
        pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
        threadDelay 40_000
        publishBroadcast
          broker
          BroadcastMessage
            { broadcastChannel = pub
            , broadcastEvent = "after.disconnect"
            , broadcastProps = Nothing
            , broadcastPayload = Just (String "should-not-500")
            , broadcastExcludeSocketId = Nothing
            }
        threadDelay 80_000

      recordedMetrics <- readRecordedMetrics
      let durationMetrics = filter (\m -> unMetricName m.metricName == "http.request.duration_ms") recordedMetrics
          unhandledErrors = filter (\m -> unMetricName m.metricName == "http.errors.unhandled") recordedMetrics
      length durationMetrics `shouldBe` 0
      length unhandledErrors `shouldBe` 0
      closeBroadcastBroker broker

  it
    "suppresses session activity-touch under withReadOnlySessionLoad and hides raw SessionStoreUnavailable diagnostics in 503 JSON"
    $ do
      -- withReadOnlySessionLoad verifies revocation/expiry/idle-timeout without advancing lastActivityAt
      let t0 = UTCTime (fromGregorian 2026 12 7) 0
      nowRef <- newIORef t0
      let fakeClock = systemClock {nowUtc = readIORef nowRef}
          sCfg = defaultSessionConfig {idleTimeout = 120, touchInterval = 30}
      store <- newInMemorySessionStore fakeClock sCfg
      (sid, initialRec) <- store.createSession (Just 42) Nothing Nothing
      writeIORef nowRef (addUTCTime 60 t0)
      mRec <- withReadOnlySessionLoad (store.loadSession sid)
      fmap (.lastActivityAt) mRec `shouldBe` Just initialRec.lastActivityAt
      writeIORef nowRef (addUTCTime 125 t0)
      mExpired <- withReadOnlySessionLoad (store.loadSession sid)
      mExpired `shouldBe` Nothing

      -- 503 SSE response must not leak raw SessionStoreUnavailable details
      broker <- newInMemoryBroadcastBroker
      let failingStore =
            store
              { loadSession = const (throwIO (SessionStoreUnavailable "redis://internal-host:6379 ECONNREFUSED"))
              }
      env <- mkStubAppEnv failingStore (\_ -> pure Nothing)
      let registry = registerPrivateChannel (== "posts.1") (\_ _ -> pure (Right ())) emptyChannelRegistry
          scfg = defaultBroadcastStreamConfig broker registry env (defaultBroadcastConfig Development DbSqlite)
          waiApp = mountSubApp [broadcastStreamMount scfg] (\_ r -> r (Wai.responseLBS status200 [] "ok"))
          signedCookie = sessionCookieName <> "=" <> signSessionToken env.config.sessionSecret sid
      resp <-
        runSession
          ( request
              (setPath defaultRequest "/broadcasting/stream?channels=private:posts.1")
                { Wai.requestHeaders = [("Cookie", signedCookie)]
                }
          )
          waiApp
      simpleStatus resp `shouldBe` status503
      simpleBody resp `shouldSatisfy` (not . ("internal-host" `BS.isInfixOf`) . LBS.toStrict)
      closeBroadcastBroker broker
