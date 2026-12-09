module Haskavel.RateLimitSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (SomeException, try)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Data.Word (Word8)
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Config (CoreConfig (..), RateLimitConfig (..), ServerConfig (..), defaultCoreConfig)
import Haskavel.Observability (noopMetrics)
import Haskavel.RateLimit (
  RateLimitDecision (..),
  RateLimitRule (..),
  RateLimiter (..),
  clientIpRateLimitKey,
  defaultApiRateLimitRule,
  defaultWebRateLimitRule,
  isRateLimitExemptRequest,
  mkRateLimitBucketKey,
  newBoundedLocalMemoryRateLimiter,
  newLocalMemoryRateLimiter,
  principalOrIpRateLimitKey,
  withRateLimitMiddleware,
  withRateLimitMiddlewareWithPolicy,
 )
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..), Logger (..))
import Haskavel.Web.Security (parseTrustedProxyCidrs)
import Haskavel.Web.Session (
  SessionStore (..),
  defaultSessionConfig,
  newInMemorySessionStore,
  sessionCookieName,
  signSessionToken,
 )
import Network.HTTP.Types (
  hAccept,
  hContentType,
  hCookie,
  methodPost,
  status200,
  status429,
  status503,
 )
import Network.Socket (SockAddr (..), tupleToHostAddress)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

mkReqFromIp :: (Word8Tuple) -> BS.ByteString -> [(BS.ByteString, BS.ByteString)] -> Wai.Request
mkReqFromIp (a, b, c, d) path rawHdrs =
  let base = setPath defaultRequest path
      hdrs = [(fromCi k, v) | (k, v) <- rawHdrs]
   in base
        { Wai.remoteHost = SockAddrInet 44321 (tupleToHostAddress (a, b, c, d))
        , Wai.requestHeaders = hdrs
        }
  where
    fromCi "X-Forwarded-For" = "X-Forwarded-For"
    fromCi "X-Inertia" = "X-Inertia"
    fromCi "Accept" = hAccept
    fromCi "Cookie" = hCookie
    fromCi _ = "X-Other"

type Word8Tuple = (Word8, Word8, Word8, Word8)

spec :: Spec
spec = describe "Haskavel.RateLimit (RL-02..RL-06 unit)" $ do
  it "RL-02 & RL-06: STM rate limiter enforces fixed windows, Clock rollover, reset, and pruning" $ do
    let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
    clockVar <- newTVarIO t0
    let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
        advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
    limiter <- newLocalMemoryRateLimiter clk
    limiter.rateLimitScope `shouldBe` LocalProcessOnly
    let rule =
          RateLimitRule
            { ruleName = "api"
            , ruleMaxRequests = 2
            , ruleWindowSeconds = 60
            , ruleMatcher = const True
            , ruleKeyExtractor = const (pure "ip:198.51.100.7")
            }

    d1 <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.7"
    d2 <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.7"
    d3 <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.7"
    d1 `shouldBe` RateLimitAllowed 1 60
    d2 `shouldBe` RateLimitAllowed 0 60
    d3 `shouldBe` RateLimitExceeded 60

    -- Another bucket created 30s later stays active while the first expires at t+60
    advance 30
    dOther <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.8"
    dOther `shouldBe` RateLimitAllowed 1 60

    advance 31
    pruned <- limiter.pruneExpiredBuckets
    pruned `shouldBe` 1

    -- Window rollover resets hit count back to 1
    dAfter <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.7"
    dAfter `shouldBe` RateLimitAllowed 1 60

    -- Manual reset clears bucket immediately
    limiter.resetRateLimitKey "api" "ip:198.51.100.7"
    dReset <- limiter.checkAndIncrementRateLimit rule "ip:198.51.100.7"
    dReset `shouldBe` RateLimitAllowed 1 60

  it
    "RL-05: validates proxy CIDRs against spoofed X-Forwarded-For, prefers Principal, and SHA-256 hashes keys"
    $ do
      let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
      clockVar <- newTVarIO t0
      let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
      cidrs <- either (fail . T.unpack) pure (parseTrustedProxyCidrs ["10.0.0.0/8"])
      let untrustedReq =
            mkReqFromIp (203, 0, 113, 9) "/api/posts" [("X-Forwarded-For", "198.51.100.50")]
          trustedReq =
            mkReqFromIp (10, 0, 0, 5) "/api/posts" [("X-Forwarded-For", "198.51.100.50")]

      -- Spoofed X-Forwarded-For from untrusted peer is ignored
      clientIpRateLimitKey True cidrs untrustedReq >>= (`shouldBe` "ip:203.0.113.9")
      -- Trusted proxy CIDR honors X-Forwarded-For
      clientIpRateLimitKey True cidrs trustedReq >>= (`shouldBe` "ip:198.51.100.50")

      -- Authenticated session keys by acct:<id>; guest keys by ip:<addr>
      sessions <- newInMemorySessionStore clk defaultSessionConfig
      (sid, _) <- sessions.createSession (Just 77) (Just "203.0.113.9") Nothing
      let cfg =
            defaultCoreConfig
              { server = defaultCoreConfig.server {trustProxyHeaders = True, trustedProxyCidrs = ["10.0.0.0/8"]}
              }
          signedCookie = sessionCookieName <> "=" <> signSessionToken cfg.sessionSecret sid
          authedReq = mkReqFromIp (203, 0, 113, 9) "/api/posts" [("Cookie", signedCookie)]
      principalOrIpRateLimitKey cfg sessions cidrs authedReq >>= (`shouldBe` "acct:77")
      principalOrIpRateLimitKey cfg sessions cidrs untrustedReq >>= (`shouldBe` "ip:203.0.113.9")

      -- Bucket keys hash subjects via SHA-256 and never store raw IP or account IDs
      let bucketKey = mkRateLimitBucketKey "api" "ip:203.0.113.9"
      T.length bucketKey `shouldBe` (3 + 1 + 64)
      bucketKey `shouldSatisfy` T.isPrefixOf "api:"
      bucketKey `shouldSatisfy` (not . T.isInfixOf "203.0.113.9")
      mkRateLimitBucketKey "api" "acct:77" `shouldSatisfy` (not . T.isInfixOf "acct:77")
      mkRateLimitBucketKey "api" "ip:203.0.113.9"
        `shouldNotBe` mkRateLimitBucketKey "api" "ip:203.0.113.10"

  it
    "RL-03 & RL-04: emits X-RateLimit-* headers, 429 JSON/HTML + Retry-After, and bypasses /healthz, /readyz, /build/*"
    $ do
      let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 1000)
      clockVar <- newTVarIO t0
      logsVar <- newTVarIO ([] :: [LogEntry])
      let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
          logger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
              }
      limiter <- newLocalMemoryRateLimiter clk
      let rlCfg =
            RateLimitConfig
              { rateLimitDriver = defaultCoreConfig.rateLimit.rateLimitDriver
              , apiMaxRequests = 2
              , apiWindowSeconds = 60
              , webMaxRequests = 1
              , webWindowSeconds = 60
              , rateLimitFailClosed = False
              }
          keyFn = clientIpRateLimitKey False []
          rules = [defaultApiRateLimitRule rlCfg keyFn, defaultWebRateLimitRule rlCfg keyFn]
          okApp :: Wai.Application
          okApp _ respond =
            respond (Wai.responseLBS status200 [(hContentType, "text/plain; charset=utf-8")] "ok")
          wrapped = withRateLimitMiddleware limiter clk logger rules okApp

      -- Exempt request checks
      isRateLimitExemptRequest (mkReqFromIp (203, 0, 113, 1) "/healthz" []) `shouldBe` True
      isRateLimitExemptRequest (mkReqFromIp (203, 0, 113, 1) "/readyz" []) `shouldBe` True
      isRateLimitExemptRequest (mkReqFromIp (203, 0, 113, 1) "/build/assets/app.js" []) `shouldBe` True
      isRateLimitExemptRequest
        ((mkReqFromIp (203, 0, 113, 1) "/build/assets/app.js" []) {Wai.requestMethod = methodPost})
        `shouldBe` False
      isRateLimitExemptRequest (mkReqFromIp (203, 0, 113, 1) "/api/posts" []) `shouldBe` False

      -- API requests: 2 allowed with X-RateLimit-* headers, 3rd returns 429 JSON + Retry-After
      let apiReq = mkReqFromIp (203, 0, 113, 5) "/api/posts" []
      (r1, r2, r3) <-
        runSession
          ((,,) <$> request apiReq <*> request apiReq <*> request apiReq)
          wrapped
      simpleStatus r1 `shouldBe` status200
      lookup "X-RateLimit-Limit" (simpleHeaders r1) `shouldBe` Just "2"
      lookup "X-RateLimit-Remaining" (simpleHeaders r1) `shouldBe` Just "1"
      lookup "X-RateLimit-Reset" (simpleHeaders r1) `shouldSatisfy` maybe False (not . BS.null)

      simpleStatus r2 `shouldBe` status200
      lookup "X-RateLimit-Remaining" (simpleHeaders r2) `shouldBe` Just "0"

      simpleStatus r3 `shouldBe` status429
      lookup "Retry-After" (simpleHeaders r3) `shouldBe` Just "60"
      lookup "X-RateLimit-Remaining" (simpleHeaders r3) `shouldBe` Just "0"
      lookup hContentType (simpleHeaders r3) `shouldBe` Just "application/json; charset=utf-8"
      case Aeson.eitherDecode @Aeson.Value (simpleBody r3) of
        Right (Aeson.Object _) -> pure ()
        other -> expectationFailure ("Expected JSON 429 payload, got: " <> show other)

      -- Plain browser HTML request exceeds web limit -> 429 HTML; Inertia request -> 429 JSON
      let webReq = mkReqFromIp (203, 0, 113, 5) "/posts" []
          inertiaReq = mkReqFromIp (203, 0, 113, 5) "/posts" [("X-Inertia", "true")]
      (w1, w2, w3) <-
        runSession
          ((,,) <$> request webReq <*> request webReq <*> request inertiaReq)
          wrapped
      simpleStatus w1 `shouldBe` status200
      simpleStatus w2 `shouldBe` status429
      lookup hContentType (simpleHeaders w2) `shouldBe` Just "text/html; charset=utf-8"
      lookup "Retry-After" (simpleHeaders w2) `shouldBe` Just "60"
      LBS.toStrict (simpleBody w2) `shouldSatisfy` ("429 Too Many Requests" `BS.isInfixOf`)

      simpleStatus w3 `shouldBe` status429
      lookup hContentType (simpleHeaders w3) `shouldBe` Just "application/json; charset=utf-8"

      -- Health probes and /build/* bypass rate limiting even after web & api buckets are exhausted
      (hz, rz, bld) <-
        runSession
          ( (,,)
              <$> request (mkReqFromIp (203, 0, 113, 5) "/healthz" [])
              <*> request (mkReqFromIp (203, 0, 113, 5) "/readyz" [])
              <*> request (mkReqFromIp (203, 0, 113, 5) "/build/app.js" [])
          )
          wrapped
      simpleStatus hz `shouldBe` status200
      simpleStatus rz `shouldBe` status200
      simpleStatus bld `shouldBe` status200

      -- Warning logs never include raw IP addresses
      logs <- readTVarIO logsVar
      let exceededLogs = filter (\e -> e.logMessage == "http.rate_limit.exceeded") logs
      length exceededLogs `shouldSatisfy` (>= 3)
      all (\e -> not (T.isInfixOf "203.0.113.5" (T.pack (show e)))) exceededLogs `shouldBe` True

  it
    "M-08: bounds newBoundedLocalMemoryRateLimiter map size by sweeping expired entries and evicting oldest"
    $ do
      let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 2000)
      clockVar <- newTVarIO t0
      let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
          advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
          rule =
            RateLimitRule
              { ruleName = "bounded"
              , ruleMaxRequests = 1
              , ruleWindowSeconds = 60
              , ruleMatcher = const True
              , ruleKeyExtractor = const (pure "unused")
              }
      limiter <- newBoundedLocalMemoryRateLimiter clk 2
      -- Insert k1 at t=0, k2 at t=10 -> both live, at capacity 2
      limiter.checkAndIncrementRateLimit rule "k1" >>= (`shouldBe` RateLimitAllowed 0 60)
      advance 10
      limiter.checkAndIncrementRateLimit rule "k2" >>= (`shouldBe` RateLimitAllowed 0 60)
      -- Insert k3 at t=20 -> evicts oldest (k1) so map stays bounded at 2
      advance 10
      limiter.checkAndIncrementRateLimit rule "k3" >>= (`shouldBe` RateLimitAllowed 0 60)
      -- k1 was evicted so hitting k1 again starts a fresh window (Allowed instead of Exceeded)
      limiter.checkAndIncrementRateLimit rule "k1" >>= (`shouldBe` RateLimitAllowed 0 60)

  it
    "propagates SharedPostgres backend exceptions while degrading SharedExternal backends per failClosed policy"
    $ do
      let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 3000)
          clk = Clock {nowUtc = pure t0, monotonicNsec = pure 0}
          logger = Logger {minLogLevel = LogWarn, writeLog = \_ -> pure ()}
          rule =
            RateLimitRule
              { ruleName = "api"
              , ruleMaxRequests = 5
              , ruleWindowSeconds = 60
              , ruleMatcher = const True
              , ruleKeyExtractor = const (pure "subject-1")
              }
          mkFailingLimiter scope =
            RateLimiter
              { rateLimitScope = scope
              , checkAndIncrementRateLimit = \_ _ -> ioError (userError "backend unavailable")
              , resetRateLimitKey = \_ _ -> pure ()
              , pruneExpiredBuckets = pure 0
              }
          okApp :: Wai.Application
          okApp _ respond =
            respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{\"ok\":true}")
          req = mkReqFromIp (203, 0, 113, 9) "/api/health" []

      -- SharedPostgres errors propagate untouched (preserving Production 500 correlation)
      let pgApp =
            withRateLimitMiddlewareWithPolicy
              False
              noopMetrics
              (mkFailingLimiter SharedPostgres)
              clk
              logger
              [rule]
              okApp
      pgOutcome <- try @SomeException (runSession (request req) pgApp)
      case pgOutcome of
        Left _ -> pure ()
        Right resp ->
          expectationFailure
            ("Expected SharedPostgres exception to propagate, got: " <> show (simpleStatus resp))

      -- SharedExternal errors obey fail-open (200) vs fail-closed (503)
      let extOpenApp =
            withRateLimitMiddlewareWithPolicy
              False
              noopMetrics
              (mkFailingLimiter (SharedExternal "redis"))
              clk
              logger
              [rule]
              okApp
          extClosedApp =
            withRateLimitMiddlewareWithPolicy
              True
              noopMetrics
              (mkFailingLimiter (SharedExternal "redis"))
              clk
              logger
              [rule]
              okApp
      openResp <- runSession (request req) extOpenApp
      simpleStatus openResp `shouldBe` status200
      closedResp <- runSession (request req) extClosedApp
      simpleStatus closedResp `shouldBe` status503
