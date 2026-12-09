module Haskavel.RateLimit (
  RateLimitRule (..),
  RateLimitDecision (..),
  RateLimiter (..),
  mkRateLimitBucketKey,
  clientIpRateLimitKey,
  principalOrIpRateLimitKey,
  defaultApiRateLimitRule,
  defaultWebRateLimitRule,
  defaultBroadcastRateLimitRule,
  isBroadcastStreamRequest,
  isRateLimitExemptRequest,
  defaultLocalRateLimitMaxEntries,
  newLocalMemoryRateLimiter,
  newBoundedLocalMemoryRateLimiter,
  postgresRateLimiter,
  withRateLimitMiddleware,
  withRateLimitMiddlewareWithPolicy,
) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, stateTVar)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (void)
import Control.Monad.Reader (runReaderT)
import Data.Aeson (encode, object, toJSON, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List (find, minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Database.Persist.Sql (
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
  toPersistValue,
 )
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Config (CoreConfig (..), RateLimitConfig (..), ServerConfig (..))
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Data.Sqlite (sqlBackendDialect)
import Haskavel.Data.Tx (extractSimpleConn)
import Haskavel.Observability (
  MetricName,
  MetricValue (..),
  MetricsSink (..),
  mkMetricName,
  noopMetrics,
 )
import Haskavel.Services (Clock (..), LogLevel (..), Logger, logWithClock)
import Haskavel.Web.Security (ParsedCidr, ProxyResolution (..), resolveProxyContext)
import Haskavel.Web.Session (
  SessionRecord (..),
  SessionStore (..),
  loadRequestSessionMemoized,
 )
import Network.HTTP.Types (
  Header,
  HeaderName,
  hAccept,
  hContentType,
  methodGet,
  methodHead,
  status429,
  status503,
 )
import Network.Wai qualified as Wai

data RateLimitRule = RateLimitRule
  { ruleName :: !Text
  , ruleMaxRequests :: !Int
  , ruleWindowSeconds :: !NominalDiffTime
  , ruleMatcher :: Wai.Request -> Bool
  , ruleKeyExtractor :: Wai.Request -> IO Text
  }

data RateLimitDecision
  = -- | Remaining requests in the current window and seconds until window reset
    RateLimitAllowed !Int !NominalDiffTime
  | -- | Seconds until the caller may retry (>= 1)
    RateLimitExceeded !NominalDiffTime
  deriving stock (Eq, Show)

data RateLimiter = RateLimiter
  { rateLimitScope :: !CacheBackendScope
  , checkAndIncrementRateLimit :: RateLimitRule -> Text -> IO RateLimitDecision
  , resetRateLimitKey :: Text -> Text -> IO ()
  , pruneExpiredBuckets :: IO Int64
  }

{- | Computes a bounded SHA-256 bucket key: @\<ruleName\>:\<sha256-hex\>@ (max 250 chars).
Raw IP addresses and account IDs never sit in cleartext inside @rate_limit_bucket@.
-}
mkRateLimitBucketKey :: Text -> Text -> Text
mkRateLimitBucketKey rawRule subject =
  let cleanedRule =
        let stripped = T.take 185 (T.strip rawRule)
         in if T.null stripped then "default" else stripped
      digestHex = (hashTokenSha256 subject).unTokenHash
   in cleanedRule <> ":" <> digestHex

-- | Extracts CIDR-validated client IP via 'Haskavel.Web.Security.resolveProxyContext'.
clientIpRateLimitKey :: Bool -> [ParsedCidr] -> Wai.Request -> IO Text
clientIpRateLimitKey trustProxy cidrs req =
  let proxyRes = resolveProxyContext trustProxy cidrs req
   in pure ("ip:" <> proxyRes.resolvedClientIp)

-- | Keys authenticated requests by @acct:\<accountId\>@ and guests by CIDR-validated @ip:\<clientIp\>@.
principalOrIpRateLimitKey :: CoreConfig -> SessionStore -> [ParsedCidr] -> Wai.Request -> IO Text
principalOrIpRateLimitKey cfg sessionStore cidrs req = do
  mSess <- loadRequestSessionMemoized sessionStore cfg.sessionSecret req
  case mSess >>= (\(_, rec) -> rec.accountId) of
    Just acctId -> pure ("acct:" <> T.pack (show acctId))
    Nothing -> clientIpRateLimitKey cfg.server.trustProxyHeaders cidrs req

defaultApiRateLimitRule :: RateLimitConfig -> (Wai.Request -> IO Text) -> RateLimitRule
defaultApiRateLimitRule cfg keyExtractor =
  RateLimitRule
    { ruleName = "api"
    , ruleMaxRequests = cfg.apiMaxRequests
    , ruleWindowSeconds = cfg.apiWindowSeconds
    , ruleMatcher = \req ->
        case Wai.pathInfo req of
          ("api" : _) -> True
          _ -> False
    , ruleKeyExtractor = keyExtractor
    }

defaultWebRateLimitRule :: RateLimitConfig -> (Wai.Request -> IO Text) -> RateLimitRule
defaultWebRateLimitRule cfg keyExtractor =
  RateLimitRule
    { ruleName = "web"
    , ruleMaxRequests = cfg.webMaxRequests
    , ruleWindowSeconds = cfg.webWindowSeconds
    , ruleMatcher = \req ->
        case Wai.pathInfo req of
          ("api" : _) -> False
          _ -> True
    , ruleKeyExtractor = keyExtractor
    }

-- | Returns True for GET /broadcasting/stream SSE endpoints (connect admission is rate-limited once; active stream frames never trigger post-admission counting).
isBroadcastStreamRequest :: Wai.Request -> Bool
isBroadcastStreamRequest req =
  Wai.requestMethod req == methodGet && Wai.pathInfo req == ["broadcasting", "stream"]

-- | Dedicated connect-admission rate-limit rule for SSE streams (never applied post-admission).
defaultBroadcastRateLimitRule :: Int -> NominalDiffTime -> (Wai.Request -> IO Text) -> RateLimitRule
defaultBroadcastRateLimitRule maxConnects windowSecs keyExtractor =
  RateLimitRule
    { ruleName = "broadcast"
    , ruleMaxRequests = max 1 maxConnects
    , ruleWindowSeconds = max 1 windowSecs
    , ruleMatcher = isBroadcastStreamRequest
    , ruleKeyExtractor = keyExtractor
    }

-- | Returns True for GET/HEAD /healthz, GET/HEAD /readyz, and /build/* static assets.
isRateLimitExemptRequest :: Wai.Request -> Bool
isRateLimitExemptRequest req =
  let method = Wai.requestMethod req
      isSafeProbeMethod = method == methodGet || method == methodHead
   in case Wai.pathInfo req of
        ["healthz"] -> isSafeProbeMethod
        ["readyz"] -> isSafeProbeMethod
        ("build" : _) -> isSafeProbeMethod
        _ -> False

decisionFromHit :: Int -> UTCTime -> Int -> UTCTime -> RateLimitDecision
decisionFromHit maxReqs now hitCount expiresAt =
  let resetDelta = max 1 (diffUTCTime expiresAt now)
   in if hitCount <= maxReqs
        then RateLimitAllowed (maxReqs - hitCount) resetDelta
        else RateLimitExceeded resetDelta

defaultLocalRateLimitMaxEntries :: Int
defaultLocalRateLimitMaxEntries = 10_000

-- | Process-local STM fixed-window rate limiter tagged 'LocalProcessOnly'.
newLocalMemoryRateLimiter :: Clock -> IO RateLimiter
newLocalMemoryRateLimiter clock =
  newBoundedLocalMemoryRateLimiter clock defaultLocalRateLimitMaxEntries

-- | Bounded process-local STM fixed-window rate limiter sweeping expired keys and evicting the oldest entry at capacity.
newBoundedLocalMemoryRateLimiter :: Clock -> Int -> IO RateLimiter
newBoundedLocalMemoryRateLimiter clock rawMaxEntries = do
  let maxEntries = max 1 rawMaxEntries
  bucketsVar <- newTVarIO (Map.empty :: Map Text (UTCTime, Int, UTCTime))
  pure
    RateLimiter
      { rateLimitScope = LocalProcessOnly
      , checkAndIncrementRateLimit = \rule subject -> do
          now <- clock.nowUtc
          let maxReqs = max 1 rule.ruleMaxRequests
              winSecs = max 1 rule.ruleWindowSeconds
              newExpiresAt = addUTCTime winSecs now
              bucketKey = mkRateLimitBucketKey rule.ruleName subject
          (hitCount, expiresAt) <-
            atomically $ stateTVar bucketsVar $ \m ->
              case Map.lookup bucketKey m of
                Just (winStart, prevCount, prevExp)
                  | prevExp > now ->
                      let nextCount = min (prevCount + 1) 2147483647
                       in ((nextCount, prevExp), Map.insert bucketKey (winStart, nextCount, prevExp) m)
                _ ->
                  let mWithoutKey = Map.delete bucketKey m
                      mBounded =
                        if Map.size mWithoutKey < maxEntries
                          then mWithoutKey
                          else
                            let live = Map.filter (\(_, _, expAt) -> expAt > now) mWithoutKey
                             in if Map.size live < maxEntries
                                  then live
                                  else case Map.toList live of
                                    [] -> live
                                    entries ->
                                      let (evictKey, _) =
                                            minimumBy (comparing (\(_, (ws, _, ea)) -> (ea, ws))) entries
                                       in Map.delete evictKey live
                   in ((1, newExpiresAt), Map.insert bucketKey (now, 1, newExpiresAt) mBounded)
          pure (decisionFromHit maxReqs now hitCount expiresAt)
      , resetRateLimitKey = \rName subject ->
          let bucketKey = mkRateLimitBucketKey rName subject
           in atomically $ modifyTVar' bucketsVar (Map.delete bucketKey)
      , pruneExpiredBuckets = do
          now <- clock.nowUtc
          atomically $ stateTVar bucketsVar $ \m ->
            let (live, expired) = Map.partition (\(_, _, expAt) -> expAt > now) m
             in (fromIntegral (Map.size expired), live)
      }

{- | Race-free atomic PostgreSQL 16 (and SQLite 3 dev/test companion) fixed-window
rate limiter backed by @rate_limit_bucket@.
-}
postgresRateLimiter :: Pool SqlBackend -> Clock -> RateLimiter
postgresRateLimiter pool clock =
  RateLimiter
    { rateLimitScope = SharedPostgres
    , checkAndIncrementRateLimit = \rule subject -> do
        now <- clock.nowUtc
        let maxReqs = max 1 rule.ruleMaxRequests
            winSecs = max 1 rule.ruleWindowSeconds
            newExpiresAt = addUTCTime winSecs now
            bucketKey = mkRateLimitBucketKey rule.ruleName subject
        (hitCount, expiresAt) <-
          withResource pool $ \backend ->
            case sqlBackendDialect backend of
              DbPostgres -> do
                conn <- extractSimpleConn backend
                rows <-
                  PG.query
                    conn
                    "INSERT INTO rate_limit_bucket (bucket_key, window_start, hit_count, expires_at, updated_at) \
                    \VALUES (?, ?, 1, ?, ?) \
                    \ON CONFLICT (bucket_key) DO UPDATE \
                    \  SET window_start = CASE \
                    \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN EXCLUDED.window_start \
                    \        ELSE rate_limit_bucket.window_start \
                    \      END, \
                    \      hit_count = CASE \
                    \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN 1 \
                    \        ELSE LEAST(rate_limit_bucket.hit_count + 1, 2147483647) \
                    \      END, \
                    \      expires_at = CASE \
                    \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN EXCLUDED.expires_at \
                    \        ELSE rate_limit_bucket.expires_at \
                    \      END, \
                    \      updated_at = EXCLUDED.updated_at \
                    \RETURNING hit_count, expires_at"
                    (bucketKey, now, newExpiresAt, now) ::
                    IO [(Int, UTCTime)]
                case rows of
                  [(cnt, expAt)] -> pure (cnt, expAt)
                  _ -> pure (1, newExpiresAt)
              DbSqlite -> do
                rows <-
                  runReaderT
                    ( rawSql
                        "INSERT INTO rate_limit_bucket (bucket_key, window_start, hit_count, expires_at, updated_at) \
                        \VALUES (?, ?, 1, ?, ?) \
                        \ON CONFLICT (bucket_key) DO UPDATE \
                        \  SET window_start = CASE \
                        \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN EXCLUDED.window_start \
                        \        ELSE rate_limit_bucket.window_start \
                        \      END, \
                        \      hit_count = CASE \
                        \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN 1 \
                        \        ELSE MIN(rate_limit_bucket.hit_count + 1, 2147483647) \
                        \      END, \
                        \      expires_at = CASE \
                        \        WHEN rate_limit_bucket.expires_at <= EXCLUDED.window_start THEN EXCLUDED.expires_at \
                        \        ELSE rate_limit_bucket.expires_at \
                        \      END, \
                        \      updated_at = EXCLUDED.updated_at \
                        \RETURNING hit_count, expires_at"
                        [ toPersistValue bucketKey
                        , toPersistValue now
                        , toPersistValue newExpiresAt
                        , toPersistValue now
                        ]
                    )
                    backend ::
                    IO [(Single Int, Single UTCTime)]
                case rows of
                  [(Single cnt, Single expAt)] -> pure (cnt, expAt)
                  _ -> pure (1, newExpiresAt)
        pure (decisionFromHit maxReqs now hitCount expiresAt)
    , resetRateLimitKey = \rName subject ->
        let bucketKey = mkRateLimitBucketKey rName subject
         in withResource pool $ \backend ->
              case sqlBackendDialect backend of
                DbPostgres -> do
                  conn <- extractSimpleConn backend
                  void $
                    PG.execute
                      conn
                      "DELETE FROM rate_limit_bucket WHERE bucket_key = ?"
                      (PG.Only bucketKey)
                DbSqlite ->
                  runReaderT
                    ( rawExecute
                        "DELETE FROM rate_limit_bucket WHERE bucket_key = ?"
                        [toPersistValue bucketKey]
                    )
                    backend
    , pruneExpiredBuckets = do
        now <- clock.nowUtc
        withResource pool $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PG.execute
                conn
                "DELETE FROM rate_limit_bucket WHERE expires_at <= ?"
                (PG.Only now)
            DbSqlite ->
              runReaderT
                ( rawExecuteCount
                    "DELETE FROM rate_limit_bucket WHERE expires_at <= ?"
                    [toPersistValue now]
                )
                backend
    }

hXRateLimitLimit, hXRateLimitRemaining, hXRateLimitReset, hRetryAfter :: HeaderName
hXRateLimitLimit = "X-RateLimit-Limit"
hXRateLimitRemaining = "X-RateLimit-Remaining"
hXRateLimitReset = "X-RateLimit-Reset"
hRetryAfter = "Retry-After"

withRateLimitHeaders :: Int -> Int -> Int64 -> [Header] -> [Header]
withRateLimitHeaders maxReqs remaining resetEpoch existing =
  let rlNames = [hXRateLimitLimit, hXRateLimitRemaining, hXRateLimitReset]
      kept = filter (\(k, _) -> k `notElem` rlNames) existing
   in (hXRateLimitLimit, BS8.pack (show maxReqs))
        : (hXRateLimitRemaining, BS8.pack (show remaining))
        : (hXRateLimitReset, BS8.pack (show resetEpoch))
        : kept

rateLimitBackendErrorMetric :: MetricName
rateLimitBackendErrorMetric =
  case mkMetricName "rate_limit.backend.error" of
    Right mn -> mn
    Left err -> error ("Invalid internal rate-limit metric name: " <> T.unpack err)

withRateLimitMiddleware :: RateLimiter -> Clock -> Logger -> [RateLimitRule] -> Wai.Middleware
withRateLimitMiddleware = withRateLimitMiddlewareWithPolicy False noopMetrics

{- | Rate-limiting WAI middleware with explicit external-backend outage policy:
for external shared backends ('SharedExternal'), when @failClosed == False@
(default), backend transport/timeout errors fail open with a structured warning
log and @rate_limit.backend.error@ metric; when @failClosed == True@, external
backend errors return HTTP @503 Service Unavailable@. Primary database
('SharedPostgres') and process-local ('LocalProcessOnly') backend errors
propagate untouched so unhandled SQL/schema faults still produce correlated
HTTP @500@ responses. Async exceptions always propagate immediately.
-}
withRateLimitMiddlewareWithPolicy ::
  Bool ->
  MetricsSink ->
  RateLimiter ->
  Clock ->
  Logger ->
  [RateLimitRule] ->
  Wai.Middleware
withRateLimitMiddlewareWithPolicy failClosed metrics limiter clock logger rules app req respond
  | isRateLimitExemptRequest req = app req respond
  | otherwise =
      case find (\r -> r.ruleMatcher req) rules of
        Nothing -> app req respond
        Just rule -> do
          subject <- rule.ruleKeyExtractor req
          outcome <-
            case limiter.rateLimitScope of
              SharedExternal _ ->
                try @SomeException (limiter.checkAndIncrementRateLimit rule subject)
              _ ->
                Right <$> limiter.checkAndIncrementRateLimit rule subject
          case outcome of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> do
                  let policyMode :: Text
                      policyMode = if failClosed then "fail_closed" else "fail_open"
                  metrics.recordMetric
                    rateLimitBackendErrorMetric
                    (Map.fromList [("mode", policyMode), ("rule", rule.ruleName)])
                    (MetricCounter 1)
                  logWithClock
                    clock
                    logger
                    LogWarn
                    Nothing
                    "http.rate_limit.backend_error"
                    ( Map.fromList
                        [ ("method", toJSON (TE.decodeUtf8Lenient (Wai.requestMethod req)))
                        , ("mode", toJSON policyMode)
                        , ("path", toJSON (TE.decodeUtf8Lenient (Wai.rawPathInfo req)))
                        , ("rule", toJSON rule.ruleName)
                        ]
                    )
                  if failClosed
                    then respond (rateLimitUnavailableResponse req)
                    else app req respond
            Right decision -> do
              now <- clock.nowUtc
              let maxReqs = max 1 rule.ruleMaxRequests
              case decision of
                RateLimitAllowed remaining resetDelta -> do
                  let resetEpoch :: Int64
                      resetEpoch = ceiling (utcTimeToPOSIXSeconds (addUTCTime resetDelta now))
                  app req $ \resp ->
                    respond (Wai.mapResponseHeaders (withRateLimitHeaders maxReqs remaining resetEpoch) resp)
                RateLimitExceeded retryDelta -> do
                  let retrySecs :: Int
                      retrySecs = max 1 (ceiling retryDelta)
                      resetEpoch :: Int64
                      resetEpoch = ceiling (utcTimeToPOSIXSeconds (addUTCTime retryDelta now))
                  logWithClock
                    clock
                    logger
                    LogWarn
                    Nothing
                    "http.rate_limit.exceeded"
                    ( Map.fromList
                        [ ("method", toJSON (TE.decodeUtf8Lenient (Wai.requestMethod req)))
                        , ("path", toJSON (TE.decodeUtf8Lenient (Wai.rawPathInfo req)))
                        , ("retryAfterSeconds", toJSON retrySecs)
                        , ("rule", toJSON rule.ruleName)
                        ]
                    )
                  respond (rateLimitedResponse req maxReqs retrySecs resetEpoch)

rateLimitUnavailableResponse :: Wai.Request -> Wai.Response
rateLimitUnavailableResponse req =
  let hdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      isApiPath =
        case Wai.pathInfo req of
          ("api" : _) -> True
          _ -> False
      wantsJson =
        isApiPath
          || isInertia
          || maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept hdrs)
      baseHeaders =
        [ ("Cache-Control", "no-store")
        , (hRetryAfter, "5")
        ]
   in if wantsJson
        then
          let body =
                encode
                  ( object
                      [ "error" .= ("Rate limiter temporarily unavailable. Please retry shortly." :: Text)
                      ]
                  )
              ctHdrs =
                (hContentType, "application/json; charset=utf-8")
                  : ([("Vary", "X-Inertia, Accept") | isInertia] <> baseHeaders)
           in Wai.responseLBS status503 ctHdrs body
        else
          let body :: LBS.ByteString
              body =
                LBS.fromStrict $
                  TE.encodeUtf8
                    "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>503 Service Unavailable</title></head>\
                    \<body><h1>503 Service Unavailable</h1>\
                    \<p>Rate limiting is temporarily unavailable. Please retry shortly.</p></body></html>"
           in Wai.responseLBS
                status503
                ((hContentType, "text/html; charset=utf-8") : baseHeaders)
                body

rateLimitedResponse :: Wai.Request -> Int -> Int -> Int64 -> Wai.Response
rateLimitedResponse req maxReqs retrySecs resetEpoch =
  let hdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      isApiPath =
        case Wai.pathInfo req of
          ("api" : _) -> True
          _ -> False
      wantsJson =
        isApiPath
          || isInertia
          || maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept hdrs)
      baseHeaders =
        [ (hRetryAfter, BS8.pack (show retrySecs))
        , (hXRateLimitLimit, BS8.pack (show maxReqs))
        , (hXRateLimitRemaining, "0")
        , (hXRateLimitReset, BS8.pack (show resetEpoch))
        ]
   in if wantsJson
        then
          let body =
                encode
                  ( object
                      [ "error" .= ("Too many requests. Please try again later." :: Text)
                      , "retryAfterSeconds" .= retrySecs
                      ]
                  )
              ctHdrs =
                (hContentType, "application/json; charset=utf-8")
                  : ([("Vary", "X-Inertia, Accept") | isInertia] <> baseHeaders)
           in Wai.responseLBS status429 ctHdrs body
        else
          let body :: LBS.ByteString
              body =
                LBS.fromStrict $
                  TE.encodeUtf8 $
                    "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>429 Too Many Requests</title></head>"
                      <> "<body><h1>429 Too Many Requests</h1>"
                      <> "<p>Too many requests. Please try again in "
                      <> T.pack (show retrySecs)
                      <> " second(s).</p></body></html>"
           in Wai.responseLBS
                status429
                ((hContentType, "text/html; charset=utf-8") : baseHeaders)
                body
