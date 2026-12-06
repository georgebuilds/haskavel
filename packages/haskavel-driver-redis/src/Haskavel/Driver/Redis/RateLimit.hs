{- |
Module      : Haskavel.Driver.Redis.RateLimit
Description : Atomic fixed-window Lua Redis/Valkey RateLimiter matching postgresRateLimiter semantics.
License     : MIT
-}
module Haskavel.Driver.Redis.RateLimit (
  redisRateLimiter,
  redisRateLimitFullKey,
) where

import Control.Exception (throwIO)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Database.Redis qualified as R
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Driver.Redis.Config (
  RedisConfig (..),
  RedisConn (..),
  RedisDriverError (..),
  RedisErrorKind (..),
  RedisKeyPrefix,
  redactRedisSecrets,
  runRedisWithTimeout,
  unRedisKeyPrefix,
 )
import Haskavel.RateLimit (
  RateLimitDecision (..),
  RateLimitRule (..),
  RateLimiter (..),
  mkRateLimitBucketKey,
 )

{- | Full Redis rate-limit bucket key: @\<prefix\>rl:\<ruleName\>:\<sha256(subject)\>@.
Reuses 'mkRateLimitBucketKey' so raw IP addresses and account IDs never sit in cleartext.
-}
redisRateLimitFullKey :: RedisKeyPrefix -> Text -> Text -> ByteString
redisRateLimitFullKey prefix ruleName subject =
  TE.encodeUtf8 (unRedisKeyPrefix prefix <> "rl:" <> mkRateLimitBucketKey ruleName subject)

{- | Single atomic fixed-window Lua script:
increments the counter via @INCR@, inspects @PTTL@, and repairs @PEXPIRE@
whenever @PTTL < 0@ so a key can never become permanently wedged without a TTL.
-}
fixedWindowRateLimitLua :: ByteString
fixedWindowRateLimitLua =
  BS8.unlines
    [ "local count = redis.call('INCR', KEYS[1])"
    , "local pttl = redis.call('PTTL', KEYS[1])"
    , "if pttl < 0 then"
    , "  redis.call('PEXPIRE', KEYS[1], tonumber(ARGV[1]))"
    , "  pttl = tonumber(ARGV[1])"
    , "end"
    , "return {count, pttl}"
    ]

{- | Atomic fixed-window Redis/Valkey 'RateLimiter' tagged @SharedExternal "redis"@.
Note: Redis TTLs advance on Redis server time rather than an injected Haskell
'Haskavel.Services.Clock'. Transport and timeout failures raise 'RedisDriverError',
which 'Haskavel.RateLimit.withRateLimitMiddlewareWithPolicy' translates according
to @RATE_LIMIT_FAIL_CLOSED@.
-}
redisRateLimiter :: RedisConn -> RedisKeyPrefix -> RateLimiter
redisRateLimiter conn prefix =
  RateLimiter
    { rateLimitScope = SharedExternal "redis"
    , checkAndIncrementRateLimit = \rule subject -> do
        let maxReqs = max 1 rule.ruleMaxRequests
            winSecs = max 1 rule.ruleWindowSeconds
            winMs :: Integer
            winMs = max 1 (ceiling (winSecs * 1000))
            fullKey = redisRateLimitFullKey prefix rule.ruleName subject
        reply <-
          runRedisWithTimeout
            conn
            ( R.eval fixedWindowRateLimitLua [fullKey] [BS8.pack (show winMs)] ::
                R.Redis (Either R.Reply [Integer])
            )
        case reply of
          Right [hitCount, pttlMs] -> do
            let resetDelta :: NominalDiffTime
                resetDelta = max 1 (fromIntegral (max 1 pttlMs) / 1000)
            if hitCount <= toInteger maxReqs
              then pure (RateLimitAllowed (maxReqs - fromIntegral hitCount) resetDelta)
              else pure (RateLimitExceeded resetDelta)
          Right unexpected ->
            throwIO
              RedisDriverError
                { redisErrKind = RedisProtocolError
                , redisErrHost = conn.redisConfig.redisHost
                , redisErrPort = conn.redisConfig.redisPort
                , redisErrMessage = "Unexpected Redis rate-limit Lua reply: " <> T.pack (show unexpected)
                }
          Left errReply ->
            throwIO
              RedisDriverError
                { redisErrKind = RedisProtocolError
                , redisErrHost = conn.redisConfig.redisHost
                , redisErrPort = conn.redisConfig.redisPort
                , redisErrMessage =
                    "Redis rate-limit Lua error: "
                      <> redactRedisSecrets conn.redisConfig (T.pack (show errReply))
                }
    , resetRateLimitKey = \rName subject -> do
        let fullKey = redisRateLimitFullKey prefix rName subject
        delRes <- runRedisWithTimeout conn (R.del (fullKey :| []))
        case delRes of
          Right _ -> pure ()
          Left errReply ->
            throwIO
              RedisDriverError
                { redisErrKind = RedisProtocolError
                , redisErrHost = conn.redisConfig.redisHost
                , redisErrPort = conn.redisConfig.redisPort
                , redisErrMessage =
                    "Redis rate-limit reset error: "
                      <> redactRedisSecrets conn.redisConfig (T.pack (show errReply))
                }
    , pruneExpiredBuckets = pure 0
    }
