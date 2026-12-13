{- |
Module      : Haskavel.Driver.Redis.Cache
Description : Redis/Valkey-backed CacheStore with millisecond PSETEX TTLs and outage degradation.
License     : MIT
-}
module Haskavel.Driver.Redis.Cache (
  redisCacheStore,
  redisCacheStoreWithObs,
  redisCacheFullKey,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (void, when)
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Redis qualified as R
import Haskavel.Cache (
  CacheBackendScope (..),
  CacheError (..),
  CacheKey,
  CacheStore (..),
  unCacheKey,
 )
import Haskavel.Driver.Redis.Config (
  RedisConn (..),
  RedisKeyPrefix,
  redactRedisSecrets,
  runRedisWithTimeout,
  trySync,
  unRedisKeyPrefix,
 )
import Haskavel.Observability (
  MetricName,
  MetricValue (..),
  MetricsSink (..),
  mkMetricName,
  noopMetrics,
 )
import Haskavel.Services (
  LogLevel (..),
  Logger,
  logWithLevel,
  stderrJsonLogger,
 )

cacheBackendErrorMetric :: MetricName
cacheBackendErrorMetric =
  case mkMetricName "cache.backend.error" of
    Right mn -> mn
    Left err -> error ("Invalid internal cache metric name: " <> T.unpack err)

-- | Full Redis key for a cache entry: @\<prefix\>cache:\<cacheKey\>@.
redisCacheFullKey :: RedisKeyPrefix -> CacheKey -> ByteString
redisCacheFullKey prefix key =
  TE.encodeUtf8 (unRedisKeyPrefix prefix <> "cache:" <> unCacheKey key)

{- | Redis/Valkey-backed 'CacheStore' tagged @SharedExternal "redis"@ using default
stderr JSON warning logs on transport failures.
-}
redisCacheStore :: RedisConn -> RedisKeyPrefix -> CacheStore
redisCacheStore conn prefix =
  redisCacheStoreWithObs conn prefix (stderrJsonLogger LogWarn) noopMetrics

{- | Redis/Valkey-backed 'CacheStore' with explicit 'Logger' and 'MetricsSink'.
Transport and timeout outages degrade gracefully to cache misses with a
structured warning log and @cache.backend.error@ counter increment.
TTLs shorter than @1ms@ throw 'CacheInvalidTtl' deterministically.
Corrupt JSON payloads self-heal by deleting the corrupt key and returning @Nothing@.
-}
redisCacheStoreWithObs ::
  RedisConn ->
  RedisKeyPrefix ->
  Logger ->
  MetricsSink ->
  CacheStore
redisCacheStoreWithObs conn prefix logger metrics =
  CacheStore
    { cacheScope = SharedExternal "redis"
    , cacheGet = \key -> do
        let fullKey = redisCacheFullKey prefix key
        res <- try @SomeException (runRedisWithTimeout conn (R.get fullKey))
        case res of
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
            | otherwise -> do
                recordBackendErr "get" key ex
                pure Nothing
          Right (Left reply) -> do
            recordReplyErr "get" key reply
            pure Nothing
          Right (Right Nothing) -> pure Nothing
          Right (Right (Just rawBytes)) ->
            case Aeson.eitherDecodeStrict' @Value rawBytes of
              Right val -> pure (Just val)
              Left decodeErr -> do
                logWithLevel
                  logger
                  LogWarn
                  Nothing
                  "cache.redis.corrupt_payload"
                  ( Map.fromList
                      [ ("key", Aeson.toJSON (unCacheKey key))
                      , ("reason", Aeson.toJSON (T.pack decodeErr))
                      ]
                  )
                -- Compare and delete in one Redis operation so repair cannot erase a newer value.
                let compareDelete =
                      "if redis.call('GET', KEYS[1]) == ARGV[1] then return redis.call('DEL', KEYS[1]) else return 0 end"
                    repair = R.eval compareDelete [fullKey] [rawBytes] :: R.Redis (Either R.Reply Integer)
                _ <- trySync (void (runRedisWithTimeout conn repair))
                pure Nothing
    , cachePut = \key val ttl -> do
        let ttlMs :: Integer
            ttlMs = floor (ttl * 1000)
        when (ttlMs < 1) $ throwIO (CacheInvalidTtl ttl)
        let fullKey = redisCacheFullKey prefix key
            payloadBytes = LBS.toStrict (Aeson.encode val)
        res <-
          try @SomeException $
            runRedisWithTimeout conn (R.psetex fullKey ttlMs payloadBytes)
        case res of
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
            | otherwise -> recordBackendErr "put" key ex
          Right (Left reply) -> recordReplyErr "put" key reply
          Right (Right _) -> pure ()
    , cacheDelete = \key -> do
        let fullKey = redisCacheFullKey prefix key
        res <- try @SomeException (runRedisWithTimeout conn (R.del (fullKey :| [])))
        case res of
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
            | otherwise -> recordBackendErr "delete" key ex
          Right (Left reply) -> recordReplyErr "delete" key reply
          Right (Right _) -> pure ()
    , cachePruneExpired = pure 0
    }
  where
    recordBackendErr :: Text -> CacheKey -> SomeException -> IO ()
    recordBackendErr op key ex = do
      let reason = redactRedisSecrets conn.redisConfig (T.pack (show ex))
      metrics.recordMetric
        cacheBackendErrorMetric
        (Map.fromList [("backend", "redis"), ("op", op)])
        (MetricCounter 1)
      logWithLevel
        logger
        LogWarn
        Nothing
        "cache.redis.backend_error"
        ( Map.fromList
            [ ("key", Aeson.toJSON (unCacheKey key))
            , ("op", Aeson.toJSON op)
            , ("reason", Aeson.toJSON reason)
            ]
        )

    recordReplyErr :: Text -> CacheKey -> R.Reply -> IO ()
    recordReplyErr op key reply = do
      let reason = redactRedisSecrets conn.redisConfig (T.pack (show reply))
      metrics.recordMetric
        cacheBackendErrorMetric
        (Map.fromList [("backend", "redis"), ("op", op)])
        (MetricCounter 1)
      logWithLevel
        logger
        LogWarn
        Nothing
        "cache.redis.backend_error"
        ( Map.fromList
            [ ("key", Aeson.toJSON (unCacheKey key))
            , ("op", Aeson.toJSON op)
            , ("reason", Aeson.toJSON reason)
            ]
        )
