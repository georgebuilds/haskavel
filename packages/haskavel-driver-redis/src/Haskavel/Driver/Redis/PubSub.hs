{- |
Module      : Haskavel.Driver.Redis.PubSub
Description : Dedicated Redis/Valkey Pub/Sub connection outside the command pool with prefixed PSUBSCRIBE seam.
License     : MIT

Provides a dedicated @RedisPubSubConn@ primitive with explicit @\<prefix\>bc:@
channel namespacing, automatic reconnect backoff, and deterministic thread teardown.
-}
module Haskavel.Driver.Redis.PubSub (
  RedisPubSubConn (..),
  redisBroadcastChannelName,
  redisBroadcastPattern,
  acquireRedisPubSubConn,
  closeRedisPubSubConn,
  waitPubSubReady,
  publishChannel,
  psubscribePrefix,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel)
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
  newTVarIO,
  readTVar,
  writeTVar,
 )
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (unless)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Database.Redis qualified as R
import Haskavel.Core.Lifecycle (ResourceScope, acquireInScope, raceWithDeadline)
import Haskavel.Driver.Redis.Config (
  RedisConfig (..),
  RedisConn (..),
  RedisDriverError (..),
  RedisErrorKind (..),
  RedisKeyPrefix,
  buildHedisConnectInfo,
  buildRedisTlsParams,
  redactRedisSecrets,
  runRedisWithTimeout,
  unRedisKeyPrefix,
 )
import Haskavel.Services (LogLevel (..), Logger, logWithLevel)

-- | Full prefixed Redis Pub/Sub channel name: @\<prefix\>bc:\<channel\>@.
redisBroadcastChannelName :: RedisKeyPrefix -> Text -> ByteString
redisBroadcastChannelName prefix channel =
  TE.encodeUtf8 (unRedisKeyPrefix prefix <> "bc:" <> channel)

-- | Prefixed Redis Pub/Sub pattern: @\<prefix\>bc:*@.
redisBroadcastPattern :: RedisKeyPrefix -> ByteString
redisBroadcastPattern prefix =
  TE.encodeUtf8 (unRedisKeyPrefix prefix <> "bc:*")

{- | Dedicated single-connection Redis Pub/Sub handle living strictly outside
the main command pool so subscribed sockets never starve regular commands.
-}
data RedisPubSubConn = RedisPubSubConn
  { pubSubRawConn :: !R.Connection
  , pubSubController :: !R.PubSubController
  , pubSubWorker :: !(Async ())
  , pubSubReadyVar :: !(TVar Bool)
  , pubSubClosedVar :: !(TVar Bool)
  , pubSubConfig :: !RedisConfig
  }

connectDedicatedPubSub :: RedisConfig -> IO R.Connection
connectDedicatedPubSub cfg = do
  mTlsParams <-
    if cfg.redisSchemeTls
      then Just <$> buildRedisTlsParams cfg.redisHost cfg.redisCaFile
      else pure Nothing
  let connInfo = buildHedisConnectInfo cfg 1 mTlsParams
      connTimeout :: NominalDiffTime
      connTimeout = fromIntegral (max 100 cfg.redisConnectTimeoutMs) / 1000
  outcome <- try @SomeException (raceWithDeadline connTimeout (R.checkedConnect connInfo))
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise ->
          throwIO
            RedisDriverError
              { redisErrKind = RedisConnectionError
              , redisErrHost = cfg.redisHost
              , redisErrPort = cfg.redisPort
              , redisErrMessage = redactRedisSecrets cfg (T.pack (show ex))
              }
    Right Nothing ->
      throwIO
        RedisDriverError
          { redisErrKind = RedisTimeoutError
          , redisErrHost = cfg.redisHost
          , redisErrPort = cfg.redisPort
          , redisErrMessage = "Timed out opening dedicated Redis Pub/Sub connection"
          }
    Right (Just c) -> pure c

startPubSubLoop ::
  RedisConfig ->
  Logger ->
  R.Connection ->
  R.PubSubController ->
  TVar Bool ->
  TVar Bool ->
  IO ()
startPubSubLoop cfg logger rawConn ctrl readyVar closedVar = go 100_000
  where
    go :: Int -> IO ()
    go backoffUs = do
      isClosed <- atomically (readTVar closedVar)
      unless isClosed $ do
        outcome <-
          try @SomeException $
            R.pubSubForever rawConn ctrl (atomically (writeTVar readyVar True))
        case outcome of
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
            | otherwise -> do
                atomically (writeTVar readyVar False)
                stillClosed <- atomically (readTVar closedVar)
                unless stillClosed $ do
                  logWithLevel
                    logger
                    LogWarn
                    Nothing
                    "redis.pubsub.reconnecting"
                    ( Map.fromList
                        [ ("backoffMs", Aeson.toJSON (backoffUs `div` 1000))
                        , ("host", Aeson.toJSON cfg.redisHost)
                        , ("port", Aeson.toJSON cfg.redisPort)
                        , ("reason", Aeson.toJSON (redactRedisSecrets cfg (T.pack (show ex))))
                        ]
                    )
                  threadDelay backoffUs
                  go (min 2_000_000 (backoffUs * 2))
          Right () -> do
            stillClosed <- atomically (readTVar closedVar)
            unless stillClosed $ do
              threadDelay backoffUs
              go 100_000

{- | Acquires a dedicated 'RedisPubSubConn' inside 'ResourceScope' with automatic
reconnect backoff and deterministic thread + socket cleanup on scope exit.
-}
acquireRedisPubSubConn :: ResourceScope -> RedisConfig -> Logger -> IO RedisPubSubConn
acquireRedisPubSubConn scope cfg logger =
  acquireInScope scope "driver-redis.pubsub" openPubSub closeRedisPubSubConn
  where
    openPubSub = do
      rawConn <- connectDedicatedPubSub cfg
      ctrl <- R.newPubSubController [] []
      readyVar <- newTVarIO False
      closedVar <- newTVarIO False
      worker <- async (startPubSubLoop cfg logger rawConn ctrl readyVar closedVar)
      pure
        RedisPubSubConn
          { pubSubRawConn = rawConn
          , pubSubController = ctrl
          , pubSubWorker = worker
          , pubSubReadyVar = readyVar
          , pubSubClosedVar = closedVar
          , pubSubConfig = cfg
          }

-- | Cancels the background subscriber thread and closes the dedicated socket cleanly.
closeRedisPubSubConn :: RedisPubSubConn -> IO ()
closeRedisPubSubConn ps = do
  atomically $ do
    writeTVar ps.pubSubClosedVar True
    writeTVar ps.pubSubReadyVar False
  cancel ps.pubSubWorker
  _ <- try @SomeException (R.disconnect ps.pubSubRawConn)
  pure ()

-- | Waits up to the given deadline until the dedicated Pub/Sub connection acknowledges subscriptions.
waitPubSubReady :: RedisPubSubConn -> NominalDiffTime -> IO Bool
waitPubSubReady ps timeout = do
  res <- raceWithDeadline (max 0.05 timeout) $
    atomically $ do
      ready <- readTVar ps.pubSubReadyVar
      check ready
  pure (res == Just ())

{- | Publishes a payload on @\<prefix\>bc:\<channel\>@ using the standard command pool
and returns the number of subscribed clients that received the message.
-}
publishChannel :: RedisConn -> RedisKeyPrefix -> Text -> ByteString -> IO Int64
publishChannel conn prefix channel payload = do
  let fullChan = redisBroadcastChannelName prefix channel
  res <- runRedisWithTimeout conn (R.publish fullChan payload)
  case res of
    Right n -> pure (fromIntegral n)
    Left reply ->
      throwIO
        RedisDriverError
          { redisErrKind = RedisProtocolError
          , redisErrHost = conn.redisConfig.redisHost
          , redisErrPort = conn.redisConfig.redisPort
          , redisErrMessage =
              "Redis PUBLISH failed: " <> redactRedisSecrets conn.redisConfig (T.pack (show reply))
          }

{- | Subscribes to @\<prefix\>bc:*@ on the dedicated 'RedisPubSubConn' and invokes the
callback with the unprefixed logical channel name and raw payload bytes.
Returns an explicit unregister action.
-}
psubscribePrefix ::
  RedisPubSubConn ->
  RedisKeyPrefix ->
  (Text -> ByteString -> IO ()) ->
  IO (IO ())
psubscribePrefix ps prefix onMessage = do
  let pat = redisBroadcastPattern prefix
      chanPrefixTxt = unRedisKeyPrefix prefix <> "bc:"
      handler :: ByteString -> ByteString -> IO ()
      handler rawChan payload =
        let fullTxt = TE.decodeUtf8Lenient rawChan
            logicalChan = maybe fullTxt id (T.stripPrefix chanPrefixTxt fullTxt)
         in onMessage logicalChan payload
  R.addChannelsAndWait ps.pubSubController [] [(pat, handler)]
