{- |
Module      : Haskavel.Driver.Redis.Broadcast
Description : Valkey 8 / Redis 7 Pub/Sub adapter implementing Haskavel.Broadcast.BroadcastTransport.
License     : MIT

Wires the dedicated 'Haskavel.Driver.Redis.PubSub.RedisPubSubConn' seam onto
'Haskavel.Broadcast.BroadcastTransport' under @\<prefix\>bc:*@ without sharing
the main command pool.
-}
module Haskavel.Driver.Redis.Broadcast (
  redisBroadcastTransport,
  acquireRedisBroadcastBroker,
) where

import Control.Concurrent.Async (async, cancel)
import Control.Concurrent.STM (
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  writeTVar,
 )
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM_, unless, void)
import Data.Aeson (toJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word64)
import Haskavel.Broadcast (
  BroadcastBroker,
  BroadcastMessage (..),
  BroadcastTransport (..),
  acquireBroadcastBroker,
  channelWireKey,
  decodeBroadcastEnvelopeBytes,
  defaultMaxBroadcastPayloadBytes,
  encodeBroadcastEnvelopeBytes,
 )
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Core.Lifecycle (ResourceScope, acquireInScope)
import Haskavel.Driver.Redis.Config (RedisConfig (..), RedisConn (..))
import Haskavel.Driver.Redis.PubSub (
  RedisPubSubConn (..),
  psubscribePrefix,
  publishChannel,
 )
import Haskavel.Services (LogLevel (..), Logger, logWithLevel)

{- | Builds a 'BroadcastTransport' backed by a Valkey/Redis command connection
(for @PUBLISH@) and a dedicated 'RedisPubSubConn' (for @PSUBSCRIBE \<prefix\>bc:*@).
Monitors 'pubSubReadyVar' transitions so Pub/Sub reconnects automatically emit
SSE resync cycles across connected clients.
-}
redisBroadcastTransport ::
  ResourceScope ->
  RedisConn ->
  RedisPubSubConn ->
  Logger ->
  IO BroadcastTransport
redisBroadcastTransport scope cmdConn pubSubConn logger = do
  resyncMapVar <- newTVarIO (Map.empty :: Map Word64 (IO ()))
  nextIdVar <- newTVarIO (0 :: Word64)
  let prefix = cmdConn.redisConfig.redisKeyPrefix
      fireResync = do
        cbs <- Map.elems <$> readTVarIO resyncMapVar
        forM_ cbs $ \cb -> do
          res <- try @SomeException cb
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure ()
            Right () -> pure ()
      -- Watch pubSubReadyVar for True -> False -> True reconnect transitions.
      watchReconnects :: Bool -> Bool -> IO ()
      watchReconnects wasReady hasConnected = do
        (closed, nowReady) <- atomically $ do
          cl <- readTVar pubSubConn.pubSubClosedVar
          rd <- readTVar pubSubConn.pubSubReadyVar
          check (cl || rd /= wasReady)
          pure (cl, rd)
        unless closed $ do
          let reconnected = nowReady && not wasReady && hasConnected
          if reconnected
            then fireResync
            else pure ()
          watchReconnects nowReady (hasConnected || nowReady)
  _ <-
    acquireInScope
      scope
      "redis-broadcast-resync-watcher"
      (async (watchReconnects False False))
      cancel
  pure
    BroadcastTransport
      { transportScope = SharedExternal "redis"
      , transportPublish = \msg -> do
          let chName = channelWireKey msg.broadcastChannel
              payload = encodeBroadcastEnvelopeBytes msg
          void (publishChannel cmdConn prefix chName payload)
      , transportSubscribe = \onMsg ->
          psubscribePrefix pubSubConn prefix $ \_chan payload ->
            case decodeBroadcastEnvelopeBytes payload of
              Left err ->
                logWithLevel
                  logger
                  LogWarn
                  Nothing
                  "broadcast.redis.decode_error"
                  (Map.fromList [("reason", toJSON err)])
              Right msg -> onMsg msg
      , transportOnResync = \cb -> do
          lid <- atomically $ do
            n <- readTVar nextIdVar
            let !n' = n + 1
            writeTVar nextIdVar n'
            modifyTVar' resyncMapVar (Map.insert n' cb)
            pure n'
          pure (atomically (modifyTVar' resyncMapVar (Map.delete lid)))
      , transportSupportsNativePgNotify = False
      }

-- | Convenience helper acquiring a 'BroadcastBroker' backed by Valkey/Redis Pub/Sub inside 'ResourceScope'.
acquireRedisBroadcastBroker ::
  ResourceScope ->
  RedisConn ->
  RedisPubSubConn ->
  Logger ->
  IO BroadcastBroker
acquireRedisBroadcastBroker scope cmdConn pubSubConn logger = do
  transport <- redisBroadcastTransport scope cmdConn pubSubConn logger
  acquireBroadcastBroker scope logger defaultMaxBroadcastPayloadBytes transport
