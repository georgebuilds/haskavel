{- |
Module      : Haskavel.Test.Broadcast
Description : Capturing broadcast broker and Hspec assertions for Haskavel.Broadcast.
License     : MIT
-}
module Haskavel.Test.Broadcast (
  CapturingBroadcastBroker (..),
  newCapturingBroadcastBroker,
  readCapturedBroadcasts,
  clearCapturedBroadcasts,
  withScopedBroadcastFake,
  assertBroadcastCount,
  assertBroadcastOnChannel,
  assertNoBroadcasts,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (unless, when)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stack (HasCallStack)
import Haskavel.Broadcast (
  BroadcastBroker (..),
  BroadcastMessage (..),
  BroadcastTransport (..),
  Channel,
  channelWireKey,
  defaultMaxBroadcastPayloadBytes,
  newBroadcastBrokerFromTransport,
 )
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Services (noopLogger)
import Test.Hspec (Expectation, expectationFailure)

data CapturingBroadcastBroker = CapturingBroadcastBroker
  { capturingBroker :: !BroadcastBroker
  , capturedMessagesVar :: !(TVar [BroadcastMessage])
  }

-- | Creates an in-memory 'BroadcastBroker' that captures every published 'BroadcastMessage'.
newCapturingBroadcastBroker :: IO CapturingBroadcastBroker
newCapturingBroadcastBroker = do
  capturedVar <- newTVarIO []
  listenersVar <- newTVarIO ([] :: [BroadcastMessage -> IO ()])
  let transport =
        BroadcastTransport
          { transportScope = LocalProcessOnly
          , transportPublish = \msg -> do
              atomically (modifyTVar' capturedVar (<> [msg]))
              cbs <- readTVarIO listenersVar
              mapM_ ($ msg) cbs
          , transportSubscribe = \cb -> do
              atomically (modifyTVar' listenersVar (cb :))
              pure (pure ())
          , transportOnResync = \_ -> pure (pure ())
          , transportSupportsNativePgNotify = False
          }
  broker <- newBroadcastBrokerFromTransport noopLogger defaultMaxBroadcastPayloadBytes transport
  pure
    CapturingBroadcastBroker
      { capturingBroker = broker
      , capturedMessagesVar = capturedVar
      }

readCapturedBroadcasts :: CapturingBroadcastBroker -> IO [BroadcastMessage]
readCapturedBroadcasts cb = readTVarIO cb.capturedMessagesVar

clearCapturedBroadcasts :: CapturingBroadcastBroker -> IO ()
clearCapturedBroadcasts cb = atomically (writeTVar cb.capturedMessagesVar [])

withScopedBroadcastFake :: CapturingBroadcastBroker -> IO a -> IO a
withScopedBroadcastFake cb = bracket_ (clearCapturedBroadcasts cb) (clearCapturedBroadcasts cb)

summarizeBroadcasts :: [BroadcastMessage] -> String
summarizeBroadcasts [] = "(none)"
summarizeBroadcasts msgs =
  T.unpack
    ( T.intercalate
        "; "
        [ channelWireKey m.broadcastChannel <> "#" <> m.broadcastEvent
        | m <- msgs
        ]
    )

assertNoBroadcasts :: HasCallStack => CapturingBroadcastBroker -> Expectation
assertNoBroadcasts cb = do
  msgs <- readCapturedBroadcasts cb
  unless (null msgs) $
    expectationFailure
      ("Expected 0 broadcasts, but captured " <> show (length msgs) <> ": " <> summarizeBroadcasts msgs)

assertBroadcastCount :: HasCallStack => Int -> CapturingBroadcastBroker -> Expectation
assertBroadcastCount expected cb = do
  msgs <- readCapturedBroadcasts cb
  when (length msgs /= expected) $
    expectationFailure
      ( "Expected "
          <> show expected
          <> " broadcast(s), but captured "
          <> show (length msgs)
          <> ": "
          <> summarizeBroadcasts msgs
      )

assertBroadcastOnChannel ::
  HasCallStack => Channel -> Text -> CapturingBroadcastBroker -> IO BroadcastMessage
assertBroadcastOnChannel ch evName cb = do
  msgs <- readCapturedBroadcasts cb
  case filter (\m -> m.broadcastChannel == ch && m.broadcastEvent == evName) msgs of
    (m : _) -> pure m
    [] -> do
      let errMsg =
            "Expected broadcast on "
              <> T.unpack (channelWireKey ch)
              <> " event "
              <> show evName
              <> ", but captured: "
              <> summarizeBroadcasts msgs
      expectationFailure errMsg
      fail errMsg
