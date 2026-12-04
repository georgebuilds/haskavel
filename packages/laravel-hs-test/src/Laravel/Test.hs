module Laravel.Test (
  -- * Controllable clock
  FakeClock (..),
  newFakeClock,
  advanceFakeClock,
  setFakeClockTime,

  -- * Capturing logger and mailer
  newCapturingLogger,
  newCapturingMailer,

  -- * In-memory storage
  newInMemoryStorage,

  -- * Core service types
  module Laravel.Services,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Data.Word (Word64)
import Laravel.Services

data FakeClock = FakeClock
  { fakeClock :: !Clock
  , fakeUtcVar :: !(TVar UTCTime)
  , fakeMonoVar :: !(TVar Word64)
  }

newFakeClock :: UTCTime -> IO FakeClock
newFakeClock initialTime = do
  utcVar <- newTVarIO initialTime
  monoVar <- newTVarIO 0
  pure
    FakeClock
      { fakeClock =
          Clock
            { nowUtc = readTVarIO utcVar
            , monotonicNsec = readTVarIO monoVar
            }
      , fakeUtcVar = utcVar
      , fakeMonoVar = monoVar
      }

advanceFakeClock :: FakeClock -> NominalDiffTime -> IO ()
advanceFakeClock fc delta =
  atomically $ do
    modifyTVar' fc.fakeUtcVar (addUTCTime delta)
    let deltaNsec :: Word64
        deltaNsec = max 0 (round (delta * 1_000_000_000))
    modifyTVar' fc.fakeMonoVar (+ deltaNsec)

newCapturingLogger :: LogLevel -> IO (Logger, IO [LogEntry])
newCapturingLogger minLevel = do
  entriesVar <- newTVarIO []
  let logger =
        Logger
          { minLogLevel = minLevel
          , writeLog = \entry ->
              when (entry.logLevel >= minLevel) $
                atomically (modifyTVar' entriesVar (<> [entry]))
          }
  pure (logger, readTVarIO entriesVar)

newCapturingMailer :: IO (Mailer, IO [MailMessage])
newCapturingMailer = do
  sentVar <- newTVarIO []
  let mailer =
        Mailer
          { sendMail = \msg ->
              atomically (modifyTVar' sentVar (<> [msg]))
          }
  pure (mailer, readTVarIO sentVar)

newInMemoryStorage :: IO (Storage, IO (Map ObjectKey ByteString))
newInMemoryStorage = do
  storeVar <- newTVarIO Map.empty
  let storage =
        Storage
          { storagePut = \k bytes -> do
              atomically (modifyTVar' storeVar (Map.insert k bytes))
              pure (Right ())
          , storageGet = \k -> do
              m <- readTVarIO storeVar
              pure (maybe (Left (ObjectNotFound k)) Right (Map.lookup k m))
          , storageDelete = \k -> do
              atomically (modifyTVar' storeVar (Map.delete k))
              pure (Right ())
          , storageExists = \k -> do
              m <- readTVarIO storeVar
              pure (Right (Map.member k m))
          }
  pure (storage, readTVarIO storeVar)

setFakeClockTime :: FakeClock -> UTCTime -> IO ()
setFakeClockTime fc newTime =
  atomically (writeTVar fc.fakeUtcVar newTime)
