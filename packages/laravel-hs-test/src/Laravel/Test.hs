module Laravel.Test (
  FakeClock,
  newFakeClock,
  advanceFakeClock,
  setFakeClockTime,
  fakeClockCapability,
  CapturingLogger,
  newCapturingLogger,
  readCapturedLogs,
  clearCapturedLogs,
  capturingLoggerCapability,
  CapturingMailer,
  newCapturingMailer,
  readCapturedMail,
  clearCapturedMail,
  capturingMailerCapability,
  InMemoryStorage,
  newInMemoryStorage,
  readStoredObjects,
  inMemoryStorageCapability,
  TestHandles (..),
  defaultTestCoreConfig,
  mkTestAppEnv,
  mkTestRequestContext,
  module Laravel.Test.CompileFail,
  module Laravel.Test.Contract,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Data.Word (Word64)
import Laravel.Config (
  AppEnvMode (Test),
  CoreConfig (..),
  PoolConfig (..),
  ServerConfig (..),
 )
import Laravel.Config.Secret (mkDatabaseUrl, mkSecret)
import Laravel.Core.App (AppEnv (..), RequestContext, mkRequestContext)
import Laravel.Core.Lifecycle (newShutdownHandle)
import Laravel.Services (
  Clock (..),
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  MailMessage (..),
  Mailer (..),
  ObjectKey,
  Storage (..),
  StorageError (..),
 )
import Laravel.Test.CompileFail
import Laravel.Test.Contract
import Laravel.Web.Session (newInMemorySessionStore)
import Network.Wai qualified as Wai

data FakeClock = FakeClock
  { fakeUtcVar :: !(TVar UTCTime)
  , fakeMonoVar :: !(TVar Word64)
  }

newFakeClock :: UTCTime -> IO FakeClock
newFakeClock initialTime =
  FakeClock
    <$> newTVarIO initialTime
    <*> newTVarIO 0

advanceFakeClock :: FakeClock -> NominalDiffTime -> IO ()
advanceFakeClock fc delta =
  atomically $ do
    modifyTVar' fc.fakeUtcVar (addUTCTime delta)
    let deltaNsec :: Word64
        deltaNsec = max 0 (round (delta * 1_000_000_000))
    modifyTVar' fc.fakeMonoVar (+ deltaNsec)

setFakeClockTime :: FakeClock -> UTCTime -> IO ()
setFakeClockTime fc newTime =
  atomically (writeTVar fc.fakeUtcVar newTime)

fakeClockCapability :: FakeClock -> Clock
fakeClockCapability fc =
  Clock
    { nowUtc = readTVarIO fc.fakeUtcVar
    , monotonicNsec = readTVarIO fc.fakeMonoVar
    }

newtype CapturingLogger = CapturingLogger
  { logEntriesVar :: TVar [LogEntry]
  }

newCapturingLogger :: IO CapturingLogger
newCapturingLogger = CapturingLogger <$> newTVarIO []

readCapturedLogs :: CapturingLogger -> IO [LogEntry]
readCapturedLogs cl = readTVarIO cl.logEntriesVar

clearCapturedLogs :: CapturingLogger -> IO ()
clearCapturedLogs cl = atomically (writeTVar cl.logEntriesVar [])

capturingLoggerCapability :: CapturingLogger -> Logger
capturingLoggerCapability cl =
  Logger
    { minLogLevel = LogDebug
    , writeLog = \entry -> atomically (modifyTVar' cl.logEntriesVar (<> [entry]))
    }

newtype CapturingMailer = CapturingMailer
  { mailMessagesVar :: TVar [MailMessage]
  }

newCapturingMailer :: IO CapturingMailer
newCapturingMailer = CapturingMailer <$> newTVarIO []

readCapturedMail :: CapturingMailer -> IO [MailMessage]
readCapturedMail cm = readTVarIO cm.mailMessagesVar

clearCapturedMail :: CapturingMailer -> IO ()
clearCapturedMail cm = atomically (writeTVar cm.mailMessagesVar [])

capturingMailerCapability :: CapturingMailer -> Mailer
capturingMailerCapability cm =
  Mailer
    { sendMail = \msg -> atomically (modifyTVar' cm.mailMessagesVar (<> [msg]))
    }

newtype InMemoryStorage = InMemoryStorage
  { storageObjectsVar :: TVar (Map ObjectKey ByteString)
  }

newInMemoryStorage :: IO InMemoryStorage
newInMemoryStorage = InMemoryStorage <$> newTVarIO Map.empty

readStoredObjects :: InMemoryStorage -> IO (Map ObjectKey ByteString)
readStoredObjects ims = readTVarIO ims.storageObjectsVar

inMemoryStorageCapability :: InMemoryStorage -> Storage
inMemoryStorageCapability ims =
  Storage
    { storagePut = \k bytes -> do
        atomically (modifyTVar' ims.storageObjectsVar (Map.insert k bytes))
        pure (Right ())
    , storageGet = \k -> do
        m <- readTVarIO ims.storageObjectsVar
        pure (maybe (Left (ObjectNotFound k)) Right (Map.lookup k m))
    , storageDelete = \k -> do
        atomically (modifyTVar' ims.storageObjectsVar (Map.delete k))
        pure (Right ())
    , storageExists = \k -> do
        m <- readTVarIO ims.storageObjectsVar
        pure (Right (Map.member k m))
    }

data TestHandles = TestHandles
  { fakeClock :: !FakeClock
  , capturingLogger :: !CapturingLogger
  , capturingMailer :: !CapturingMailer
  , inMemoryStorage :: !InMemoryStorage
  }

defaultTestCoreConfig :: CoreConfig
defaultTestCoreConfig =
  CoreConfig
    { appEnv = Test
    , appName = "Laravel Haskell Test"
    , appBaseUrl = "http://127.0.0.1:3000"
    , server =
        ServerConfig
          { host = "127.0.0.1"
          , port = 0
          , requestTimeout = 5
          , maxRequestBodyBytes = 1048576
          , gracefulShutdownTimeout = 2
          , trustProxyHeaders = False
          }
    , databaseUrl = mkDatabaseUrl "postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_test"
    , sessionSecret = mkSecret "test-session-secret-with-more-than-32-bytes-entropy-012345"
    , assetVersion = "test"
    , pool =
        PoolConfig
          { maxConnections = 2
          , idleSeconds = 30
          , stripeCount = Nothing
          }
    , logLevel = LogDebug
    }

mkTestAppEnv :: IO (AppEnv, TestHandles)
mkTestAppEnv = do
  let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
  fc <- newFakeClock t0
  cl <- newCapturingLogger
  cm <- newCapturingMailer
  ims <- newInMemoryStorage
  sessions <- newInMemorySessionStore
  shutdown <- newShutdownHandle
  let handles =
        TestHandles
          { fakeClock = fc
          , capturingLogger = cl
          , capturingMailer = cm
          , inMemoryStorage = ims
          }
      env =
        AppEnv
          { config = defaultTestCoreConfig
          , dbPool = Nothing
          , clock = fakeClockCapability fc
          , logger = capturingLoggerCapability cl
          , mailer = capturingMailerCapability cm
          , storage = inMemoryStorageCapability ims
          , sessionStore = sessions
          , shutdown = shutdown
          , assetVersion = defaultTestCoreConfig.assetVersion
          }
  pure (env, handles)

mkTestRequestContext :: AppEnv -> IO RequestContext
mkTestRequestContext env = mkRequestContext env Wai.defaultRequest
