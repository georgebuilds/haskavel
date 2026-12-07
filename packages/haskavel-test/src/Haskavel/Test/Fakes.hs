module Haskavel.Test.Fakes (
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
  InMemoryStorage (..),
  newInMemoryStorage,
  readStoredObjects,
  failNextStoragePut,
  failNextStorageGet,
  failNextStorageDelete,
  readStorageOpCounts,
  inMemoryStorageCapability,
  TestHandles (..),
  defaultTestCoreConfig,
  testPasswordHasher,
  testAuthorPrincipal,
  actingAsPrincipal,
  mkTestAppEnv,
  mkTestRequestContext,
) where

import Control.Concurrent.STM (
  TVar,
  atomically,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  stateTVar,
  writeTVar,
 )
import Crypto.Hash (Context, SHA256, hashFinalize, hashInit, hashUpdate)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.Char (toLower)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Data.Word (Word64)
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (PasswordHasher, newPasswordHasher, testArgon2Params)
import Haskavel.Auth.Throttle (inMemoryLoginThrottle)
import Haskavel.Cache (defaultLocalCacheMaxEntries, newLocalMemoryCache)
import Haskavel.Config (
  AppEnvMode (Test),
  CoreConfig (..),
  DbDialect (..),
  MailConfig (..),
  PoolConfig (..),
  ServerConfig (..),
  defaultAuthConfig,
  defaultCacheConfig,
  defaultMailConfig,
  defaultObservabilityConfig,
  defaultQueueConfig,
  defaultRateLimitConfig,
  defaultScheduleConfig,
 )
import Haskavel.Config.Secret (mkDatabaseUrl, mkSecret)
import Haskavel.Core.App (
  AppEnv (..),
  RequestContext,
  mkRequestContext,
  sessionConfigFromCore,
  throttleConfigFromCore,
 )
import Haskavel.Core.Lifecycle (newShutdownHandle)
import Haskavel.Observability (noopMetrics, noopTracer)
import Haskavel.RateLimit (newLocalMemoryRateLimiter)
import Haskavel.Services (
  Clock (..),
  LogEntry (..),
  LogLevel (..),
  Logger (..),
  MailMessage (..),
  Mailer (..),
  ObjectKey,
  Storage (..),
  StorageError (..),
  StoredObjectMeta (..),
 )
import Haskavel.Web.Session (
  SessionRecord (..),
  SessionStore (..),
  newInMemorySessionStore,
  sessionCookieName,
  signSessionToken,
  xsrfCookieName,
 )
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
        deltaNsec = fromInteger (max 0 (round (delta * 1_000_000_000) :: Integer))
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

data InMemoryStorage = InMemoryStorage
  { storageObjectsVar :: !(TVar (Map ObjectKey ByteString))
  , nextPutErrorVar :: !(TVar (Maybe StorageError))
  , nextGetErrorVar :: !(TVar (Maybe StorageError))
  , nextDeleteErrorVar :: !(TVar (Maybe StorageError))
  , storagePutCountVar :: !(TVar Int)
  , storageDeleteCountVar :: !(TVar Int)
  , storageStreamBytesVar :: !(TVar Int64)
  }

newInMemoryStorage :: IO InMemoryStorage
newInMemoryStorage =
  InMemoryStorage
    <$> newTVarIO Map.empty
    <*> newTVarIO Nothing
    <*> newTVarIO Nothing
    <*> newTVarIO Nothing
    <*> newTVarIO 0
    <*> newTVarIO 0
    <*> newTVarIO 0

readStoredObjects :: InMemoryStorage -> IO (Map ObjectKey ByteString)
readStoredObjects ims = readTVarIO ims.storageObjectsVar

failNextStoragePut :: InMemoryStorage -> StorageError -> IO ()
failNextStoragePut ims err = atomically (writeTVar ims.nextPutErrorVar (Just err))

failNextStorageGet :: InMemoryStorage -> StorageError -> IO ()
failNextStorageGet ims err = atomically (writeTVar ims.nextGetErrorVar (Just err))

failNextStorageDelete :: InMemoryStorage -> StorageError -> IO ()
failNextStorageDelete ims err = atomically (writeTVar ims.nextDeleteErrorVar (Just err))

readStorageOpCounts :: InMemoryStorage -> IO (Int, Int, Int64)
readStorageOpCounts ims =
  atomically $ do
    puts <- readTVar ims.storagePutCountVar
    deletes <- readTVar ims.storageDeleteCountVar
    streamed <- readTVar ims.storageStreamBytesVar
    pure (puts, deletes, streamed)

inMemoryStorageCapability :: InMemoryStorage -> Storage
inMemoryStorageCapability ims =
  Storage
    { storagePut = \k bytes -> do
        mErr <- atomically $ do
          modifyTVar' ims.storagePutCountVar (+ 1)
          stateTVar ims.nextPutErrorVar (\m -> (m, Nothing))
        case mErr of
          Just err -> pure (Left err)
          Nothing -> do
            atomically (modifyTVar' ims.storageObjectsVar (Map.insert k bytes))
            pure (Right ())
    , storagePutStream = \k maxBytes nextChunk ->
        if maxBytes <= 0
          then pure (Left (StorageLimitExceeded 0))
          else do
            mErr <- atomically $ do
              modifyTVar' ims.storagePutCountVar (+ 1)
              stateTVar ims.nextPutErrorVar (\m -> (m, Nothing))
            case mErr of
              Just err -> pure (Left err)
              Nothing ->
                let loop :: Int64 -> Context SHA256 -> [ByteString] -> IO (Either StorageError StoredObjectMeta)
                    loop !total !ctx acc = do
                      chunk <- nextChunk
                      if BS.null chunk
                        then do
                          let fullBytes = BS.concat (reverse acc)
                              digest = hashFinalize ctx
                              hexText = T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 digest))
                          atomically $ do
                            modifyTVar' ims.storageObjectsVar (Map.insert k fullBytes)
                            modifyTVar' ims.storageStreamBytesVar (+ total)
                          pure
                            ( Right
                                StoredObjectMeta
                                  { storedObjectKey = k
                                  , storedByteSize = total
                                  , storedSha256Hex = hexText
                                  }
                            )
                        else
                          let !nextTotal = total + fromIntegral (BS.length chunk)
                           in if nextTotal > maxBytes
                                then pure (Left (StorageLimitExceeded maxBytes))
                                else
                                  let !nextCtx = hashUpdate ctx chunk
                                   in loop nextTotal nextCtx (chunk : acc)
                 in loop 0 hashInit []
    , storageGet = \k -> do
        mErr <- atomically (stateTVar ims.nextGetErrorVar (\m -> (m, Nothing)))
        case mErr of
          Just err -> pure (Left err)
          Nothing -> do
            m <- readTVarIO ims.storageObjectsVar
            pure (maybe (Left (ObjectNotFound k)) Right (Map.lookup k m))
    , storageGetStream = \k consume -> do
        mErr <- atomically (stateTVar ims.nextGetErrorVar (\m -> (m, Nothing)))
        case mErr of
          Just err -> pure (Left err)
          Nothing -> do
            m <- readTVarIO ims.storageObjectsVar
            case Map.lookup k m of
              Nothing -> pure (Left (ObjectNotFound k))
              Just bytes -> do
                let streamingBody :: Wai.StreamingBody
                    streamingBody sendChunk flush = go bytes
                      where
                        go remaining
                          | BS.null remaining = flush
                          | otherwise = do
                              let (slice, rest) = BS.splitAt 4096 remaining
                              sendChunk (Builder.byteString slice)
                              flush
                              go rest
                Right <$> consume streamingBody
    , storageDelete = \k -> do
        mErr <- atomically $ do
          modifyTVar' ims.storageDeleteCountVar (+ 1)
          stateTVar ims.nextDeleteErrorVar (\m -> (m, Nothing))
        case mErr of
          Just err -> pure (Left err)
          Nothing -> do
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
    , appName = "Haskavel Test"
    , appBaseUrl = "http://127.0.0.1:3000"
    , server =
        ServerConfig
          { host = "127.0.0.1"
          , port = 0
          , requestTimeout = 5
          , maxRequestBodyBytes = 1048576
          , gracefulShutdownTimeout = 2
          , trustProxyHeaders = False
          , trustedProxyCidrs = []
          }
    , dbDialect = DbPostgres
    , databaseUrl = mkDatabaseUrl "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"
    , dbBusyTimeoutMs = 5000
    , allowSqliteInProduction = False
    , sessionSecret = mkSecret "test-session-secret-with-more-than-32-bytes-entropy-012345"
    , assetVersion = "test"
    , pool =
        PoolConfig
          { maxConnections = 2
          , idleSeconds = 30
          , stripeCount = Nothing
          }
    , logLevel = LogDebug
    , auth = defaultAuthConfig Test
    , mail = (defaultMailConfig Test) {mailFromName = "Haskavel Test"}
    , queue = defaultQueueConfig
    , schedule = defaultScheduleConfig Test DbPostgres
    , cache = defaultCacheConfig Test
    , rateLimit = defaultRateLimitConfig Test
    , allowLocalStateInProduction = False
    , observability = defaultObservabilityConfig Test "Haskavel Test"
    }

testPasswordHasher :: IO PasswordHasher
testPasswordHasher = newPasswordHasher 2 testArgon2Params

testAuthorPrincipal :: Principal
testAuthorPrincipal =
  Principal
    { principalId = "42"
    , principalAccountId = Just 42
    , principalEmail = Just "author@example.test"
    , principalDisplayName = Just "Starter Author"
    , principalRoles = ["author"]
    , principalEmailVerified = True
    , principalSessionId = Nothing
    }

{- | Creates a signed authenticated session for the given Principal on AppEnv and
installs a PrincipalLoader matching its principalAccountId. Returns the updated
AppEnv, the Cookie header value, and the active CSRF token text.
-}
actingAsPrincipal :: Principal -> AppEnv -> IO (AppEnv, ByteString, Text)
actingAsPrincipal p env = do
  let mAcctId = p.principalAccountId
  (sid, rec) <- env.sessionStore.createSession mAcctId (Just "127.0.0.1") (Just "haskavel-test")
  let signed = signSessionToken env.config.sessionSecret sid
      cookieHeader =
        sessionCookieName
          <> "="
          <> signed
          <> "; "
          <> xsrfCookieName
          <> "="
          <> TE.encodeUtf8 rec.csrfToken
      prevLoader = env.principalLoader
      nextLoader acctId =
        if Just acctId == mAcctId
          then pure (Just p)
          else prevLoader acctId
      env' = env {principalLoader = nextLoader}
  pure (env', cookieHeader, rec.csrfToken)

mkTestAppEnv :: IO (AppEnv, TestHandles)
mkTestAppEnv = do
  let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
  fc <- newFakeClock t0
  cl <- newCapturingLogger
  cm <- newCapturingMailer
  ims <- newInMemoryStorage
  let clk = fakeClockCapability fc
      cfg = defaultTestCoreConfig
  sessions <- newInMemorySessionStore clk (sessionConfigFromCore cfg)
  hasher <- testPasswordHasher
  throttle <- inMemoryLoginThrottle clk (throttleConfigFromCore cfg)
  cacheStore <- newLocalMemoryCache clk defaultLocalCacheMaxEntries
  rlStore <- newLocalMemoryRateLimiter clk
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
          { config = cfg
          , dbPool = Nothing
          , clock = clk
          , logger = capturingLoggerCapability cl
          , mailer = capturingMailerCapability cm
          , storage = inMemoryStorageCapability ims
          , sessionStore = sessions
          , passwordHasher = hasher
          , loginThrottle = throttle
          , cache = cacheStore
          , rateLimiter = rlStore
          , tracer = noopTracer
          , metrics = noopMetrics
          , principalLoader = const (pure Nothing)
          , shutdown = shutdown
          , assetVersion = cfg.assetVersion
          }
  pure (env, handles)

mkTestRequestContext :: AppEnv -> IO RequestContext
mkTestRequestContext env = mkRequestContext env Wai.defaultRequest
