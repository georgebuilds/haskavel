module Haskavel.Core.DevSpec (spec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (AsyncCancelled, async, cancel, waitCatch)
import Control.Concurrent.STM (newTVarIO)
import Control.Exception (ErrorCall, bracket, finally, fromException, try)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (newIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config (
  CoreConfig (..),
  PoolConfig (..),
  computeConfigFingerprint,
  defaultCoreConfig,
 )
import Haskavel.Config.Secret (mkDatabaseUrl)
import Haskavel.Core.App (AppEnv (..), AppResources (..), acquireCoreResources)
import Haskavel.Core.Dev (
  DevHooks (..),
  InnerShell (..),
  ReloadMode (..),
  ReloadStatus (..),
  bootStoreIndex,
  bootStoreLayoutVersion,
  clearInnerShell,
  lookupInnerShell,
  readInnerShell,
  runTinker,
  runTinkerTx,
  withDevApp,
  writeInnerShell,
 )
import Haskavel.Data.Tx (withTxPgConn)
import Haskavel.Services (localDiskStorage, logCaptureMailer, systemClock)
import Network.HTTP.Types (status200)
import Network.Wai qualified as Wai
import System.Environment (lookupEnv)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

defaultTestDatabaseUrl :: String
defaultTestDatabaseUrl = "postgresql://postgres:postgres@127.0.0.1:5432/haskavel_test"

appendApplicationName :: String -> String -> ByteString
appendApplicationName baseUrl appName =
  let sep = if '?' `elem` baseUrl then "&" else "?"
   in BS8.pack (baseUrl <> sep <> "application_name=" <> appName)

countActiveSessions :: ByteString -> Text -> IO Int
countActiveSessions connStr appName =
  bracket (PG.connectPostgreSQL connStr) PG.close $ \conn -> do
    [PG.Only cnt] <-
      PG.query
        conn
        "SELECT count(*)::int FROM pg_stat_activity WHERE application_name = ?"
        (PG.Only appName)
    pure cnt

mkTestDevHooks :: ByteString -> DevHooks
mkTestDevHooks dbUrl =
  let cfg =
        defaultCoreConfig
          { databaseUrl = mkDatabaseUrl dbUrl
          , pool =
              PoolConfig
                { maxConnections = 4
                , idleSeconds = 5
                , stripeCount = Nothing
                }
          }
   in DevHooks
        { devLoadCoreConfig = pure cfg
        , devConfigFingerprint = computeConfigFingerprint
        , devEntityDefs = []
        , devAcquireResources = acquireCoreResources
        , devBuildAppEnv = \resources -> do
            storage <- localDiskStorage "/tmp/haskavel-devspec-storage"
            pure
              AppEnv
                { config = resources.coreConfig
                , dbPool = resources.dbPool
                , clock = systemClock
                , logger = resources.logger
                , mailer = logCaptureMailer resources.logger
                , storage = storage
                , sessionStore = resources.sessionStore
                , passwordHasher = resources.passwordHasher
                , loginThrottle = resources.loginThrottle
                , cache = resources.cache
                , rateLimiter = resources.rateLimiter
                , tracer = resources.tracer
                , metrics = resources.metrics
                , principalLoader = const (pure Nothing)
                , shutdown = resources.shutdown
                , assetVersion = resources.assetVersion
                }
        , devBuildWaiApp = \_ ->
            pure (\_ respond -> respond (Wai.responseLBS status200 [] "ok"))
        , devDrainTimeoutUs = 1_000_000
        }

spec :: Spec
spec = describe "Haskavel.Core.Dev" $ do
  describe "BootStore" $ do
    it "exposes layout version 1 at slot 0 and round-trips InnerShell cleanly" $ do
      bootStoreLayoutVersion `shouldBe` 1
      bootStoreIndex `shouldBe` 0
      clearInnerShell
      fmap (.innerPort) <$> readInnerShell >>= (`shouldBe` Nothing)
      genVar <- newTVarIO 1
      poolRevVar <- newTVarIO 1
      inFlightVar <- newTVarIO 0
      statusVar <- newTVarIO (ServingCurrent 1 InitialBoot)
      cfgFpVar <- newTVarIO "cfg-fp"
      schFpVar <- newTVarIO "sch-fp"
      poolVar <- newTVarIO Nothing
      releaseVar <- newTVarIO (pure ())
      workersVar <- newTVarIO []
      appRef <- newIORef (\_ respond -> respond (Wai.responseLBS status200 [] "ok"))
      dummyWarp <- async (pure ())
      let shell =
            InnerShell
              { layoutVersion = bootStoreLayoutVersion
              , generation = genVar
              , poolRevision = poolRevVar
              , inFlightRequests = inFlightVar
              , statusVar = statusVar
              , configFingerprint = cfgFpVar
              , schemaFingerprint = schFpVar
              , dbPool = poolVar
              , releaseResources = releaseVar
              , scopedWorkers = workersVar
              , currentWaiApp = appRef
              , innerPort = 43210
              , innerWarpThread = dummyWarp
              }
      ( do
          writeInnerShell shell
          mLoaded <- lookupInnerShell
          case mLoaded of
            Nothing -> expectationFailure "Expected InnerShell to be present in Foreign.Store"
            Just loaded -> do
              loaded.layoutVersion `shouldBe` bootStoreLayoutVersion
              loaded.innerPort `shouldBe` 43210
        )
        `finally` clearInnerShell
      fmap (.innerPort) <$> readInnerShell >>= (`shouldBe` Nothing)

  describe "Core Dev Postgres tinker lifecycle" $ do
    it "leaves 0 residual pg_stat_activity sessions after normal return, exception, and Async.cancel" $ do
      baseUrl <- fromMaybe defaultTestDatabaseUrl <$> lookupEnv "TEST_DATABASE_URL"
      let appName = "haskavel_devspec_tinker"
          taggedUrl = appendApplicationName baseUrl appName
          observerUrl = BS8.pack baseUrl
          hooks = mkTestDevHooks taggedUrl

      -- 1. Normal return via runTinkerTx
      txVal <-
        runTinkerTx hooks $
          withTxPgConn $ \conn -> do
            [PG.Only n] <- PG.query_ conn "SELECT 42::int"
            pure (n :: Int)
      txVal `shouldBe` 42
      threadDelay 50_000
      countActiveSessions observerUrl (T.pack appName) >>= (`shouldBe` 0)

      -- 2. Normal return via runTinker
      tinkerVal <- runTinker hooks (pure ("ok" :: Text))
      tinkerVal `shouldBe` "ok"
      threadDelay 50_000
      countActiveSessions observerUrl (T.pack appName) >>= (`shouldBe` 0)

      -- 3. Synchronous exception inside withDevApp
      syncRes <-
        try @ErrorCall $
          withDevApp hooks $ \_ ->
            error "simulated tinker failure"
      case syncRes of
        Right () -> expectationFailure "Expected synchronous exception"
        Left _ -> pure ()
      threadDelay 50_000
      countActiveSessions observerUrl (T.pack appName) >>= (`shouldBe` 0)

      -- 4. Asynchronous cancellation while holding an active session inside withDevApp
      entered <- newEmptyMVar
      worker <- async $
        runTinkerTx hooks $
          withTxPgConn $ \conn -> do
            [PG.Only _] <- PG.query_ conn "SELECT 1::int" :: IO [PG.Only Int]
            putMVar entered ()
            threadDelay 10_000_000
      takeMVar entered
      cancel worker
      outcome <- waitCatch worker
      case outcome of
        Right () -> expectationFailure "Expected AsyncCancelled"
        Left err ->
          case fromException @AsyncCancelled err of
            Nothing -> expectationFailure ("Expected AsyncCancelled, got: " <> show err)
            Just _ -> pure ()
      threadDelay 100_000
      countActiveSessions observerUrl (T.pack appName) >>= (`shouldBe` 0)
