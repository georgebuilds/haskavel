module Haskavel.Core.Dev (
  DevHooks (..),
  devReload,
  devReloadJson,
  devTriggerGc,
  devShutdown,
  withDevApp,
  withDevResourceScope,
  currentDevResourceScope,
  runTinker,
  runTinkerTx,
  module Haskavel.Core.Dev.BootStore,
) where

import Control.Concurrent (ThreadId, myThreadId, threadDelay)
import Control.Concurrent.Async (Async, async, cancel)
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  orElse,
  readTVar,
  readTVarIO,
  registerDelay,
  writeTVar,
 )
import Control.Exception (bracket, bracket_, finally, onException)
import Control.Monad (forever, when)
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word64)
import Database.Persist (EntityDef)
import Foreign.Store (Store (..), deleteStore, lookupStore, readStore, writeStore)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Haskavel.Config (
  ConfigFingerprint (..),
  CoreConfig (..),
  ObservabilityConfig (..),
  PoolConfig (..),
 )
import Haskavel.Core.App (
  AppEnv,
  AppM,
  AppResources (..),
  runAppM,
 )
import Haskavel.Core.Dev.BootStore
import Haskavel.Core.Lifecycle (
  ResourceScope,
  newResourceScope,
  releaseResourceScope,
  withResourceScope,
 )
import Haskavel.Data (transaction_)
import Haskavel.Data.Migrations (defaultMigrationConfig, readSchemaFingerprint)
import Haskavel.Data.SchemaCheck (modelWitness)
import Haskavel.Data.Tx (TxM)
import Haskavel.Observability (noopTracer, structuredLogTracerWithAudit)
import Haskavel.Services (stderrJsonLogger, systemClock)
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Network.HTTP.Types (hContentType, methodGet, methodPost, status200)
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (AI_PASSIVE),
  SocketOption (ReuseAddr),
  SocketType (Stream),
  bind,
  close,
  defaultHints,
  getAddrInfo,
  listen,
  openSocket,
  setSocketOption,
  socketPort,
 )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)

{-# NOINLINE devResourceScopesRef #-}
devResourceScopesRef :: IORef (Map ThreadId ResourceScope)
devResourceScopesRef = unsafePerformIO (newIORef Map.empty)

-- | Binds a 'ResourceScope' on the current thread for 'devBuildAppEnv' callers.
withDevResourceScope :: ResourceScope -> IO a -> IO a
withDevResourceScope scope action = do
  tid <- myThreadId
  bracket
    ( atomicModifyIORef' devResourceScopesRef $ \m ->
        (Map.insert tid scope m, Map.lookup tid m)
    )
    ( \mPrev ->
        atomicModifyIORef' devResourceScopesRef $ \m ->
          (maybe (Map.delete tid m) (\prev -> Map.insert tid prev m) mPrev, ())
    )
    (const action)

-- | Returns the active 'ResourceScope' bound by 'withDevResourceScope', if any.
currentDevResourceScope :: IO (Maybe ResourceScope)
currentDevResourceScope = do
  tid <- myThreadId
  Map.lookup tid <$> readIORef devResourceScopesRef

genScopeStoreSlot :: Store (Word32, TVar (Maybe ResourceScope))
genScopeStoreSlot = Store (bootStoreIndex + 2)

readRetainedGenScopeVar :: IO (TVar (Maybe ResourceScope))
readRetainedGenScopeVar = do
  mStore <- lookupStore (bootStoreIndex + 2)
  case mStore of
    Nothing -> do
      v <- newTVarIO Nothing
      writeStore genScopeStoreSlot (bootStoreLayoutVersion, v)
      pure v
    Just _ -> do
      (ver, v) <- readStore genScopeStoreSlot
      if ver == bootStoreLayoutVersion
        then pure v
        else do
          deleteStore genScopeStoreSlot
          v' <- newTVarIO Nothing
          writeStore genScopeStoreSlot (bootStoreLayoutVersion, v')
          pure v'

releasePreviousGenScope :: IO ()
releasePreviousGenScope = do
  mStore <- lookupStore (bootStoreIndex + 2)
  case mStore of
    Nothing -> pure ()
    Just _ -> do
      (ver, v) <- readStore genScopeStoreSlot
      when (ver == bootStoreLayoutVersion) $ do
        mPrev <- atomically $ do
          prev <- readTVar v
          writeTVar v Nothing
          pure prev
        traverse_ releaseResourceScope mPrev

clearRetainedGenScope :: IO ()
clearRetainedGenScope = do
  releasePreviousGenScope
  mStore <- lookupStore (bootStoreIndex + 2)
  case mStore of
    Nothing -> pure ()
    Just _ -> deleteStore genScopeStoreSlot

resourcesStoreSlot :: Store (Word32, TVar AppResources)
resourcesStoreSlot = Store (bootStoreIndex + 1)

readRetainedResources :: IO (Maybe (TVar AppResources))
readRetainedResources = do
  mStore <- lookupStore (bootStoreIndex + 1)
  case mStore of
    Nothing -> pure Nothing
    Just _ -> do
      (ver, resVar) <- readStore resourcesStoreSlot
      if ver == bootStoreLayoutVersion
        then pure (Just resVar)
        else pure Nothing

writeRetainedResources :: TVar AppResources -> IO ()
writeRetainedResources resVar = writeStore resourcesStoreSlot (bootStoreLayoutVersion, resVar)

clearRetainedResources :: IO ()
clearRetainedResources = do
  mStore <- lookupStore (bootStoreIndex + 1)
  case mStore of
    Nothing -> pure ()
    Just _ -> deleteStore resourcesStoreSlot

-- | Application-supplied hooks bound once in starter/app/Dev.hs.
data DevHooks = DevHooks
  { devLoadCoreConfig :: !(IO CoreConfig)
  , devConfigFingerprint :: !(CoreConfig -> ConfigFingerprint)
  , devEntityDefs :: ![EntityDef]
  , devAcquireResources :: !(ResourceScope -> CoreConfig -> IO AppResources)
  , devBuildAppEnv :: !(AppResources -> IO AppEnv)
  , devBuildWaiApp :: !(AppEnv -> IO Wai.Application)
  , devDrainTimeoutUs :: !Int
  }

spawnScopedWorker :: IO (Async ())
spawnScopedWorker =
  async (forever (threadDelay 60_000_000))

drainInFlightCount :: Int -> TVar Int -> IO ()
drainInFlightCount timeoutMicros inFlightVar = do
  timedOutVar <- registerDelay (max 1 timeoutMicros)
  atomically $
    ( do
        n <- readTVar inFlightVar
        check (n <= 0)
    )
      `orElse` ( do
                   done <- readTVar timedOutVar
                   check done
               )

readGhcLiveBytes :: IO Word64
readGhcLiveBytes = do
  enabled <- getRTSStatsEnabled
  if enabled
    then gcdetails_live_bytes . gc <$> getRTSStats
    else pure 0

devTriggerGc :: IO Word64
devTriggerGc = do
  performMajorGC
  readGhcLiveBytes

{- | Executed inside GHCi by `haskavel dev` on initial boot and after every clean `:reload`.
Reuses dbPool when ConfigFingerprint and SchemaFingerprint match; otherwise drains
in-flight requests, releases the prior ResourceScope, rebuilds resources, and increments
poolRevision.
-}
devReload :: DevHooks -> IO ReloadOutcome
devReload hooks = do
  t0 <- getMonotonicTimeNSec
  cfg <- hooks.devLoadCoreConfig
  let cfgFp = hooks.devConfigFingerprint cfg
      newCfgFp = cfgFp.unConfigFingerprint
      witness = modelWitness hooks.devEntityDefs
  newSchFp <- readSchemaFingerprint (defaultMigrationConfig cfg.databaseUrl) witness
  mShell <- readInnerShell
  case mShell of
    Nothing -> do
      scope <- newResourceScope
      genScope <- newResourceScope
      ( do
          resources <- hooks.devAcquireResources scope cfg
          env <- withDevResourceScope genScope (hooks.devBuildAppEnv resources)
          waiApp <- hooks.devBuildWaiApp env
          worker <- spawnScopedWorker
          genVar <- newTVarIO (1 :: Word32)
          poolRevVar <- newTVarIO (1 :: Word32)
          inFlightVar <- newTVarIO (0 :: Int)
          statusVar <- newTVarIO (ServingCurrent 1 InitialBoot)
          cfgFpVar <- newTVarIO newCfgFp
          schFpVar <- newTVarIO newSchFp
          poolVar <- newTVarIO resources.dbPool
          releaseVar <- newTVarIO (releaseResourceScope scope)
          workersVar <- newTVarIO [worker]
          appRef <- newIORef waiApp
          let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
          addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
          addr <- case addrs of
            a : _ -> pure a
            [] -> fail "Failed to resolve 127.0.0.1 ephemeral address"
          sock <- openSocket addr
          ( do
              setSocketOption sock ReuseAddr 1
              bind sock (addrAddress addr)
              listen sock 128
            )
            `onException` close sock
          portNum <- fromIntegral <$> socketPort sock
          let innerGateApp :: Wai.Application
              innerGateApp req respond =
                case (Wai.requestMethod req, Wai.pathInfo req) of
                  (m, ["__inner", "stats"])
                    | m == methodGet -> do
                        gen <- readTVarIO genVar
                        pRev <- readTVarIO poolRevVar
                        inflight <- readTVarIO inFlightVar
                        workers <- readTVarIO workersVar
                        liveBytes <- readGhcLiveBytes
                        cFp <- readTVarIO cfgFpVar
                        sFp <- readTVarIO schFpVar
                        respond $
                          Wai.responseLBS
                            status200
                            [(hContentType, "application/json; charset=utf-8")]
                            ( encode $
                                object
                                  [ "generation" .= gen
                                  , "poolRevision" .= pRev
                                  , "inFlightRequests" .= inflight
                                  , "activeScopedWorkers" .= length workers
                                  , "ghcLiveBytes" .= liveBytes
                                  , "configFingerprint" .= TE.decodeUtf8Lenient cFp
                                  , "schemaFingerprint" .= TE.decodeUtf8Lenient sFp
                                  ]
                            )
                  (m, ["__inner", "gc"])
                    | m == methodPost -> do
                        liveBytes <- devTriggerGc
                        respond $
                          Wai.responseLBS
                            status200
                            [(hContentType, "application/json; charset=utf-8")]
                            (encode (object ["ghcLiveBytes" .= liveBytes]))
                  _ ->
                    bracket_
                      (atomically (modifyTVar' inFlightVar (+ 1)))
                      (atomically (modifyTVar' inFlightVar (subtract 1)))
                      ( do
                          currentApp <- readIORef appRef
                          currentApp req respond
                      )
          warpThread <-
            async $
              finally
                (Warp.runSettingsSocket Warp.defaultSettings sock innerGateApp)
                (close sock)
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
                  , innerPort = portNum
                  , innerWarpThread = warpThread
                  }
          writeInnerShell shell
          resVar <- newTVarIO resources
          writeRetainedResources resVar
          genScopeVar <- readRetainedGenScopeVar
          atomically (writeTVar genScopeVar (Just genScope))
          t1 <- getMonotonicTimeNSec
          pure
            ReloadOutcome
              { outcomeGeneration = 1
              , outcomeMode = InitialBoot
              , outcomeInnerPort = portNum
              , outcomePoolRevision = 1
              , outcomeSwapMs = fromIntegral (t1 - t0) / 1_000_000.0
              , outcomeActiveWorkers = 1
              , outcomeConfigFingerprint = newCfgFp
              , outcomeSchemaFingerprint = newSchFp
              }
        )
        `onException` (releaseResourceScope genScope `finally` releaseResourceScope scope)
    Just shell -> do
      oldCfgFp <- readTVarIO shell.configFingerprint
      oldSchFp <- readTVarIO shell.schemaFingerprint
      oldPool <- readTVarIO shell.dbPool
      oldRelease <- readTVarIO shell.releaseResources
      oldWorkers <- readTVarIO shell.scopedWorkers
      oldGen <- readTVarIO shell.generation
      oldPoolRev <- readTVarIO shell.poolRevision
      mResVar <- readRetainedResources
      case (newCfgFp == oldCfgFp && newSchFp == oldSchFp, mResVar) of
        (True, Just resVar) -> do
          let freshLogger = stderrJsonLogger cfg.logLevel
              freshTracer =
                if cfg.observability.obsTracingEnabled
                  then structuredLogTracerWithAudit systemClock freshLogger True (defaultSecretAuditConfig cfg)
                  else noopTracer
          prevRes <- readTVarIO resVar
          let nextRes =
                prevRes
                  { coreConfig = cfg
                  , configFingerprint = cfgFp
                  , dbPool = oldPool
                  , logger = freshLogger
                  , tracer = freshTracer
                  , assetVersion = cfg.assetVersion
                  }
          atomically (writeTVar resVar nextRes)
          genScope <- newResourceScope
          (nextGen, mOldGenScope) <-
            ( do
                newEnv <- withDevResourceScope genScope (hooks.devBuildAppEnv nextRes)
                newApp <- hooks.devBuildWaiApp newEnv
                freshWorker <- spawnScopedWorker
                let nextG = oldGen + 1
                genScopeVar <- readRetainedGenScopeVar
                writeIORef shell.currentWaiApp newApp
                prevGen <- atomically $ do
                  prev <- readTVar genScopeVar
                  writeTVar genScopeVar (Just genScope)
                  writeTVar shell.scopedWorkers [freshWorker]
                  writeTVar shell.generation nextG
                  writeTVar shell.statusVar (ServingCurrent (fromIntegral nextG) CompatibleSwap)
                  pure prev
                pure (nextG, prevGen)
            )
              `onException` releaseResourceScope genScope
          traverse_ cancel oldWorkers
          drainInFlightCount hooks.devDrainTimeoutUs shell.inFlightRequests
          traverse_ releaseResourceScope mOldGenScope
          t1 <- getMonotonicTimeNSec
          pure
            ReloadOutcome
              { outcomeGeneration = nextGen
              , outcomeMode = CompatibleSwap
              , outcomeInnerPort = shell.innerPort
              , outcomePoolRevision = oldPoolRev
              , outcomeSwapMs = fromIntegral (t1 - t0) / 1_000_000.0
              , outcomeActiveWorkers = 1
              , outcomeConfigFingerprint = newCfgFp
              , outcomeSchemaFingerprint = newSchFp
              }
        _ -> do
          atomically (writeTVar shell.statusVar (DrainingAndRebuilding (fromIntegral oldGen)))
          drainInFlightCount hooks.devDrainTimeoutUs shell.inFlightRequests
          traverse_ cancel oldWorkers
          releasePreviousGenScope
          oldRelease
          newScope <- newResourceScope
          genScope <- newResourceScope
          ( do
              newResources <- hooks.devAcquireResources newScope cfg
              newEnv <- withDevResourceScope genScope (hooks.devBuildAppEnv newResources)
              newApp <- hooks.devBuildWaiApp newEnv
              freshWorker <- spawnScopedWorker
              let nextGen = oldGen + 1
                  nextPoolRev = oldPoolRev + 1
              genScopeVar <- readRetainedGenScopeVar
              writeIORef shell.currentWaiApp newApp
              mRetainedVar <- readRetainedResources
              case mRetainedVar of
                Just resVar -> atomically (writeTVar resVar newResources)
                Nothing -> newTVarIO newResources >>= writeRetainedResources
              atomically $ do
                writeTVar genScopeVar (Just genScope)
                writeTVar shell.dbPool newResources.dbPool
                writeTVar shell.releaseResources (releaseResourceScope newScope)
                writeTVar shell.configFingerprint newCfgFp
                writeTVar shell.schemaFingerprint newSchFp
                writeTVar shell.scopedWorkers [freshWorker]
                writeTVar shell.poolRevision nextPoolRev
                writeTVar shell.generation nextGen
                writeTVar shell.statusVar (ServingCurrent (fromIntegral nextGen) DrainedRebuild)
              t1 <- getMonotonicTimeNSec
              pure
                ReloadOutcome
                  { outcomeGeneration = nextGen
                  , outcomeMode = DrainedRebuild
                  , outcomeInnerPort = shell.innerPort
                  , outcomePoolRevision = nextPoolRev
                  , outcomeSwapMs = fromIntegral (t1 - t0) / 1_000_000.0
                  , outcomeActiveWorkers = 1
                  , outcomeConfigFingerprint = newCfgFp
                  , outcomeSchemaFingerprint = newSchFp
                  }
            )
            `onException` (releaseResourceScope genScope `finally` releaseResourceScope newScope)

devReloadJson :: DevHooks -> IO ()
devReloadJson hooks = do
  outcome <- devReload hooks
  let modeText :: Text
      modeText =
        case outcome.outcomeMode of
          InitialBoot -> "initial"
          CompatibleSwap -> "compatible"
          DrainedRebuild -> "rebuilt"
      payload =
        encode $
          object
            [ "generation" .= outcome.outcomeGeneration
            , "mode" .= modeText
            , "innerPort" .= outcome.outcomeInnerPort
            , "poolRevision" .= outcome.outcomePoolRevision
            , "swapMs" .= outcome.outcomeSwapMs
            , "activeScopedWorkers" .= outcome.outcomeActiveWorkers
            , "configFingerprint" .= TE.decodeUtf8Lenient outcome.outcomeConfigFingerprint
            , "schemaFingerprint" .= TE.decodeUtf8Lenient outcome.outcomeSchemaFingerprint
            ]
  BS8.putStrLn ("@@HASKAVEL_RELOAD_JSON@@" <> LBS.toStrict payload)
  hFlush stdout

devShutdown :: IO ()
devShutdown = do
  mShell <- readInnerShell
  case mShell of
    Nothing -> pure ()
    Just shell -> do
      atomically (writeTVar shell.statusVar ShuttingDown)
      drainInFlightCount 3_000_000 shell.inFlightRequests
      workers <- readTVarIO shell.scopedWorkers
      traverse_ cancel workers
      cancel shell.innerWarpThread
      clearRetainedGenScope
      releaseAct <- readTVarIO shell.releaseResources
      releaseAct
      clearRetainedResources
      clearInnerShell

{- | Scoped REPL and tinker helper. Acquires a small two-connection pool inside
withResourceScope so normal return, synchronous exceptions, and Async.cancel all
leave zero residual PostgreSQL sessions.
-}
withDevApp :: DevHooks -> (AppEnv -> IO a) -> IO a
withDevApp hooks action = do
  cfg <- hooks.devLoadCoreConfig
  let pc = cfg.pool
      devCfg = cfg {pool = pc {maxConnections = min 2 pc.maxConnections, idleSeconds = 5}}
  withResourceScope $ \scope -> do
    resources <- hooks.devAcquireResources scope devCfg
    env <- withDevResourceScope scope (hooks.devBuildAppEnv resources)
    action env

runTinker :: DevHooks -> AppM a -> IO a
runTinker hooks appAction = withDevApp hooks (`runAppM` appAction)

runTinkerTx :: DevHooks -> TxM a -> IO a
runTinkerTx hooks txAction = withDevApp hooks (\env -> runAppM env (transaction_ txAction))
