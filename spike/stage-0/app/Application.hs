{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module Application
  ( module Application.Monad
  , RootApi
  , computeSchemaFingerprint
  , acquireAppResources
  , releaseAppResources
  , withAppResources
  , mkLiveAppEnv
  , withDevApp
  , runTinker
  , mkApplication
  , mkTestApplication
  , devReload
  , devReloadJson
  , devTriggerGc
  , devShutdown
  ) where

import Application.Monad
import BootStore
  ( InnerShell (..)
  , ReloadMode (..)
  , ReloadOutcome (..)
  , ReloadStatus (..)
  , bootStoreLayoutVersion
  , clearInnerShell
  , readInnerShell
  , writeInnerShell
  )
import Config
  ( AppConfig (..)
  , PoolConfig (..)
  , computeConfigFingerprint
  , defaultAppConfig
  , loadConfigFromEnv
  , s3DriverStatus
  )
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , check
  , modifyTVar'
  , newTVarIO
  , orElse
  , readTVar
  , readTVarIO
  , registerDelay
  , writeTVar
  )
import Control.Exception (bracket, bracket_, finally, try)
import Control.Monad (forever)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (ReaderT)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Pool (Pool, destroyAllResources)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.Word (Word32, Word64)
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql, runSqlPool)
import Domain.Posts (PostId (..))
import Framework.Web.Inertia (InertiaRuntime (..))
import Framework.Web.Session
  ( SessionHandle
  , newInMemorySessionStore
  , resolveOrInitSession
  )
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Http.Controllers.Posts qualified as PostsController
import Models.Accounts qualified as ModelsAccounts
import Models.Publishing qualified as ModelsPublishing
import Network.HTTP.Types
  ( hContentType
  , methodGet
  , methodPost
  , status200
  )
import Network.Socket
  ( AddrInfo (..)
  , AddrInfoFlag (AI_PASSIVE)
  , SocketOption (ReuseAddr)
  , SocketType (Stream)
  , bind
  , close
  , defaultHints
  , getAddrInfo
  , listen
  , openSocket
  , setSocketOption
  , socketPort
  )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..))
import Routes.Web (PostsWebRoutes (..), WebRoutes (..))
import Servant.API (Get, JSON, NamedRoutes, (:<|>) (..), (:>))
import Servant.Server
  ( Context (..)
  , Handler
  , ServerError (..)
  , ServerT
  , err404
  , err422
  , hoistServerWithContext
  , serveWithContext
  )
import Servant.Server.Generic (AsServerT)
import System.IO (hFlush, stdout)
import System.Mem (performMajorGC)
import Text.Read (readMaybe)

type RootApi =
  "healthz" :> Get '[JSON] Value
    :<|> NamedRoutes WebRoutes
    :<|> NamedRoutes ApiRoutes

computeSchemaFingerprint :: ByteString
computeSchemaFingerprint =
  let witness =
        TE.encodeUtf8 . T.pack $
          show
            ( ModelsAccounts.entityDefs
            , ModelsPublishing.entityDefs
            )
   in convertToBase Base16 (hashWith SHA256 witness)

pingPool :: Pool SqlBackend -> IO ()
pingPool pool = do
  _ <- runSqlPool (rawSql "SELECT 1" [] :: ReaderT SqlBackend IO [Single Int]) pool
  pure ()

acquireAppResources :: AppConfig -> IO AppResources
acquireAppResources cfg = do
  pool <- runNoLoggingT (createPostgresqlPool cfg.databaseUrl cfg.poolConfig.maxConnections)
  pingPool pool
  sessions <- newInMemorySessionStore
  pure
    AppResources
      { config = cfg
      , configFingerprint = computeConfigFingerprint cfg
      , schemaFingerprint = computeSchemaFingerprint
      , dbPool = pool
      , sessionStore = sessions
      , assetVersion = cfg.assetVersion
      }

releaseAppResources :: AppResources -> IO ()
releaseAppResources resources = destroyAllResources resources.dbPool

withAppResources :: AppConfig -> (AppResources -> IO a) -> IO a
withAppResources cfg = bracket (acquireAppResources cfg) releaseAppResources

mkLiveAppEnv :: AppResources -> IO AppEnv
mkLiveAppEnv resources = do
  posts <- newSeededPostStore
  sink <- newTVarIO []
  pure
    AppEnv
      { config = resources.config
      , dbPool = Just resources.dbPool
      , sessionStore = resources.sessionStore
      , postStore = posts
      , mailSink = sink
      , assetVersion = resources.assetVersion
      , nowUtc = getCurrentTime
      }

withDevApp :: (AppEnv -> IO a) -> IO a
withDevApp action = do
  cfg <- loadConfigFromEnv
  let pc = cfg.poolConfig
      devCfg = cfg { poolConfig = pc { maxConnections = 2, idleSeconds = 5 } }
  withAppResources devCfg $ \resources -> do
    env <- mkLiveAppEnv resources
    action env

runTinker :: AppM a -> IO a
runTinker appAction = withDevApp (`runAppM` appAction)

mkApplication :: AppResources -> IO Wai.Application
mkApplication resources = do
  env <- mkLiveAppEnv resources
  pure (buildWaiApp env)

mkTestApplication :: IO Wai.Application
mkTestApplication = do
  let cfg = defaultAppConfig
  sessions <- newInMemorySessionStore
  posts <- newSeededPostStore
  sink <- newTVarIO []
  let env =
        AppEnv
          { config = cfg
          , dbPool = Nothing
          , sessionStore = sessions
          , postStore = posts
          , mailSink = sink
          , assetVersion = cfg.assetVersion
          , nowUtc = getCurrentTime
          }
  pure (buildWaiApp env)

hoistAppMToHandler :: AppEnv -> AppM a -> Handler a
hoistAppMToHandler env action = do
  res <- liftIO (try @AppHttpError (runAppM env action))
  case res of
    Right ok -> pure ok
    Left (NotFoundError msg) ->
      throwError err404 { errBody = encode (object ["error" .= msg]), errHeaders = [(hContentType, "application/json; charset=utf-8")] }
    Left (ValidationError fieldErrs) ->
      throwError err422 { errBody = encode (object ["errors" .= fieldErrs]), errHeaders = [(hContentType, "application/json; charset=utf-8")] }

hoistWebMToHandler :: AppEnv -> SessionHandle -> WebM a -> Handler a
hoistWebMToHandler env sh action = do
  res <- liftIO (try @AppHttpError (runWebM env sh action))
  case res of
    Right ok -> pure ok
    Left (NotFoundError msg) ->
      throwError err404 { errBody = encode (object ["error" .= msg]), errHeaders = [(hContentType, "application/json; charset=utf-8")] }
    Left (ValidationError fieldErrs) ->
      throwError err422 { errBody = encode (object ["errors" .= fieldErrs]), errHeaders = [(hContentType, "application/json; charset=utf-8")] }

webRoutesServer :: WebRoutes (AsServerT WebM)
webRoutesServer =
  WebRoutes
    { posts =
        PostsWebRoutes
          { index = PostsController.index
          , edit = PostsController.edit
          , update = PostsController.update
          }
    }

apiRoutesServer :: ApiRoutes (AsServerT AppM)
apiRoutesServer =
  ApiRoutes
    { posts =
        PostsApiRoutes
          { show = PostsController.apiShow
          , patch = PostsController.apiPatch
          }
    }

healthHandler :: Handler Value
healthHandler =
  pure $
    object
      [ "status" .= PostsController.controllerHealthMarker
      , "s3Driver" .= s3DriverStatus
      ]

renderEditCompanion :: AppEnv -> Text -> Wai.Request -> IO (Maybe LazyByteString)
renderEditCompanion env csrf req =
  case Wai.pathInfo req of
    ["posts", pidTxt, "edit"] ->
      case PostId <$> readMaybe (T.unpack pidTxt) of
        Nothing -> pure Nothing
        Just pid -> do
          mDom <- runAppM env (lookupPost pid)
          case mDom of
            Nothing -> pure Nothing
            Just domPost ->
              if env.config.runtimeTemplates
                then do
                  rawTpl <- TE.decodeUtf8Lenient <$> BS8.readFile "resources/views/posts/edit.hamlet"
                  pure (Just (PostsController.editHtmlPreviewRuntime rawTpl csrf domPost))
                else pure (Just (PostsController.editHtmlPreview csrf domPost))
    _ -> pure Nothing

buildWaiApp :: AppEnv -> Wai.Application
buildWaiApp env req respond = do
  (sh, csrf) <- resolveOrInitSession env.sessionStore env.config.sessionSecret req
  let runtime =
        InertiaRuntime
          { assetVersion = env.assetVersion
          , sessionHandle = sh
          , csrfToken = csrf
          , secureCookies = False
          , htmlCompanionShell = renderEditCompanion env csrf
          }
      ctx = runtime :. EmptyContext
      ctxProxy = Proxy :: Proxy '[InertiaRuntime]
      webHandlerServer :: ServerT (NamedRoutes WebRoutes) Handler
      webHandlerServer =
        hoistServerWithContext (Proxy @(NamedRoutes WebRoutes)) ctxProxy (hoistWebMToHandler env sh) webRoutesServer
      apiHandlerServer :: ServerT (NamedRoutes ApiRoutes) Handler
      apiHandlerServer =
        hoistServerWithContext (Proxy @(NamedRoutes ApiRoutes)) ctxProxy (hoistAppMToHandler env) apiRoutesServer
      rootServer :: ServerT RootApi Handler
      rootServer = healthHandler :<|> webHandlerServer :<|> apiHandlerServer
  serveWithContext (Proxy @RootApi) ctx rootServer req respond

spawnScopedWorker :: IO (Async ())
spawnScopedWorker =
  async (forever (threadDelay 60_000_000))

drainInFlight :: Int -> TVar Int -> IO ()
drainInFlight timeoutMicros inFlightVar = do
  timedOutVar <- registerDelay timeoutMicros
  atomically $
    (do
      n <- readTVar inFlightVar
      check (n <= 0)
    )
      `orElse` (do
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

devReload :: IO ReloadOutcome
devReload = do
  t0 <- getMonotonicTimeNSec
  cfg <- loadConfigFromEnv
  let newCfgFp = computeConfigFingerprint cfg
      newSchFp = computeSchemaFingerprint
  mShell <- readInnerShell
  case mShell of
    Nothing -> do
      resources <- acquireAppResources cfg
      waiApp <- mkApplication resources
      worker <- spawnScopedWorker
      genVar <- newTVarIO (1 :: Word32)
      poolRevVar <- newTVarIO (1 :: Word32)
      inFlightVar <- newTVarIO (0 :: Int)
      statusVar <- newTVarIO (ServingCurrent 1 InitialBoot)
      cfgFpVar <- newTVarIO newCfgFp
      schFpVar <- newTVarIO newSchFp
      poolVar <- newTVarIO resources.dbPool
      workersVar <- newTVarIO [worker]
      appRef <- newIORef waiApp
      let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream }
      addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
      addr <- case addrs of
        a : _ -> pure a
        []    -> fail "Failed to resolve 127.0.0.1 ephemeral address"
      sock <- openSocket addr
      setSocketOption sock ReuseAddr 1
      bind sock (addrAddress addr)
      listen sock 128
      portNum <- fromIntegral <$> socketPort sock
      let innerGateApp :: Wai.Application
          innerGateApp req respond =
            case (Wai.requestMethod req, Wai.pathInfo req) of
              (m, ["__inner", "stats"]) | m == methodGet -> do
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
              (m, ["__inner", "gc"]) | m == methodPost -> do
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
                  (do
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
              , scopedWorkers = workersVar
              , currentWaiApp = appRef
              , innerPort = portNum
              , innerWarpThread = warpThread
              }
      writeInnerShell shell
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
    Just shell -> do
      oldCfgFp <- readTVarIO shell.configFingerprint
      oldSchFp <- readTVarIO shell.schemaFingerprint
      oldPool <- readTVarIO shell.dbPool
      oldWorkers <- readTVarIO shell.scopedWorkers
      oldGen <- readTVarIO shell.generation
      oldPoolRev <- readTVarIO shell.poolRevision
      if newCfgFp == oldCfgFp && newSchFp == oldSchFp
        then do
          traverse_ cancel oldWorkers
          freshWorker <- spawnScopedWorker
          sessions <- newInMemorySessionStore
          let resources =
                AppResources
                  { config = cfg
                  , configFingerprint = newCfgFp
                  , schemaFingerprint = newSchFp
                  , dbPool = oldPool
                  , sessionStore = sessions
                  , assetVersion = cfg.assetVersion
                  }
          newApp <- mkApplication resources
          let nextGen = oldGen + 1
          writeIORef shell.currentWaiApp newApp
          atomically $ do
            writeTVar shell.scopedWorkers [freshWorker]
            writeTVar shell.generation nextGen
            writeTVar shell.statusVar (ServingCurrent (fromIntegral nextGen) CompatibleSwap)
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
        else do
          atomically (writeTVar shell.statusVar (DrainingAndRebuilding (fromIntegral oldGen)))
          drainInFlight 5_000_000 shell.inFlightRequests
          traverse_ cancel oldWorkers
          destroyAllResources oldPool
          newResources <- acquireAppResources cfg
          newApp <- mkApplication newResources
          freshWorker <- spawnScopedWorker
          let nextGen = oldGen + 1
              nextPoolRev = oldPoolRev + 1
          writeIORef shell.currentWaiApp newApp
          atomically $ do
            writeTVar shell.dbPool newResources.dbPool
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

devReloadJson :: IO ()
devReloadJson = do
  outcome <- devReload
  let modeText :: Text
      modeText =
        case outcome.outcomeMode of
          InitialBoot    -> "initial"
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
  BS8.putStrLn ("@@SPIKE_RELOAD_JSON@@" <> BS8.toStrict payload)
  hFlush stdout

devShutdown :: IO ()
devShutdown = do
  mShell <- readInnerShell
  case mShell of
    Nothing -> pure ()
    Just shell -> do
      atomically (writeTVar shell.statusVar ShuttingDown)
      drainInFlight 3_000_000 shell.inFlightRequests
      workers <- readTVarIO shell.scopedWorkers
      traverse_ cancel workers
      cancel shell.innerWarpThread
      pool <- readTVarIO shell.dbPool
      destroyAllResources pool
      clearInnerShell
