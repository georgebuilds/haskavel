module Application
  ( module Application.Monad
  , computeSchemaFingerprint
  , acquireAppResources
  , releaseAppResources
  , withAppResources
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
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (forever)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (ReaderT)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.Word (Word32, Word64)
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql, runSqlPool)
import Domain.Posts (PostId (..), UserId (..))
import Framework.Contract (encodeContract)
import Framework.Web.Inertia (BrowserAction (..), Page (..), renderInertiaDocument)
import Framework.Web.Session
  ( SessionId (..)
  , newInMemorySessionStore
  , newSessionHandle
  )
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Http.Controllers.Posts qualified as PostsController
import Http.Requests.StorePost (UpdatePostInput)
import Models.Accounts qualified as ModelsAccounts
import Models.Publishing qualified as ModelsPublishing
import Network.HTTP.Types
  ( hContentType
  , hLocation
  , methodGet
  , methodPatch
  , methodPost
  , methodPut
  , status200
  , status303
  , status404
  , status405
  , status409
  , status422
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
import Policies.Post (Principal (..), Role (..))
import System.IO (hFlush, stdout)
import System.Mem (performMajorGC)
import Text.Read (readMaybe)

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
  pure
    AppEnv
      { config = resources.config
      , dbPool = Just resources.dbPool
      , sessionStore = resources.sessionStore
      , postStore = posts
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
  let env =
        AppEnv
          { config = cfg
          , dbPool = Nothing
          , sessionStore = sessions
          , postStore = posts
          , assetVersion = cfg.assetVersion
          , nowUtc = getCurrentTime
          }
  pure (buildWaiApp env)

buildWaiApp :: AppEnv -> Wai.Application
buildWaiApp env req respond = do
  sessionHandle <- newSessionHandle env.sessionStore env.config.sessionSecret (SessionId "test-session") "csrf-token-stage0"
  let path = Wai.pathInfo req
      method = Wai.requestMethod req
      hdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      mInertiaVer = TE.decodeUtf8 <$> lookup "X-Inertia-Version" hdrs
      rawUrl = TE.decodeUtf8 (Wai.rawPathInfo req <> Wai.rawQueryString req)
      editorPrincipal = Principal { userId = UserId 1, role = EditorRole }
  case (method, path) of
    (m, ["healthz"]) | m == methodGet ->
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          ( encode $
              object
                [ "status" .= PostsController.controllerHealthMarker
                , "s3Driver" .= s3DriverStatus
                ]
          )
    (m, ["posts"]) | m == methodGet ->
      if isInertia && maybe False (/= env.assetVersion) mInertiaVer
        then respond $ Wai.responseLBS status409 [("X-Inertia-Location", TE.encodeUtf8 rawUrl)] ""
        else do
          Page props <- runWebM env sessionHandle PostsController.index
          respondInertiaOrHtml isInertia "Posts/Index" rawUrl env.assetVersion props Nothing respond
    (m, ["posts", pidTxt, "edit"]) | m == methodGet ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid ->
          if isInertia && maybe False (/= env.assetVersion) mInertiaVer
            then respond $ Wai.responseLBS status409 [("X-Inertia-Location", TE.encodeUtf8 rawUrl)] ""
            else do
              -- Exercise live DB pool when running under spike-dev / spike-app
              _ <- runAppM env pingDatabase
              mPage <- runWebM env sessionHandle (PostsController.edit pid)
              mPost <- runAppM env (lookupPost pid)
              case (mPage, mPost) of
                (Just (Page props), Just domPost) -> do
                  previewHtml <-
                    if env.config.runtimeTemplates
                      then do
                        rawTpl <- TE.decodeUtf8Lenient <$> BS8.readFile "resources/views/posts/edit.hamlet"
                        pure (PostsController.editHtmlPreviewRuntime rawTpl "csrf-token-stage0" domPost)
                      else pure (PostsController.editHtmlPreview "csrf-token-stage0" domPost)
                  respondInertiaOrHtml
                    isInertia
                    "Posts/Edit"
                    rawUrl
                    env.assetVersion
                    props
                    (Just previewHtml)
                    respond
                _ -> respondNotFound respond
    (m, ["posts", pidTxt]) | m == methodPut ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          body <- Wai.strictRequestBody req
          case eitherDecode @UpdatePostInput body of
            Left err ->
              respond $
                Wai.responseLBS
                  status422
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["error" .= T.pack err]))
            Right input -> do
              mAct <- runWebM env sessionHandle (PostsController.update editorPrincipal pid input)
              case mAct of
                Nothing -> respondNotFound respond
                Just (RedirectSeeOther loc) ->
                  respond $ Wai.responseLBS status303 [(hLocation, TE.encodeUtf8 loc)] ""
    (m, ["api", "posts", pidTxt]) | m == methodGet ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          mDto <- runAppM env (PostsController.apiShow pid)
          case mDto of
            Nothing -> respondNotFound respond
            Just dto ->
              respond $
                Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8")]
                  (encodeContract dto)
    (m, ["api", "posts", pidTxt]) | m == methodPatch ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          body <- Wai.strictRequestBody req
          case eitherDecode @UpdatePostInput body of
            Left err ->
              respond $
                Wai.responseLBS
                  status422
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["error" .= T.pack err]))
            Right input -> do
              res <- runAppM env (PostsController.apiPatch pid input)
              case res of
                Left msg ->
                  respond $
                    Wai.responseLBS
                      status422
                      [(hContentType, "application/json; charset=utf-8")]
                      (encode (object ["error" .= msg]))
                Right Nothing -> respondNotFound respond
                Right (Just dto) ->
                  respond $
                    Wai.responseLBS
                      status200
                      [(hContentType, "application/json; charset=utf-8")]
                      (encodeContract dto)
    (_, ["posts"]) -> respondMethodNotAllowed respond
    _ -> respondNotFound respond
  where
    parsePostId :: Text -> Maybe PostId
    parsePostId raw = PostId <$> readMaybe (T.unpack raw)

    respondNotFound cb =
      cb $ Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found"

    respondMethodNotAllowed cb =
      cb $ Wai.responseLBS status405 [(hContentType, "text/plain; charset=utf-8")] "Method Not Allowed"

    respondInertiaOrHtml isInertia compName rawUrl assetVer props mPreviewHtml cb =
      if isInertia
        then
          cb $
            Wai.responseLBS
              status200
              [ (hContentType, "application/json; charset=utf-8")
              , ("X-Inertia", "true")
              , ("Vary", "X-Inertia")
              ]
              ( encode $
                  object
                    [ "component" .= compName
                    , "props" .= props
                    , "url" .= rawUrl
                    , "version" .= assetVer
                    , "clearHistory" .= False
                    , "encryptHistory" .= False
                    ]
              )
        else
          let doc = renderInertiaDocument compName rawUrl assetVer props
              enriched =
                case mPreviewHtml of
                  Nothing -> doc
                  Just previewHtml ->
                    injectAppPreview previewHtml doc
           in cb $
                Wai.responseLBS
                  status200
                  [ (hContentType, "text/html; charset=utf-8")
                  , ("Vary", "X-Inertia")
                  ]
                  enriched

    injectAppPreview :: LazyByteString -> LazyByteString -> LazyByteString
    injectAppPreview preview doc =
      let marker = "<div id=\"app\"></div>"
          docTxt = TE.decodeUtf8Lenient (LBS.toStrict doc)
          previewTxt = TE.decodeUtf8Lenient (LBS.toStrict preview)
          replacement = "<div id=\"app\">" <> previewTxt <> "</div>"
       in LBS.fromStrict (TE.encodeUtf8 (T.replace marker replacement docTxt))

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
  BS8.putStrLn ("@@SPIKE_RELOAD_JSON@@" <> LBS.toStrict payload)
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
