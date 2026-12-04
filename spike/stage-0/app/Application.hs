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
import Control.Applicative ((<|>))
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
import Control.Exception (bracket, bracketOnError, bracket_, finally, try)
import Control.Monad (forever)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (ReaderT)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Pool (Pool, destroyAllResources)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (defaultTimeLocale, getCurrentTime, parseTimeM)
import Data.Word (Word32, Word64)
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql, runSqlPool)
import Domain.Posts (DomainPost (..), PostId (..))
import Framework.Contract (Patch (..))
import Framework.Data.Migrations qualified as Migrations
import Framework.Data.SchemaCheck (modelEntityDefs, modelWitness)
import Framework.Web.Inertia (InertiaRuntime (..))
import Framework.Web.Session
  ( SessionHandle (..)
  , newInMemorySessionStore
  , resolveOrInitSession
  , sessionSetCookieHeaders
  , verifyCsrfConstantTime
  )
import Framework.Web.View (AppRoute (..), AssetEnv (..), renderAppRoute)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Http.Controllers.Posts qualified as PostsController
import Http.Requests.StorePost (UpdatePostInput (..), ValidatedPostPatch (..), validateUpdatePost)
import Network.HTTP.Types
  ( Header
  , hContentType
  , hLocation
  , methodGet
  , methodPost
  , mkStatus
  , parseSimpleQuery
  , status200
  , status303
  , status404
  , status422
  )
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Views.InertiaRoot (InertiaRootViewModel (..), renderInertiaRoot)
import Views.Posts (PostEditViewModel (..), renderEditPostResponse, toPostEditViewModel)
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
computeSchemaFingerprint = Migrations.fingerprint (modelWitness modelEntityDefs) []

liveSchemaFingerprint :: AppConfig -> IO ByteString
liveSchemaFingerprint cfg = Migrations.readSchemaFingerprint cfg.databaseUrl (modelWitness modelEntityDefs)

pingPool :: Pool SqlBackend -> IO ()
pingPool pool = do
  _ <- runSqlPool (rawSql "SELECT 1" [] :: ReaderT SqlBackend IO [Single Int]) pool
  pure ()

acquireAppResources :: AppConfig -> IO AppResources
acquireAppResources cfg = do
  schemaFingerprint <- liveSchemaFingerprint cfg
  acquireResources cfg schemaFingerprint

acquireResources :: AppConfig -> ByteString -> IO AppResources
acquireResources cfg schemaFingerprint =
  bracketOnError
    (runNoLoggingT (createPostgresqlPool cfg.databaseUrl cfg.poolConfig.maxConnections))
    destroyAllResources $ \pool -> do
      pingPool pool
      sessions <- newInMemorySessionStore
      pure AppResources
        { config = cfg
        , configFingerprint = computeConfigFingerprint cfg
        , schemaFingerprint = schemaFingerprint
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
                then Just <$> PostsController.editHtmlPreviewRuntime csrf domPost
                else pure (Just (PostsController.editHtmlPreview csrf domPost))
    _ -> pure Nothing

buildWaiApp :: AppEnv -> Wai.Application
buildWaiApp env req respond = do
  (sh, csrf) <- resolveOrInitSession env.sessionStore env.config.sessionSecret req
  let cookieHdrs = sessionSetCookieHeaders False sh.secret sh.sessionId csrf
      isHtmx = lookup "HX-Request" (Wai.requestHeaders req) == Just "true"
      isFormPost =
        Wai.requestMethod req == methodPost
          && maybe False ("application/x-www-form-urlencoded" `BS.isPrefixOf`) (lookup hContentType (Wai.requestHeaders req))
  case (Wai.requestMethod req, Wai.pathInfo req) of
    (m, ["html", "posts", pidTxt, "edit"]) | m == methodGet ->
      case PostId <$> readMaybe (T.unpack pidTxt) of
        Nothing -> respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Invalid post id")
        Just pid -> do
          mSp <- runAppM env (lookupStoredPost pid)
          case mSp of
            Nothing -> respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Post not found")
            Just sp ->
              respond $
                Wai.responseLBS status200 (htmlFormHeaders cookieHdrs)
                  (renderHtml (renderEditPostResponse isHtmx (storedPostForm csrf sp)))
    (_, ["posts", pidTxt]) | isFormPost ->
      handleHtmlPostForm env csrf cookieHdrs isHtmx pidTxt req respond
    _ -> do
      let runtime =
            InertiaRuntime
              { assetVersion = env.assetVersion
              , sessionHandle = sh
              , csrfToken = csrf
              , secureCookies = False
              -- Servant consumes path segments before it calls the leaf handler.
              , htmlCompanionShell = const (renderEditCompanion env csrf req)
              , renderRootShell = \pageObj mCompanion ->
                  renderInertiaRoot
                    InertiaRootViewModel
                      { pageTitle = "Laravel Haskell"
                      , assetEnv = ViteDevServer "http://127.0.0.1:5173"
                      , encodedPageJson = encode pageObj
                      , companionHtml = mCompanion
                      }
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

htmlFormHeaders :: [Header] -> [Header]
htmlFormHeaders cookies = [(hContentType, "text/html; charset=utf-8"), ("Vary", "HX-Request")] <> cookies

storedPostForm :: Text -> StoredPost -> PostEditViewModel
storedPostForm csrf sp =
  (toPostEditViewModel csrf sp.domainPost)
    { embargoDateText = T.pack . show <$> sp.embargoDate
    , wordBudgetText = T.pack (show sp.wordBudget)
    }

handleHtmlPostForm ::
  AppEnv ->
  Text ->
  [Header] ->
  Bool ->
  Text ->
  Wai.Request ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
handleHtmlPostForm env expectedCsrf cookieHdrs isHtmx pidTxt req respond = do
  rawBody <- Wai.strictRequestBody req
  let params = Map.fromList [(TE.decodeUtf8Lenient k, TE.decodeUtf8Lenient v) | (k, v) <- parseSimpleQuery (LBS.toStrict rawBody)]
      providedToken = fromMaybe "" (Map.lookup "_token" params)
      methodOverride = T.toUpper (fromMaybe "POST" (Map.lookup "_method" params))
  if not (verifyCsrfConstantTime expectedCsrf providedToken)
    then respond (Wai.responseLBS (mkStatus 419 "Page Expired") [(hContentType, "text/plain; charset=utf-8")] "CSRF token mismatch (419 Page Expired).")
    else
      case (methodOverride, PostId <$> readMaybe (T.unpack pidTxt)) of
        ("PUT", Just pid) -> do
          mSp <- runAppM env (lookupStoredPost pid)
          case mSp of
            Nothing -> respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Post not found")
            Just sp -> do
              let original = storedPostForm expectedCsrf sp
                  rawTitle = Map.findWithDefault "" "title" params
                  rawSubtitle = Map.lookup "subtitle" params
                  rawEmbargo = Map.lookup "embargoDate" params
                  rawBudget = Map.findWithDefault original.wordBudgetText "wordBudget" params
                  rawBodyText = Map.lookup "body" params
                  embargoPatch = case T.strip <$> rawEmbargo of
                    Nothing -> Right Keep
                    Just "" -> Right Clear
                    Just value -> case parseTimeM True defaultTimeLocale "%F" (T.unpack value) of
                      Just day -> Right (Set day)
                      Nothing -> Left (Map.singleton "embargoDate" "Enter a date in YYYY-MM-DD format.")
                  subtitlePatch = case T.strip <$> rawSubtitle of
                    Nothing -> Keep
                    Just "" -> Clear
                    Just value -> Set value
                  validate = do
                    embargo <- embargoPatch
                    budget <- maybe (Left (Map.singleton "wordBudget" "Enter an integer word budget.")) Right (readMaybe (T.unpack rawBudget))
                    validateUpdatePost (UpdatePostInput rawTitle subtitlePatch embargo sp.domainPost.status budget)
              case validate of
                Left errors -> do
                  let vm = original
                        { titleText = rawTitle
                        , subtitleText = rawSubtitle <|> original.subtitleText
                        , embargoDateText = rawEmbargo <|> original.embargoDateText
                        , wordBudgetText = rawBudget
                        , bodyText = fromMaybe original.bodyText rawBodyText
                        , fieldErrors = errors
                        }
                  respond $
                    Wai.responseLBS status422 (htmlFormHeaders cookieHdrs)
                      (renderHtml (renderEditPostResponse isHtmx vm))
                Right patch -> do
                  saved <- runAppM env $
                    savePostPatchWithBody pid patch.validTitle patch.validSubtitle patch.validEmbargoDate patch.validStatus patch.validWordBudget rawBodyText
                  if isHtmx
                    then
                      respond $
                        Wai.responseLBS status200 (htmlFormHeaders cookieHdrs)
                          (renderHtml (renderEditPostResponse True (storedPostForm expectedCsrf saved)))
                    else
                      respond $
                        Wai.responseLBS
                          status303
                          ((hLocation, TE.encodeUtf8 (renderAppRoute (RouteHtmlPostEdit pid) [])) : cookieHdrs)
                          ""
        _ ->
          respond (Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Unsupported HTML form target")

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
  newSchFp <- liveSchemaFingerprint cfg
  mShell <- readInnerShell
  case mShell of
    Nothing -> do
      resources <- acquireResources cfg newSchFp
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
          newResources <- acquireResources cfg newSchFp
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
