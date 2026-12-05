{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeOperators #-}

module Application (
  withS3DriverEnabled,
  allStarterEntityDefs,
  starterExtensionList,
  starterRegistry,
  starterExtensions,
  starterAppMounts,
  acquireStarterAppEnv,
  buildStarterAppEnv,
  buildWaiApplication,
  buildWaiApplicationWithViews,
  mkStarterWaiApp,
  mkStarterWaiAppWithViews,
  mkStarterWaiAppFromConfig,
  starterDevHooks,
  devReload,
  devReloadJson,
  devTriggerGc,
  devShutdown,
  withDevApp,
  runTinker,
  runTinkerTx,
) where

import Config (
  StarterConfig (..),
  loadStarterConfig,
  resolveStarterAssetVersion,
  starterViteToViteConfig,
 )
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Database.Persist (EntityDef)
import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)
import Http.Controllers.Posts qualified as PostsController
import Laravel.Config (
  AppEnvMode (Production),
  CoreConfig (..),
  ServerConfig (..),
  computeConfigFingerprint,
  renderConfigErrors,
  renderRedactedSummary,
 )
import Laravel.Core.App (
  AppEnv (..),
  AppM,
  AppResources (..),
  RequestContext (..),
  WebM,
  acquireCoreResources,
  acquireExtensions,
  hoistAppMToHandler,
  hoistWebMToHandler,
  mkRequestContext,
 )
import Laravel.Core.Dev (
  DevHooks (..),
  ReloadOutcome,
 )
import Laravel.Core.Dev qualified as CoreDev
import Laravel.Core.Lifecycle (
  ResourceScope,
  withMaxRequestBody,
  withRequestTimeout,
 )
import Laravel.Data.Tx (TxM)
import Laravel.Extension (
  Extension (..),
  ExtensionError,
  ExtensionRegistry,
  MountedWai (..),
  composeExtensions,
 )
import Laravel.Inertia (InertiaRuntime (..))
import Laravel.Routing (
  RouteMeta (..),
  mountSubApp,
  mountWai,
  validateMountedPrefixes,
 )
import Laravel.Services (localDiskStorage, logCaptureMailer, logInfo, systemClock)
import Laravel.Views (
  ViteConfig (..),
  resolveViteRuntime,
  viteStaticAssetsMount,
 )
import Models.Accounts qualified as Accounts
import Models.Publishing qualified as Publishing
import Network.HTTP.Types (hContentType, status200)
import Network.Wai qualified as Wai
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiRouteInventory)
import Routes.Web (
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webRouteInventory,
 )
import Servant.API (Get, JSON, NamedRoutes, (:<|>) (..), (:>))
import Servant.Server (
  Context (..),
  Handler,
  ServerT,
  hoistServerWithContext,
  serveWithContext,
 )
import Servant.Server.Generic (AsServerT)
import Views.InertiaRoot (InertiaRootViewModel (..), renderInertiaRoot)

#ifdef WITH_S3_DRIVER
import Laravel.Config.Secret (mkSecret)
import Laravel.Driver.S3 (S3Config (..), s3Extension)
#endif

withS3DriverEnabled :: Bool
#ifdef WITH_S3_DRIVER
withS3DriverEnabled = True
#else
withS3DriverEnabled = False
#endif

allStarterEntityDefs :: [EntityDef]
allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs

starterExtensionList :: [Extension]
#ifdef WITH_S3_DRIVER
starterExtensionList =
  [ s3Extension
      S3Config
        { s3Endpoint = "http://127.0.0.1:9000"
        , s3Region = "us-east-1"
        , s3Bucket = "laravel-hs-dev"
        , s3AccessKey = mkSecret "minioadmin"
        , s3SecretKey = mkSecret "minioadmin"
        }
  ]
#else
starterExtensionList = []
#endif

starterRegistry :: Either [ExtensionError] ExtensionRegistry
starterRegistry = composeExtensions starterExtensionList

starterExtensions :: ExtensionRegistry
starterExtensions =
  case starterRegistry of
    Left errs -> error ("Invalid starter extension configuration: " <> show errs)
    Right reg -> reg

internalPingApp :: Wai.Application
internalPingApp req respond =
  respond $
    Wai.responseLBS
      status200
      [(hContentType, "application/json; charset=utf-8")]
      ( encode
          ( object
              [ "mount" .= ("internal-ping" :: Text)
              , "pathInfo" .= Wai.pathInfo req
              , "rawPathInfo" .= TE.decodeUtf8Lenient (Wai.rawPathInfo req)
              , "rawQueryString" .= TE.decodeUtf8Lenient (Wai.rawQueryString req)
              , "status" .= ("ok" :: Text)
              ]
          )
      )

starterAppMounts :: [MountedWai]
starterAppMounts =
  [ mountWai ["internal", "ping"] "internal-ping" internalPingApp
  , viteStaticAssetsMount "public/build"
  ]

type RootApi =
  ("healthz" :> Get '[JSON] Value)
    :<|> ("api" :> "health" :> Get '[JSON] Value)
    :<|> NamedRoutes WebRoutes
    :<|> NamedRoutes ApiRoutes

healthRoutesMeta :: [RouteMeta]
healthRoutesMeta =
  [ RouteMeta "GET" [Left "healthz"] [] ["healthz"] "api:json" Nothing Nothing Nothing
  , RouteMeta "GET" [Left "api", Left "health"] [] ["api", "health"] "api:json" Nothing Nothing Nothing
  ]

buildStarterAppEnv :: AppResources -> IO AppEnv
buildStarterAppEnv resources = do
  storage <- localDiskStorage "storage/app"
  let mailer = logCaptureMailer resources.logger
  pure
    AppEnv
      { config = resources.coreConfig
      , dbPool = resources.dbPool
      , clock = systemClock
      , logger = resources.logger
      , mailer = mailer
      , storage = storage
      , sessionStore = resources.sessionStore
      , shutdown = resources.shutdown
      , assetVersion = resources.assetVersion
      }

acquireStarterAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv
acquireStarterAppEnv scope cfg = do
  let viteCfg = starterViteToViteConfig cfg.vite
  viteRes <- resolveViteRuntime viteCfg
  mManifest <-
    case viteRes of
      Left err -> ioError (userError ("Failed to load Vite manifest: " <> show err))
      Right m -> pure m
  let resolvedAssetVer = resolveStarterAssetVersion cfg.explicitAssetVersion viteCfg mManifest
  resources <- acquireCoreResources scope cfg.core
  acquireExtensions starterExtensions cfg.core scope
  let resourcesWithVersion =
        AppResources
          { coreConfig = resources.coreConfig
          , configFingerprint = resources.configFingerprint
          , dbPool = resources.dbPool
          , sessionStore = resources.sessionStore
          , logger = resources.logger
          , shutdown = resources.shutdown
          , assetVersion = resolvedAssetVer
          }
  env <- buildStarterAppEnv resourcesWithVersion
  logInfo env.logger Nothing (renderRedactedSummary cfg.core)
  pure env

webRoutesServer ::
  PostsController.PostStore ->
  StarterViewRuntime ->
  WebRoutes (AsServerT WebM)
webRoutesServer postStore viewRt =
  WebRoutes
    { posts =
        PostsWebRoutes
          { index = PostsController.index postStore viewRt
          , create = PostsController.create
          , store = PostsController.store postStore
          , edit = PostsController.edit postStore
          , update = PostsController.update postStore
          , destroy = PostsController.destroy postStore
          }
    , htmlPosts =
        HtmlPostsWebRoutes
          { index = PostsController.htmlIndex postStore viewRt
          , create = PostsController.htmlCreate viewRt
          , store = PostsController.htmlStore postStore viewRt
          , edit = PostsController.htmlEdit postStore viewRt
          , update = PostsController.htmlUpdate postStore viewRt
          }
    }

apiRoutesServer :: PostsController.PostStore -> ApiRoutes (AsServerT AppM)
apiRoutesServer postStore =
  ApiRoutes
    { posts =
        PostsApiRoutes
          { show = PostsController.apiShow postStore
          , patch = PostsController.apiPatch postStore
          }
    }

buildWaiApplication ::
  AppEnv ->
  [Extension] ->
  [MountedWai] ->
  IO Wai.Application
buildWaiApplication env = buildWaiApplicationWithViews env defaultStarterViewRuntime

buildWaiApplicationWithViews ::
  AppEnv ->
  StarterViewRuntime ->
  [Extension] ->
  [MountedWai] ->
  IO Wai.Application
buildWaiApplicationWithViews env viewRt extensions appMounts = do
  let extMounts = concatMap (.extRoutes) extensions
      hasBuildMount = any (\m -> m.mountPrefix == ["build"]) (extMounts <> appMounts)
      viteMountList =
        if hasBuildMount
          then []
          else [viteStaticAssetsMount viewRt.viteConfig.viteBuildDir]
      allMounts = extMounts <> appMounts <> viteMountList
      servantRoutes = healthRoutesMeta <> webRouteInventory <> apiRouteInventory
  case validateMountedPrefixes allMounts servantRoutes of
    Left errs -> ioError (userError (T.unpack (T.unlines errs)))
    Right () -> pure ()
  postStore <- PostsController.newStarterPostStore
  let healthzHandler :: Handler Value
      healthzHandler = pure (object ["status" .= ("ok" :: Text), "app" .= env.config.appName])
      apiHealthHandler :: Handler Value
      apiHealthHandler = pure (object ["status" .= ("ok" :: Text)])
      renderShell pageVal mComp =
        renderInertiaRoot
          InertiaRootViewModel
            { pageTitle = env.config.appName
            , viteConfig = viewRt.viteConfig
            , viteManifest = viewRt.viteManifest
            , encodedPageJson = encode pageVal
            , companionHtml = mComp
            }
      primaryServantApp :: Wai.Application
      primaryServantApp req respond = do
        reqCtx <- mkRequestContext env req
        let runtime =
              InertiaRuntime
                { assetVersion = env.assetVersion
                , sessionHandle = reqCtx.sessionHandle
                , csrfToken = reqCtx.csrfToken
                , principal = reqCtx.principal
                , extraSharedProps = const (pure KM.empty)
                , secureCookies = env.config.appEnv == Production
                , htmlCompanionShell = const (pure Nothing)
                , renderRootShell = renderShell
                }
            ctx = runtime :. EmptyContext
            ctxProxy = Proxy :: Proxy '[InertiaRuntime]
            webServer :: ServerT (NamedRoutes WebRoutes) Handler
            webServer =
              hoistServerWithContext
                (Proxy @(NamedRoutes WebRoutes))
                ctxProxy
                (hoistWebMToHandler env reqCtx)
                (webRoutesServer postStore viewRt)
            apiServer :: ServerT (NamedRoutes ApiRoutes) Handler
            apiServer =
              hoistServerWithContext
                (Proxy @(NamedRoutes ApiRoutes))
                ctxProxy
                (hoistAppMToHandler env)
                (apiRoutesServer postStore)
            rootServer = healthzHandler :<|> apiHealthHandler :<|> webServer :<|> apiServer
        serveWithContext (Proxy @RootApi) ctx rootServer req respond
  pure
    $ withMaxRequestBody env.config.server.maxRequestBodyBytes
      . withRequestTimeout env.config.server.requestTimeout env.logger
    $ mountSubApp allMounts primaryServantApp

mkStarterWaiApp :: AppEnv -> IO Wai.Application
mkStarterWaiApp env = buildWaiApplication env starterExtensionList starterAppMounts

mkStarterWaiAppWithViews :: AppEnv -> StarterViewRuntime -> IO Wai.Application
mkStarterWaiAppWithViews env viewRt =
  let nonBuildMounts = filter (\m -> m.mountPrefix /= ["build"]) starterAppMounts
   in buildWaiApplicationWithViews env viewRt starterExtensionList nonBuildMounts

mkStarterWaiAppFromConfig :: AppEnv -> StarterConfig -> IO Wai.Application
mkStarterWaiAppFromConfig env cfg = do
  let viteCfg = starterViteToViteConfig cfg.vite
  viteRes <- resolveViteRuntime viteCfg
  mManifest <-
    case viteRes of
      Left err -> ioError (userError ("Failed to load Vite manifest: " <> show err))
      Right m -> pure m
  let viewRt =
        StarterViewRuntime
          { viteConfig = viteCfg
          , viteManifest = mManifest
          , devRuntimeTemplates = cfg.devRuntimeTemplates
          , runtimeEditTemplatePath = "resources/views/posts/edit-runtime.hamlet"
          , postsPerPage = cfg.postsPerPage
          }
  mkStarterWaiAppWithViews env viewRt

starterDevHooks :: DevHooks
starterDevHooks =
  DevHooks
    { devLoadCoreConfig = do
        res <- loadStarterConfig starterExtensions
        case res of
          Right starterCfg -> pure starterCfg.core
          Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    , devConfigFingerprint = computeConfigFingerprint
    , devEntityDefs = allStarterEntityDefs
    , devAcquireResources = \scope coreCfg -> do
        resources <- acquireCoreResources scope coreCfg
        acquireExtensions starterExtensions coreCfg scope
        pure resources
    , devBuildAppEnv = buildStarterAppEnv
    , devBuildWaiApp = \env -> do
        res <- loadStarterConfig starterExtensions
        case res of
          Right starterCfg -> mkStarterWaiAppFromConfig env starterCfg
          Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    , devDrainTimeoutUs = 5_000_000
    }

devReload :: IO ReloadOutcome
devReload = CoreDev.devReload starterDevHooks

devReloadJson :: IO ()
devReloadJson = CoreDev.devReloadJson starterDevHooks

devTriggerGc :: IO Word64
devTriggerGc = CoreDev.devTriggerGc

devShutdown :: IO ()
devShutdown = CoreDev.devShutdown

withDevApp :: (AppEnv -> IO a) -> IO a
withDevApp = CoreDev.withDevApp starterDevHooks

runTinker :: AppM a -> IO a
runTinker = CoreDev.runTinker starterDevHooks

runTinkerTx :: TxM a -> IO a
runTinkerTx = CoreDev.runTinkerTx starterDevHooks
