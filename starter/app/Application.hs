{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeOperators #-}

module Application (
  withS3DriverEnabled,
  withSmtpDriverEnabled,
  withRedisDriverEnabled,
  withOAuthDriverEnabled,
  allStarterEntityDefs,
  starterExtensionList,
  starterRegistry,
  starterExtensions,
  starterJobRegistry,
  starterRateLimitRules,
  starterAppMounts,
  healthRoutesMeta,
  starterErrorPageRenderer,
  uploadAttachmentBodyOverride,
  starterBodyLimitOverrides,
  starterPrincipalLoader,
  deleteAccountAndRevokeSessions,
  acquireStarterAppEnv,
  acquireStarterAppEnvOrExit,
  acquireStarterAppEnvWithProbesOrExit,
  acquireStarterAppEnvWithSource,
  acquireStarterWorkerAppEnv,
  acquireStarterWorkerAppEnvOrExit,
  acquireStarterWorkerAppEnvWithSource,
  buildStarterAppEnv,
  buildStarterAppEnvWithStorage,
  buildWaiApplication,
  buildWaiApplicationWithViews,
  buildWaiApplicationWithSharedProps,
  buildWaiApplicationWithReadinessProbes,
  buildWaiApplicationWithSsr,
  defaultStarterChannelRegistry,
  mkStarterWaiApp,
  mkStarterWaiAppWithViews,
  mkStarterWaiAppWithSsr,
  mkStarterWaiAppFromConfig,
  mkStarterWaiAppFromConfigWithProbes,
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
  StorageConfig (..),
  StorageDriverMode (..),
  compiledWithOAuthDriver,
  compiledWithRedisDriver,
  compiledWithS3Driver,
  compiledWithSmtpDriver,
  decodeStarterConfig,
  defaultStorageConfig,
  loadStarterConfig,
  resolveStarterAssetVersion,
  starterViteToViteConfig,
  storageConfigToUploadPolicy,
 )
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Object, Value, encode, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Pool (Pool)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import Database.Persist (EntityDef)
import Database.Persist.Sql (SqlBackend, fromSqlKey)
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Policy (
  Access,
  AccessContext (..),
  PolicyError (..),
  RouteAccessLevel (..),
  RouteAccessValue,
  assertAllRoutesDeclareAccess,
 )
import Haskavel.Broadcast (
  Channel (..),
  ChannelRegistry,
  emptyChannelRegistry,
  registerPrivateChannel,
  registerPublicChannel,
 )
import Haskavel.Cache (CacheStore)
import Haskavel.Config (
  AppEnvMode (Production),
  AuthConfig (..),
  CacheConfig (..),
  CacheDriverMode (..),
  ConfigSource,
  CoreConfig (..),
  MailConfig (..),
  MailDriverMode (..),
  ObservabilityConfig (..),
  RateLimitConfig (..),
  RateLimitDriverMode (..),
  ServerConfig (..),
  SessionDriver (..),
  computeConfigFingerprint,
  loadConfigSource,
  renderConfigErrors,
  renderRedactedSummary,
 )
import Haskavel.Core.App (
  AppEnv (..),
  AppM,
  AppResources (..),
  PrincipalLoader,
  RequestContext (..),
  WebM,
  acquireCoreResources,
  acquireExtensions,
  hoistWebMToHandler,
  mkLazyRequestContext,
 )
import Haskavel.Core.Dev (
  DevHooks (..),
  ReloadOutcome,
 )
import Haskavel.Core.Dev qualified as CoreDev
import Haskavel.Core.Lifecycle (
  ResourceScope,
  newResourceScope,
  raceWithDeadline,
  withRequestTimeoutExcept,
 )
import Haskavel.Data.Tx (TxM, runTxPool)
import Haskavel.Extension (
  Extension (..),
  ExtensionError,
  ExtensionRegistry,
  MountedWai (..),
  composeExtensions,
 )
import Haskavel.Inertia (
  InertiaRuntime (..),
  InertiaShellRuntime (..),
  RootShellContext,
  SsrError (..),
  SsrRenderer,
  defaultRootShellContext,
  hXInertia,
  headTitle,
  isInertiaRequest,
  renderInertiaErrorWithShell,
 )
import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerJob, registerMailSendJob)
import Haskavel.Mail (devMailPreviewMount, mailerFromConfig)
import Haskavel.Observability (
  ErrorPageRenderer (..),
  ErrorReferenceId (..),
  RequestObservabilityRuntime (..),
  checkDatabaseReadiness,
  healthzResponse,
  readyzWaiAppWithProbes,
  withRequestObservabilityMiddleware,
 )
import Haskavel.RateLimit (
  RateLimitRule,
  RateLimiter,
  defaultApiRateLimitRule,
  defaultWebRateLimitRule,
  isBroadcastStreamRequest,
  principalOrIpRateLimitKey,
  withRateLimitMiddlewareWithPolicy,
 )
import Haskavel.Routing (
  RouteMeta (..),
  mountSubApp,
  mountWai,
  validateMountedPrefixes,
 )
import Haskavel.Services (
  Clock (..),
  LogLevel (..),
  Logger,
  Mailer,
  Storage,
  localDiskStorage,
  logInfo,
  logWithLevel,
  systemClock,
 )
import Haskavel.Storage.Upload (UploadPolicy (..))
import Haskavel.Views (
  ViteConfig (..),
  hHxRedirect,
  resolveViteRuntime,
  viteStaticAssetsMount,
 )
import Haskavel.Web.Security (
  BodyLimitOverride (..),
  BrowserSecurityConfig (..),
  SecretAuditConfig (..),
  defaultBrowserSecurityConfig,
  defaultSecretAuditConfig,
  effectiveSecureCookies,
  isRequestSessionAuthenticated,
  parseTrustedProxyCidrs,
  withBrowserCsrfAndBodyLimits,
  withSecurityHeaders,
 )
import Haskavel.Web.Session (
  SessionId (..),
  SessionStore (..),
  putFlashNotice,
  putIntendedUrl,
  sessionSetCookieHeadersFromHandle,
  withRequestSessionMemoization,
 )
import Http.Controllers.Attachments qualified as AttachmentsController
import Http.Controllers.Auth qualified as AuthController
import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)
import Http.Controllers.Posts qualified as PostsController
import InertiaSsrClient (
  InertiaSsrConfig (..),
  newHttpSsrRenderer,
  parseInertiaSsrConfigForMode,
 )
import Jobs.NotifyPostPublished (notifyPostPublishedJob)
import Models.Accounts qualified as Accounts
import Models.Attachments qualified as Attachments
import Models.Publishing qualified as Publishing
import Network.HTTP.Types (
  hContentType,
  hLocation,
  methodGet,
  methodHead,
  methodPost,
  mkStatus,
  status200,
  status403,
  statusCode,
  statusMessage,
 )
import Network.Wai qualified as Wai
import Routes.Api (ApiRoutes (..), AuthApiRoutes (..), PostsApiRoutes (..), apiRouteInventory)
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
  webRouteInventory,
 )
import Schedule.Tasks (dailyDigestJob)
import Servant.API (Get, JSON, NamedRoutes, (:<|>) (..), (:>))
import Servant.Server (
  Context (..),
  Handler,
  ServerError (..),
  ServerT,
  err303,
  err401,
  err403,
  hoistServerWithContext,
  serveWithContext,
 )
import Servant.Server.Generic (AsServerT)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Views.InertiaRoot (InertiaRootViewModel (..), renderInertiaRoot)
import Views.Posts (
  StatusErrorViewModel (..),
  renderStatusErrorFragment,
  renderStatusErrorPage,
 )

#ifdef WITH_S3_DRIVER
import Haskavel.Driver.S3 (newS3Storage, parseS3ConfigForMode, s3Extension)
#endif
#ifdef WITH_SMTP_DRIVER
import Haskavel.Driver.Smtp (newSmtpMailer, parseSmtpConfigForMode, smtpExtension)
#endif
#ifdef WITH_REDIS_DRIVER
import Data.Text.IO qualified as TIO
import Haskavel.Driver.Redis (
  RedisConfig (..),
  RedisDriverError (..),
  RedisErrorKind (..),
  acquireRedisConn,
  checkRedisReadiness,
  parseRedisConfigForMode,
  redisCacheStoreWithObs,
  redisExtension,
  redisRateLimiter,
  redisSessionStore,
 )
import Haskavel.Web.Session (SessionConfig (..))
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (hFlush, stderr)
#endif
#ifdef WITH_OAUTH_DRIVER
import Haskavel.OAuth (
  OAuthConfig (..),
  defaultOAuthRuntime,
  oauthExtension,
  oauthWaiMount,
  parseOAuthConfigForMode,
 )
#endif

withS3DriverEnabled :: Bool
withS3DriverEnabled = compiledWithS3Driver

withSmtpDriverEnabled :: Bool
withSmtpDriverEnabled = compiledWithSmtpDriver

withRedisDriverEnabled :: Bool
withRedisDriverEnabled = compiledWithRedisDriver

withOAuthDriverEnabled :: Bool
withOAuthDriverEnabled = compiledWithOAuthDriver

allStarterEntityDefs :: [EntityDef]
allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs

s3ExtensionEntries :: [Extension]
#ifdef WITH_S3_DRIVER
s3ExtensionEntries = [s3Extension]
#else
s3ExtensionEntries = []
#endif

smtpExtensionEntries :: [Extension]
#ifdef WITH_SMTP_DRIVER
smtpExtensionEntries = [smtpExtension]
#else
smtpExtensionEntries = []
#endif

redisExtensionEntries :: [Extension]
#ifdef WITH_REDIS_DRIVER
redisExtensionEntries = [redisExtension]
#else
redisExtensionEntries = []
#endif

oauthExtensionEntries :: [Extension]
#ifdef WITH_OAUTH_DRIVER
oauthExtensionEntries = [oauthExtension]
#else
oauthExtensionEntries = []
#endif

starterExtensionList :: [Extension]
starterExtensionList = s3ExtensionEntries <> smtpExtensionEntries <> redisExtensionEntries <> oauthExtensionEntries

starterRegistry :: Either [ExtensionError] ExtensionRegistry
starterRegistry = composeExtensions starterExtensionList

starterExtensions :: ExtensionRegistry
starterExtensions =
  case starterRegistry of
    Left errs -> error ("Invalid starter extension configuration: " <> show errs)
    Right reg -> reg

starterJobRegistry :: JobRegistry
starterJobRegistry =
  case registerMailSendJob emptyJobRegistry
    >>= registerJob notifyPostPublishedJob
    >>= registerJob dailyDigestJob of
    Left err -> error ("Invalid starter job registry: " <> show err)
    Right reg -> reg

starterRateLimitRules :: RateLimitConfig -> (Wai.Request -> IO Text) -> [RateLimitRule]
starterRateLimitRules rlCfg keyFn =
  [ defaultApiRateLimitRule rlCfg keyFn
  , defaultWebRateLimitRule rlCfg keyFn
  ]

starterPrincipalLoader :: Maybe (Pool SqlBackend) -> PrincipalLoader
starterPrincipalLoader mPool acctId =
  case mPool of
    Nothing -> pure Nothing
    Just pool -> do
      res <- runTxPool pool (Right @() <$> Accounts.loadPrincipalByAccountIdTx acctId)
      pure (either (\() -> Nothing) id res)

combinePrincipalLoader :: AppEnv -> AppEnv
combinePrincipalLoader env =
  case env.dbPool of
    Nothing -> env
    Just _ ->
      let existing = env.principalLoader
          dbLoader = starterPrincipalLoader env.dbPool
       in env
            { principalLoader = \acctId -> do
                mFound <- existing acctId
                case mFound of
                  Just p -> pure (Just p)
                  Nothing -> dbLoader acctId
            }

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

starterAppMountsForEnv :: AppEnv -> [MountedWai]
starterAppMountsForEnv env =
  starterAppMounts
    <> maybeToList (devMailPreviewMount env.config.appEnv env.config.mail.mailCaptureDir)

uploadAttachmentBodyOverride :: BodyLimitOverride
uploadAttachmentBodyOverride =
  mkUploadAttachmentBodyOverride defaultStorageConfig.maxRequestBytes

mkUploadAttachmentBodyOverride :: Int64 -> BodyLimitOverride
mkUploadAttachmentBodyOverride maxReqBytes =
  BodyLimitOverride
    { bloMethod = methodPost
    , bloPathMatcher = \segs ->
        case segs of
          ["posts", _postId, "attachments"] -> True
          ["html", "posts", _postId, "attachments"] -> True
          _ -> False
    , bloMaxBytes = maxReqBytes
    , bloLabel = "posts.attachments.upload"
    }

starterBodyLimitOverrides :: Int64 -> [BodyLimitOverride]
starterBodyLimitOverrides maxReqBytes = [mkUploadAttachmentBodyOverride maxReqBytes]

type RootApi =
  (Access 'PublicAccess :> "healthz" :> Get '[JSON] Value)
    :<|> (Access 'PublicAccess :> "readyz" :> Get '[JSON] Value)
    :<|> (Access 'PublicAccess :> "api" :> "health" :> Get '[JSON] Value)
    :<|> NamedRoutes WebRoutes
    :<|> NamedRoutes ApiRoutes

healthRoutesMeta :: [RouteMeta]
healthRoutesMeta =
  [ RouteMeta "GET" [Left "healthz"] [] ["healthz"] "api:json" "public" Nothing Nothing Nothing
  , RouteMeta "GET" [Left "readyz"] [] ["readyz"] "api:json" "public" Nothing Nothing Nothing
  , RouteMeta
      "GET"
      [Left "api", Left "health"]
      []
      ["api", "health"]
      "api:json"
      "public"
      Nothing
      Nothing
      Nothing
  ]

starterErrorPageRenderer :: StarterViewRuntime -> ErrorPageRenderer
starterErrorPageRenderer viewRt =
  ErrorPageRenderer
    { renderHtml500 = \errRef _reqId mDebug ->
        renderHtml $
          renderStatusErrorPage
            StatusErrorViewModel
              { statusCodeNum = 500
              , heading = "500 Internal Server Error"
              , message = "An unexpected error occurred while processing your request."
              , errorReference = Just errRef.unErrorReferenceId
              , debugDetail = mDebug
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
    }

buildStarterAppEnv :: AppResources -> IO AppEnv
buildStarterAppEnv = buildStarterAppEnvWithStorage defaultStorageConfig

buildStarterAppEnvWithStorage :: StorageConfig -> AppResources -> IO AppEnv
buildStarterAppEnvWithStorage storageCfg resources = do
  storage <- localDiskStorage storageCfg.localRoot
  mailer <- mailerFromConfig resources.coreConfig.mail systemClock resources.logger
  pure
    AppEnv
      { config = resources.coreConfig
      , dbPool = resources.dbPool
      , clock = systemClock
      , logger = resources.logger
      , mailer = mailer
      , storage = storage
      , sessionStore = resources.sessionStore
      , passwordHasher = resources.passwordHasher
      , loginThrottle = resources.loginThrottle
      , cache = resources.cache
      , rateLimiter = resources.rateLimiter
      , tracer = resources.tracer
      , metrics = resources.metrics
      , principalLoader = starterPrincipalLoader resources.dbPool
      , shutdown = resources.shutdown
      , assetVersion = resources.assetVersion
      }

resolveS3StorageFromEnv :: ResourceScope -> AppEnvMode -> ConfigSource -> IO Storage
#ifdef WITH_S3_DRIVER
resolveS3StorageFromEnv scope mode src =
  case parseS3ConfigForMode mode src of
    Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    Right s3Cfg -> newS3Storage scope s3Cfg
#else
resolveS3StorageFromEnv _scope _mode _src =
  ioError
    ( userError
        "STORAGE_DRIVER=s3 requires a binary compiled with haskavel-driver-s3 (build with --project-file=cabal.project.drivers and +with-s3)"
    )
#endif

resolveSmtpMailerFromEnv :: ResourceScope -> AppEnvMode -> ConfigSource -> Logger -> IO Mailer
#ifdef WITH_SMTP_DRIVER
resolveSmtpMailerFromEnv scope mode src logger =
  case parseSmtpConfigForMode mode src of
    Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    Right smtpCfg -> newSmtpMailer scope mode logger smtpCfg
#else
resolveSmtpMailerFromEnv _scope _mode _src _logger =
  ioError
    ( userError
        "MAIL_DRIVER=smtp requires a binary compiled with haskavel-driver-smtp (build with --project-file=cabal.project.drivers and +with-smtp)"
    )
#endif

resolveStarterStorage ::
  ResourceScope -> AppEnvMode -> ConfigSource -> StorageConfig -> IO Storage
resolveStarterStorage scope mode src storageCfg =
  case storageCfg.storageDriver of
    StorageDriverLocal -> localDiskStorage storageCfg.localRoot
    StorageDriverS3 -> resolveS3StorageFromEnv scope mode src

resolveStarterMailer ::
  ResourceScope -> AppEnvMode -> ConfigSource -> MailConfig -> Logger -> IO Mailer
resolveStarterMailer scope mode src mailCfg logger =
  case mailCfg.mailDriver of
    MailExternal "smtp" -> resolveSmtpMailerFromEnv scope mode src logger
    _ -> mailerFromConfig mailCfg systemClock logger

needsRedisDriver :: CoreConfig -> Bool
needsRedisDriver coreCfg =
  coreCfg.cache.cacheDriver == CacheDriverExternal "redis"
    || coreCfg.auth.sessionDriver == SessionDriverExternal "redis"
    || coreCfg.rateLimit.rateLimitDriver == RateLimitDriverExternal "redis"

#ifdef WITH_REDIS_DRIVER
redisReadinessRequired :: CoreConfig -> Bool
redisReadinessRequired coreCfg =
  coreCfg.auth.sessionDriver == SessionDriverExternal "redis"
    || ( coreCfg.rateLimit.rateLimitDriver == RateLimitDriverExternal "redis"
           && coreCfg.rateLimit.rateLimitFailClosed
       )
#endif

resolveStarterRedisStores ::
  ResourceScope ->
  ConfigSource ->
  AppResources ->
  IO (CacheStore, SessionStore, RateLimiter, [(Text, IO (Either Text Double))])
#ifdef WITH_REDIS_DRIVER
resolveStarterRedisStores scope src resources
  | not (needsRedisDriver resources.coreConfig) =
      pure (resources.cache, resources.sessionStore, resources.rateLimiter, [])
  | otherwise = do
      let coreCfg = resources.coreConfig
      redisCfg <-
        case parseRedisConfigForMode coreCfg.appEnv src of
          Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
          Right cfg -> pure cfg
      redisConn <- acquireRedisConn scope redisCfg
      let prefix = redisCfg.redisKeyPrefix
          sessCfg =
            SessionConfig
              { idleTimeout = coreCfg.auth.sessionIdleTimeout
              , absoluteLifetime = coreCfg.auth.sessionAbsoluteLifetime
              , touchInterval = coreCfg.auth.sessionTouchInterval
              , secureCookies = coreCfg.appEnv == Production
              }
          cacheStore =
            case coreCfg.cache.cacheDriver of
              CacheDriverExternal "redis" ->
                redisCacheStoreWithObs redisConn prefix resources.logger resources.metrics
              _ -> resources.cache
          sessStore =
            case coreCfg.auth.sessionDriver of
              SessionDriverExternal "redis" ->
                redisSessionStore redisConn prefix systemClock sessCfg
              _ -> resources.sessionStore
          rlStore =
            case coreCfg.rateLimit.rateLimitDriver of
              RateLimitDriverExternal "redis" ->
                redisRateLimiter redisConn prefix
              _ -> resources.rateLimiter
          timeoutDiff :: NominalDiffTime
          timeoutDiff = fromIntegral (max 1 coreCfg.observability.obsReadinessTimeoutMs) / 1000
          extraProbes =
            [ ("redis", checkRedisReadiness systemClock timeoutDiff redisConn)
            | redisReadinessRequired coreCfg
            ]
      pure (cacheStore, sessStore, rlStore, extraProbes)
#else
resolveStarterRedisStores _scope _src resources
  | not (needsRedisDriver resources.coreConfig) =
      pure (resources.cache, resources.sessionStore, resources.rateLimiter, [])
  | otherwise =
      ioError
        ( userError
            "Redis driver requires a binary compiled with haskavel-driver-redis (build with --project-file=cabal.project.drivers and +with-redis)"
        )
#endif

{- | Deletes an account in SQL and explicitly revokes all of its active sessions
across the configured 'SessionStore' (including Redis/Valkey, which does not
inherit SQL ON DELETE CASCADE).
-}
deleteAccountAndRevokeSessions :: AppEnv -> Accounts.AccountRecordId -> IO (Either Text Int64)
deleteAccountAndRevokeSessions env acctId =
  case env.dbPool of
    Nothing -> pure (Left "Database pool is unavailable")
    Just pool -> do
      txRes <-
        runTxPool pool $ do
          deleted <- Accounts.deleteAccountTx acctId
          pure (if deleted then Right () else Left ("Account not found" :: Text))
      case txRes of
        Left errMsg -> pure (Left errMsg)
        Right () -> do
          revoked <- env.sessionStore.revokeAccountSessions (fromSqlKey acctId) Nothing
          pure (Right revoked)

buildStarterAppEnvWithSourceAndProbes ::
  ResourceScope ->
  ConfigSource ->
  StorageConfig ->
  AppResources ->
  IO (AppEnv, [(Text, IO (Either Text Double))])
buildStarterAppEnvWithSourceAndProbes scope src storageCfg resources = do
  storage <- resolveStarterStorage scope resources.coreConfig.appEnv src storageCfg
  mailer <-
    resolveStarterMailer
      scope
      resources.coreConfig.appEnv
      src
      resources.coreConfig.mail
      resources.logger
  (cacheStore, sessStore, rlStore, extraProbes) <- resolveStarterRedisStores scope src resources
  pure
    ( AppEnv
        { config = resources.coreConfig
        , dbPool = resources.dbPool
        , clock = systemClock
        , logger = resources.logger
        , mailer = mailer
        , storage = storage
        , sessionStore = sessStore
        , passwordHasher = resources.passwordHasher
        , loginThrottle = resources.loginThrottle
        , cache = cacheStore
        , rateLimiter = rlStore
        , tracer = resources.tracer
        , metrics = resources.metrics
        , principalLoader = starterPrincipalLoader resources.dbPool
        , shutdown = resources.shutdown
        , assetVersion = resources.assetVersion
        }
    , extraProbes
    )

buildStarterAppEnvWithSource ::
  ResourceScope -> ConfigSource -> StorageConfig -> AppResources -> IO AppEnv
buildStarterAppEnvWithSource scope src storageCfg resources =
  fst <$> buildStarterAppEnvWithSourceAndProbes scope src storageCfg resources

acquireStarterAppEnvWithSourceAndProbes ::
  ResourceScope ->
  ConfigSource ->
  StarterConfig ->
  IO (AppEnv, [(Text, IO (Either Text Double))])
acquireStarterAppEnvWithSourceAndProbes scope src cfg = do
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
          , passwordHasher = resources.passwordHasher
          , loginThrottle = resources.loginThrottle
          , cache = resources.cache
          , rateLimiter = resources.rateLimiter
          , tracer = resources.tracer
          , metrics = resources.metrics
          , logger = resources.logger
          , shutdown = resources.shutdown
          , assetVersion = resolvedAssetVer
          }
  (env, probes) <- buildStarterAppEnvWithSourceAndProbes scope src cfg.storage resourcesWithVersion
  logInfo env.logger Nothing (renderRedactedSummary cfg.core)
  pure (env, probes)

acquireStarterAppEnvWithSource :: ResourceScope -> ConfigSource -> StarterConfig -> IO AppEnv
acquireStarterAppEnvWithSource scope src cfg =
  fst <$> acquireStarterAppEnvWithSourceAndProbes scope src cfg

acquireStarterAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv
acquireStarterAppEnv scope cfg = do
  srcRes <- loadConfigSource Nothing
  case srcRes of
    Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    Right src -> acquireStarterAppEnvWithSource scope src cfg

{- | Acquires 'AppEnv' and any driver readiness probes (such as Redis @PING@),
exiting cleanly with status @2@ on fatal startup topology violations (such as
Redis Cluster mode in v1).
-}
acquireStarterAppEnvWithProbesOrExit ::
  ResourceScope -> StarterConfig -> IO (AppEnv, [(Text, IO (Either Text Double))])
#ifdef WITH_REDIS_DRIVER
acquireStarterAppEnvWithProbesOrExit scope cfg = do
  srcRes <- loadConfigSource Nothing
  src <- either (ioError . userError . T.unpack . renderConfigErrors) pure srcRes
  res <- try @RedisDriverError (acquireStarterAppEnvWithSourceAndProbes scope src cfg)
  case res of
    Right out -> pure out
    Left drvErr
      | drvErr.redisErrKind == RedisClusterUnsupported -> do
          TIO.hPutStrLn stderr drvErr.redisErrMessage
          hFlush stderr
          exitWith (ExitFailure 2)
      | otherwise -> throwIO drvErr
#else
acquireStarterAppEnvWithProbesOrExit scope cfg = do
  env <- acquireStarterAppEnv scope cfg
  pure (env, [])
#endif

acquireStarterAppEnvOrExit :: ResourceScope -> StarterConfig -> IO AppEnv
acquireStarterAppEnvOrExit scope cfg =
  fst <$> acquireStarterAppEnvWithProbesOrExit scope cfg

{- | Acquires AppEnv for background queue workers and CLI operations without
requiring built Vite frontend assets on disk.
-}
acquireStarterWorkerAppEnvWithSource :: ResourceScope -> ConfigSource -> StarterConfig -> IO AppEnv
acquireStarterWorkerAppEnvWithSource scope src cfg = do
  resources <- acquireCoreResources scope cfg.core
  acquireExtensions starterExtensions cfg.core scope
  buildStarterAppEnvWithSource scope src cfg.storage resources

acquireStarterWorkerAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv
acquireStarterWorkerAppEnv scope cfg = do
  srcRes <- loadConfigSource Nothing
  case srcRes of
    Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    Right src -> acquireStarterWorkerAppEnvWithSource scope src cfg

acquireStarterWorkerAppEnvOrExit :: ResourceScope -> StarterConfig -> IO AppEnv
#ifdef WITH_REDIS_DRIVER
acquireStarterWorkerAppEnvOrExit scope cfg = do
  res <- try @RedisDriverError (acquireStarterWorkerAppEnv scope cfg)
  case res of
    Right env -> pure env
    Left drvErr
      | drvErr.redisErrKind == RedisClusterUnsupported -> do
          TIO.hPutStrLn stderr drvErr.redisErrMessage
          hFlush stderr
          exitWith (ExitFailure 2)
      | otherwise -> throwIO drvErr
#else
acquireStarterWorkerAppEnvOrExit = acquireStarterWorkerAppEnv
#endif

webRoutesServer ::
  PostsController.PostStore ->
  StarterViewRuntime ->
  WebRoutes (AsServerT WebM)
webRoutesServer postStore viewRt =
  WebRoutes
    { auth =
        AuthWebRoutes
          { loginPage = AuthController.showLogin
          , loginSubmit = AuthController.submitLogin
          , registerPage = AuthController.showRegister
          , registerSubmit = AuthController.submitRegister
          , logout = AuthController.submitLogout
          , verifyNotice = AuthController.showVerifyEmail
          , verifyConsume = AuthController.consumeVerifyEmail
          , verifyResend = AuthController.resendVerifyEmail
          , forgotPage = AuthController.showForgotPassword
          , forgotSubmit = AuthController.submitForgotPassword
          , resetPage = AuthController.showResetPassword
          , resetSubmit = AuthController.submitResetPassword
          }
    , posts =
        PostsWebRoutes
          { index = PostsController.index postStore viewRt
          , create = PostsController.create
          , store = PostsController.store postStore
          , edit = PostsController.edit postStore viewRt
          , update = PostsController.update postStore
          , publish = PostsController.publish postStore
          , destroy = PostsController.destroy postStore
          , attachmentsStore = AttachmentsController.store viewRt.uploadPolicy
          , attachmentsDownload = AttachmentsController.download
          , attachmentsDestroy = AttachmentsController.destroy
          }
    , htmlAuth =
        HtmlAuthRoutes
          { loginPage = AuthController.htmlShowLogin viewRt
          , loginSubmit = AuthController.htmlSubmitLogin viewRt
          , registerPage = AuthController.htmlShowRegister viewRt
          , registerSubmit = AuthController.htmlSubmitRegister viewRt
          , logout = AuthController.htmlSubmitLogout
          , verifyNotice = AuthController.htmlShowVerifyEmail viewRt
          , verifyConsume = AuthController.htmlConsumeVerifyEmail
          , verifyResend = AuthController.htmlResendVerifyEmail
          , forgotPage = AuthController.htmlShowForgotPassword viewRt
          , forgotSubmit = AuthController.htmlSubmitForgotPassword viewRt
          , resetPage = AuthController.htmlShowResetPassword viewRt
          , resetSubmit = AuthController.htmlSubmitResetPassword viewRt
          }
    , htmlPosts =
        HtmlPostsWebRoutes
          { index = PostsController.htmlIndex postStore viewRt
          , create = PostsController.htmlCreate viewRt
          , store = PostsController.htmlStore postStore viewRt
          , edit = PostsController.htmlEdit postStore viewRt
          , update = PostsController.htmlUpdate postStore viewRt
          , publish = PostsController.htmlPublish postStore viewRt
          , attachmentsStore = AttachmentsController.htmlStore viewRt viewRt.uploadPolicy
          , attachmentsDestroy = AttachmentsController.htmlDestroy viewRt viewRt.uploadPolicy
          }
    }

apiRoutesServer :: PostsController.PostStore -> ApiRoutes (AsServerT WebM)
apiRoutesServer postStore =
  ApiRoutes
    { auth =
        AuthApiRoutes
          { me = AuthController.apiMe
          , login = AuthController.apiLogin
          }
    , posts =
        PostsApiRoutes
          { show = PostsController.apiShow postStore
          , patch = PostsController.apiPatch postStore
          , publish = PostsController.apiPublish postStore
          , destroy = PostsController.apiDestroy postStore
          }
    }

waiResponseToServerError :: Wai.Response -> IO ServerError
waiResponseToServerError resp = do
  let (st, hdrs, withBody) = Wai.responseToStream resp
  bodyBuilderRef <- newIORef mempty
  withBody $ \streamingBody ->
    streamingBody
      (\chunk -> modifyIORef' bodyBuilderRef (<> chunk))
      (pure ())
  bodyLbs <- Builder.toLazyByteString <$> readIORef bodyBuilderRef
  pure
    ServerError
      { errHTTPCode = statusCode st
      , errReasonPhrase = T.unpack (TE.decodeUtf8Lenient (statusMessage st))
      , errBody = bodyLbs
      , errHeaders = hdrs
      }

renderAccessPolicyError ::
  StarterViewRuntime ->
  InertiaRuntime ->
  InertiaShellRuntime ->
  RequestContext ->
  Bool ->
  Wai.Request ->
  RouteAccessValue ->
  PolicyError ->
  IO ServerError
renderAccessPolicyError viewRt runtime shellRuntime reqCtx secureFlag _servReq _levelVal policyErr =
  let req = reqCtx.rawRequest
   in case Wai.pathInfo req of
        ("api" : _) ->
          case policyErr of
            PolicyUnauthenticated _ ->
              pure
                err401
                  { errBody = encode (object ["error" .= ("Authentication required." :: Text)])
                  , errHeaders = [(hContentType, "application/json; charset=utf-8")]
                  }
            PolicyForbidden _ publicReason ->
              pure
                err403
                  { errBody = encode (object ["error" .= publicReason])
                  , errHeaders = [(hContentType, "application/json; charset=utf-8")]
                  }
        segs ->
          let isHtml = case segs of ("html" : _) -> True; _ -> False
              loginPath = if isHtml then webLinks.htmlAuth.loginPage else webLinks.auth.loginPage
              postsPath =
                if isHtml
                  then webLinks.htmlPosts.index Nothing Nothing
                  else webLinks.posts.index Nothing Nothing
              verifyPath = if isHtml then webLinks.htmlAuth.verifyNotice else webLinks.auth.verifyNotice
              redirectWith loc = do
                cookieHdrs <- sessionSetCookieHeadersFromHandle secureFlag reqCtx.sessionHandle
                if isHtml && reqCtx.isHtmxRequest
                  then
                    pure
                      ServerError
                        { errHTTPCode = 200
                        , errReasonPhrase = "OK"
                        , errBody = ""
                        , errHeaders =
                            (hContentType, "text/html; charset=utf-8")
                              : (hHxRedirect, TE.encodeUtf8 loc)
                              : cookieHdrs
                        }
                  else
                    pure
                      err303
                        { errBody = ""
                        , errHeaders = (hLocation, TE.encodeUtf8 loc) : cookieHdrs
                        }
           in case policyErr of
                PolicyUnauthenticated _ -> do
                  let m = Wai.requestMethod req
                  if m == methodGet || m == methodHead
                    then
                      putIntendedUrl
                        reqCtx.sessionHandle
                        (TE.decodeUtf8Lenient (Wai.rawPathInfo req <> Wai.rawQueryString req))
                    else pure ()
                  putFlashNotice reqCtx.sessionHandle "Please sign in to continue."
                  redirectWith loginPath
                PolicyForbidden "route.guest" _ ->
                  redirectWith postsPath
                PolicyForbidden "route.verified" _ -> do
                  putFlashNotice reqCtx.sessionHandle "Please verify your email address to continue."
                  redirectWith verifyPath
                PolicyForbidden _ publicReason ->
                  if isHtml
                    then do
                      cookieHdrs <- sessionSetCookieHeadersFromHandle secureFlag reqCtx.sessionHandle
                      let vm =
                            StatusErrorViewModel
                              { statusCodeNum = 403
                              , heading = "403 Forbidden"
                              , message = publicReason
                              , errorReference = Nothing
                              , debugDetail = Nothing
                              , viteConfig = viewRt.viteConfig
                              , viteManifest = viewRt.viteManifest
                              }
                          htmlDoc =
                            if reqCtx.isHtmxRequest
                              then renderStatusErrorFragment vm
                              else renderStatusErrorPage vm
                      pure
                        err403
                          { errBody = renderHtml htmlDoc
                          , errHeaders = (hContentType, "text/html; charset=utf-8") : cookieHdrs
                          }
                    else do
                      inertiaResp <- renderInertiaErrorWithShell runtime (Just shellRuntime) req status403 publicReason
                      waiResponseToServerError inertiaResp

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
buildWaiApplicationWithViews env viewRt =
  buildWaiApplicationWithSharedProps env viewRt (const (pure KM.empty))

buildWaiApplicationWithSharedProps ::
  AppEnv ->
  StarterViewRuntime ->
  (Wai.Request -> IO Object) ->
  [Extension] ->
  [MountedWai] ->
  IO Wai.Application
buildWaiApplicationWithSharedProps rawEnv viewRt extraPropsFn extensions appMounts =
  buildWaiApplicationWithReadinessProbes rawEnv viewRt extraPropsFn [] extensions appMounts

buildWaiApplicationWithReadinessProbes ::
  AppEnv ->
  StarterViewRuntime ->
  (Wai.Request -> IO Object) ->
  [(Text, IO (Either Text Double))] ->
  [Extension] ->
  [MountedWai] ->
  IO Wai.Application
buildWaiApplicationWithReadinessProbes rawEnv viewRt extraPropsFn extraProbes extensions appMounts =
  buildWaiApplicationWithSsr rawEnv viewRt extraPropsFn extraProbes Nothing extensions appMounts

buildWaiApplicationWithSsr ::
  AppEnv ->
  StarterViewRuntime ->
  (Wai.Request -> IO Object) ->
  [(Text, IO (Either Text Double))] ->
  Maybe SsrRenderer ->
  [Extension] ->
  [MountedWai] ->
  IO Wai.Application
buildWaiApplicationWithSsr rawEnv viewRt extraPropsFn extraProbes mSsrRender extensions appMounts = do
  let env = combinePrincipalLoader rawEnv
      extMounts = concatMap (.extRoutes) extensions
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
  case assertAllRoutesDeclareAccess servantRoutes of
    Left errs -> ioError (userError (T.unpack (T.unlines errs)))
    Right () -> pure ()
  parsedCidrs <-
    case parseTrustedProxyCidrs env.config.server.trustedProxyCidrs of
      Left err -> ioError (userError (T.unpack err))
      Right list -> pure list
  postStore <- PostsController.newStarterPostStore
  startedMonoNsec <- env.clock.monotonicNsec
  let healthzHandler :: Handler Value
      healthzHandler =
        pure
          ( object
              [ "service" .= env.config.observability.obsServiceName
              , "status" .= ("ok" :: Text)
              , "uptimeSeconds" .= (0 :: Double)
              ]
          )
      readyzHandler :: Handler Value
      readyzHandler =
        pure
          ( object
              [ "service" .= env.config.observability.obsServiceName
              , "status" .= ("ready" :: Text)
              ]
          )
      apiHealthHandler :: Handler Value
      apiHealthHandler = pure (object ["status" .= ("ok" :: Text)])
      renderShell = renderContextualShell defaultRootShellContext
      renderContextualShell :: RootShellContext -> Value -> Maybe LazyByteString -> LazyByteString
      renderContextualShell shellCtx pageVal mComp =
        renderInertiaRoot
          InertiaRootViewModel
            { pageTitle = env.config.appName
            , rootShellContext = shellCtx
            , viteConfig = viewRt.viteConfig
            , viteManifest = viewRt.viteManifest
            , encodedPageJson = encode pageVal
            , companionHtml = mComp
            }
      shellRuntime =
        InertiaShellRuntime
          { defaultHead = const (pure [headTitle env.config.appName])
          , defaultLang = const (pure "en")
          , defaultBodyClass = const (pure Nothing)
          , renderRootShellWithContext = renderContextualShell
          }
      isRequestAuthenticated :: Wai.Request -> IO Bool
      isRequestAuthenticated = isRequestSessionAuthenticated env.config env.sessionStore
      baseAuditCfg = defaultSecretAuditConfig env.config
      buildInertiaRuntime :: RequestContext -> InertiaRuntime
      buildInertiaRuntime reqCtx =
        let secureFlag = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest
            sessionCanaries =
              [ sid
              | Just p <- [reqCtx.principal]
              , Just sid <- [p.principalSessionId]
              ]
            mSecretAudit =
              if env.config.appEnv == Production
                then Nothing
                else
                  Just
                    ( baseAuditCfg
                        { canarySecretValues = baseAuditCfg.canarySecretValues <> sessionCanaries
                        }
                    , env.logger
                    )
         in InertiaRuntime
              { appEnvMode = env.config.appEnv
              , assetVersion = env.assetVersion
              , sessionHandle = reqCtx.sessionHandle
              , csrfToken = reqCtx.csrfToken
              , principal = reqCtx.principal
              , extraSharedProps = extraPropsFn
              , secureCookies = secureFlag
              , secretAudit = mSecretAudit
              , htmlCompanionShell = const (pure Nothing)
              , renderRootShell = renderShell
              , ssrRender = mSsrRender
              }
      inertiaCsrfErrorHook :: Wai.Request -> IO (Maybe Wai.Response)
      inertiaCsrfErrorHook req =
        case Wai.pathInfo req of
          ("api" : _) -> pure Nothing
          ("html" : _) -> pure Nothing
          _
            | isInertiaRequest (Wai.requestHeaders req) -> do
                reqCtx <- mkLazyRequestContext env req
                let runtime = buildInertiaRuntime reqCtx
                resp <-
                  renderInertiaErrorWithShell
                    runtime
                    (Just shellRuntime)
                    req
                    (mkStatus 419 "Page Expired")
                    "CSRF token mismatch (419 Page Expired)."
                pure (Just resp)
            | otherwise -> pure Nothing
      primaryServantApp :: Wai.Application
      primaryServantApp req respond
        | (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)
            && Wai.pathInfo req == ["healthz"] = do
            nowMono <- env.clock.monotonicNsec
            let uptimeSecs :: Double
                uptimeSecs =
                  if nowMono >= startedMonoNsec
                    then fromIntegral (nowMono - startedMonoNsec) / 1_000_000_000.0
                    else 0.0
                fullResp = healthzResponse env.config.observability.obsServiceName uptimeSecs
            if Wai.requestMethod req == methodHead
              then
                respond (Wai.responseLBS (Wai.responseStatus fullResp) (Wai.responseHeaders fullResp) LBS.empty)
              else respond fullResp
        | (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)
            && Wai.pathInfo req == ["readyz"] =
            let timeoutDiff :: NominalDiffTime
                timeoutDiff = fromIntegral (max 1 env.config.observability.obsReadinessTimeoutMs) / 1000
                dbProbe = ("database", checkDatabaseReadiness env.clock timeoutDiff env.dbPool)
                hasExplicitRedis = any (\(k, _) -> k == "redis") extraProbes
                fallbackRedisProbe =
                  [ ( "redis"
                    , do
                        t0 <- env.clock.monotonicNsec
                        outcome <-
                          try @SomeException $
                            raceWithDeadline timeoutDiff (env.sessionStore.loadSession (SessionId "readyz-probe"))
                        case outcome of
                          Left ex
                            | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                            | otherwise -> pure (Left "unreachable")
                          Right Nothing -> pure (Left "unreachable")
                          Right (Just _) -> do
                            t1 <- env.clock.monotonicNsec
                            let durMs =
                                  if t1 >= t0
                                    then fromIntegral (t1 - t0) / 1_000_000.0
                                    else 0.0
                            pure (Right durMs)
                    )
                  | not hasExplicitRedis && env.config.auth.sessionDriver == SessionDriverExternal "redis"
                  ]
             in readyzWaiAppWithProbes
                  env.config.observability
                  env.shutdown
                  (dbProbe : extraProbes <> fallbackRedisProbe)
                  req
                  respond
        | (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)
            && Wai.pathInfo req == ["api", "health"] =
            let body =
                  if Wai.requestMethod req == methodHead
                    then LBS.empty
                    else encode (object ["status" .= ("ok" :: Text)])
             in respond $
                  Wai.responseLBS
                    status200
                    [(hContentType, "application/json; charset=utf-8")]
                    body
        | otherwise = do
            reqCtx <- mkLazyRequestContext env req
            let secureFlag = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest
                runtime = buildInertiaRuntime reqCtx
                accessCtx =
                  AccessContext
                    { accessPrincipal = reqCtx.principal
                    , accessRenderError = renderAccessPolicyError viewRt runtime shellRuntime reqCtx secureFlag
                    }
                ctx = runtime :. shellRuntime :. accessCtx :. EmptyContext
                ctxProxy = Proxy :: Proxy '[InertiaRuntime, InertiaShellRuntime, AccessContext]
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
                    (hoistWebMToHandler env reqCtx)
                    (apiRoutesServer postStore)
                rootServer = healthzHandler :<|> readyzHandler :<|> apiHealthHandler :<|> webServer :<|> apiServer
                isBrowserFallbackPath =
                  case Wai.pathInfo req of
                    ("api" : _) -> False
                    ("html" : _) -> False
                    ["healthz"] -> False
                    ["readyz"] -> False
                    _ -> True
                alreadyRenderedForBrowser respHdrs =
                  lookup hXInertia respHdrs == Just "true"
                    || maybe False ("text/html" `BS.isInfixOf`) (lookup hContentType respHdrs)
                defaultStatusHeadline code =
                  case code of
                    400 -> "Bad Request"
                    404 -> "Not Found"
                    405 -> "Method Not Allowed"
                    _ -> "Request Failed"
            serveWithContext (Proxy @RootApi) ctx rootServer req $ \resp ->
              let st = Wai.responseStatus resp
                  code = statusCode st
                  respHdrs = Wai.responseHeaders resp
               in if isBrowserFallbackPath
                    && code `elem` [400, 404, 405]
                    && not (alreadyRenderedForBrowser respHdrs)
                    then do
                      inertiaResp <-
                        renderInertiaErrorWithShell runtime (Just shellRuntime) req st (defaultStatusHeadline code)
                      respond inertiaResp
                    else respond resp
      secCfg =
        ( defaultBrowserSecurityConfig
            env.config
            parsedCidrs
            env.sessionStore
            env.logger
            isRequestAuthenticated
        )
          { bodyLimitOverrides = starterBodyLimitOverrides viewRt.uploadPolicy.maxRequestEnvelope
          , csrfErrorResponseHook = Just inertiaCsrfErrorHook
          }
      rlKeyFn = principalOrIpRateLimitKey env.config env.sessionStore parsedCidrs
      rlRules = starterRateLimitRules env.config.rateLimit rlKeyFn
      obsRuntime =
        RequestObservabilityRuntime
          { obsAppEnv = env.config.appEnv
          , obsConfig = env.config.observability
          , obsClock = env.clock
          , obsLogger = env.logger
          , obsTracer = env.tracer
          , obsMetrics = env.metrics
          , obsSecretAudit = baseAuditCfg
          , obsErrorRenderer = starterErrorPageRenderer viewRt
          }
  pure
    $ withRequestSessionMemoization
      . withSecurityHeaders secCfg.securityHeaders secCfg.isRequestAuthed
      . withRequestObservabilityMiddleware obsRuntime
      . withRateLimitMiddlewareWithPolicy
        env.config.rateLimit.rateLimitFailClosed
        env.metrics
        env.rateLimiter
        env.clock
        env.logger
        rlRules
      . withBrowserCsrfAndBodyLimits secCfg
      . withRequestTimeoutExcept isBroadcastStreamRequest env.config.server.requestTimeout env.logger
    $ mountSubApp allMounts primaryServantApp

-- | Default fail-closed channel registry for starter public announcements and per-account private channels.
defaultStarterChannelRegistry :: ChannelRegistry
defaultStarterChannelRegistry =
  registerPrivateChannel
    ("accounts." `T.isPrefixOf`)
    ( \principal ch ->
        if ch.channelName == "accounts." <> principal.principalId
          then pure (Right ())
          else
            pure
              (Left (PolicyForbidden "broadcast.subscribe" "Principal does not own this private account channel."))
    )
    (registerPublicChannel (== "announcements") emptyChannelRegistry)

mkStarterWaiApp :: AppEnv -> IO Wai.Application
mkStarterWaiApp env = buildWaiApplication env starterExtensionList (starterAppMountsForEnv env)

mkStarterWaiAppWithViews :: AppEnv -> StarterViewRuntime -> IO Wai.Application
mkStarterWaiAppWithViews env viewRt =
  let nonBuildMounts = filter (\m -> m.mountPrefix /= ["build"]) (starterAppMountsForEnv env)
   in buildWaiApplicationWithViews env viewRt starterExtensionList nonBuildMounts

mkStarterWaiAppWithSsr :: AppEnv -> StarterViewRuntime -> Maybe SsrRenderer -> IO Wai.Application
mkStarterWaiAppWithSsr env viewRt mSsrRender =
  let nonBuildMounts = filter (\m -> m.mountPrefix /= ["build"]) (starterAppMountsForEnv env)
   in buildWaiApplicationWithSsr
        env
        viewRt
        (const (pure KM.empty))
        []
        mSsrRender
        starterExtensionList
        nonBuildMounts

mkStarterWaiAppFromConfig :: AppEnv -> StarterConfig -> IO Wai.Application
mkStarterWaiAppFromConfig env cfg = mkStarterWaiAppFromConfigWithProbes env cfg []

mkStarterWaiAppFromConfigWithProbes ::
  AppEnv -> StarterConfig -> [(Text, IO (Either Text Double))] -> IO Wai.Application
mkStarterWaiAppFromConfigWithProbes env cfg extraProbes = do
  let viteCfg = starterViteToViteConfig cfg.vite
  viteRes <- resolveViteRuntime viteCfg
  mManifest <-
    case viteRes of
      Left err -> ioError (userError ("Failed to load Vite manifest: " <> show err))
      Right m -> pure m
  eSrc <- loadConfigSource Nothing
  mSsrRender <-
    case eSrc of
      Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
      Right src ->
        let reqTimeoutSec :: Int
            reqTimeoutSec = max 1 (floor (realToFrac env.config.server.requestTimeout :: Double))
         in case parseInertiaSsrConfigForMode env.config.appEnv reqTimeoutSec src of
              Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
              Right ssrCfg
                | ssrCfg.ssrEnabled -> do
                    rawRenderer <- newHttpSsrRenderer env.clock ssrCfg
                    let loggedRenderer envelope = do
                          res <- rawRenderer envelope
                          case res of
                            Left err ->
                              let reasonTag :: Text
                                  reasonTag = case err of
                                    SsrDisabled -> "disabled"
                                    SsrCircuitOpen -> "circuit_open"
                                    SsrTimeout _ -> "timeout"
                                    SsrRemoteRejected _ -> "remote_rejected"
                                    SsrPayloadTooLarge _ _ -> "payload_too_large"
                                    SsrInvalidResponse _ -> "invalid_response"
                                    SsrTransportError _ -> "transport_error"
                               in logWithLevel
                                    env.logger
                                    LogWarn
                                    Nothing
                                    "inertia.ssr.fallback"
                                    (Map.singleton "reason" (toJSON reasonTag))
                            Right _ -> pure ()
                          pure res
                    pure (Just loggedRenderer)
                | otherwise -> pure Nothing
  let viewRt =
        StarterViewRuntime
          { viteConfig = viteCfg
          , viteManifest = mManifest
          , devRuntimeTemplates = cfg.devRuntimeTemplates
          , runtimeEditTemplatePath = "resources/views/posts/edit-runtime.hamlet"
          , postsPerPage = cfg.postsPerPage
          , uploadPolicy = storageConfigToUploadPolicy cfg.storage
          }
      nonBuildMounts = filter (\m -> m.mountPrefix /= ["build"]) (starterAppMountsForEnv env)
  oauthMounts <- buildStarterOAuthMounts env
  buildWaiApplicationWithSsr
    env
    viewRt
    (const (pure KM.empty))
    extraProbes
    mSsrRender
    starterExtensionList
    (nonBuildMounts <> oauthMounts)

buildStarterOAuthMounts :: AppEnv -> IO [MountedWai]
#ifdef WITH_OAUTH_DRIVER
buildStarterOAuthMounts env = do
  eSrc <- loadConfigSource Nothing
  case eSrc >>= parseOAuthConfigForMode env.config.appEnv of
    Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))
    Right oauthCfg
      | oauthCfg.oauthEnabled -> do
          oauthRt <- defaultOAuthRuntime oauthCfg env
          pure [oauthWaiMount oauthRt]
      | otherwise -> pure []
#else
buildStarterOAuthMounts _ = pure []
#endif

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
    , devBuildAppEnv = \resources -> do
        srcRes <- loadConfigSource Nothing
        src <- either (ioError . userError . T.unpack . renderConfigErrors) pure srcRes
        starterCfg <-
          either
            (ioError . userError . T.unpack . renderConfigErrors)
            pure
            (decodeStarterConfig starterExtensions src)
        mScope <- CoreDev.currentDevResourceScope
        scope <- maybe newResourceScope pure mScope
        buildStarterAppEnvWithSource scope src starterCfg.storage resources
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
