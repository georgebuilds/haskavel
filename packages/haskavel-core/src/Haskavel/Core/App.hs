{- |
Module      : Haskavel.Core.App
Description : Concrete AppM and WebM monads, AppEnv capability record, and Servant hoisting.
License     : MIT

Defines the explicit 'AppEnv' capability record, per-request 'RequestContext',
synchronous 'AppHttpError' boundaries, and concrete 'AppM' and 'WebM' monads
hoisted into Servant handlers.
-}
module Haskavel.Core.App (
  PrincipalLoader,
  AppResources (..),
  AppEnv (..),
  RequestContext (..),
  AppHttpError (..),
  AppM (..),
  WebM (..),
  sessionConfigFromCore,
  argon2ParamsFromCore,
  throttleConfigFromCore,
  runAppM,
  runWebM,
  liftApp,
  askConfig,
  askAppEnv,
  cacheRemember,
  rememberCached,
  askRequestContext,
  askWaiRequest,
  askSessionHandle,
  currentPrincipal,
  requireAuthenticatedWeb,
  requireGuestWeb,
  requireVerifiedWeb,
  requireAuthenticatedBrowser,
  requireGuestBrowser,
  requireVerifiedBrowser,
  requireAuthenticatedApi,
  policyErrorToAppHttpError,
  authorizePolicy,
  authorizePolicyWeb,
  flashErrors,
  flashFieldErrors,
  flashSuccess,
  flashNotice,
  flashError,
  flashOldInput,
  encryptHistoryWeb,
  clearHistoryWeb,
  mkRequestContext,
  mkLazyRequestContext,
  acquireCoreResources,
  acquireExtensions,
  validateExtensionConfigs,
  hoistAppMToHandler,
  hoistWebMToHandler,
) where

import Control.Exception (Exception, onException, throwIO, try)
import Control.Monad (when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..), ask, asks, runReaderT)
import Data.Aeson (FromJSON, ToJSON, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, setNumStripes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Database.Persist.Postgresql (openSimpleConn)
import Database.Persist.Sql (SqlBackend)
import Database.Persist.SqlBackend.Internal (connClose)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Auth (Principal (..), isAuthenticated)
import Haskavel.Auth.Password (
  Argon2Params (..),
  PasswordHasher,
  newPasswordHasher,
  productionArgon2Params,
 )
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Auth.Throttle (
  LoginThrottle,
  ThrottleConfig (..),
  inMemoryLoginThrottle,
  postgresLoginThrottle,
 )
import Haskavel.Cache (
  CacheBackendScope (..),
  CacheKey,
  CacheStore (..),
  cacheRememberWith,
  defaultLocalCacheMaxEntries,
  newLocalMemoryCache,
  postgresCacheStore,
 )
import Haskavel.Config (
  AppEnvMode (Production),
  AuthConfig (..),
  CacheConfig (..),
  CacheDriverMode (..),
  ConfigFingerprint,
  CoreConfig (..),
  DbDialect (..),
  ObservabilityConfig (..),
  PoolConfig (..),
  RateLimitConfig (..),
  RateLimitDriverMode (..),
  ServerConfig (..),
  SessionDriver (..),
  computeConfigFingerprint,
 )
import Haskavel.Config.Secret (Secret, exposeDatabaseUrl, sqliteFilePathFromUrl)
import Haskavel.Core.Lifecycle (
  ResourceScope,
  ShutdownHandle,
  acquireInScope,
  newShutdownHandle,
  registerCleanup,
  requestShutdown,
 )
import Haskavel.Data.Sqlite (createConfiguredSqlitePool, ensureSqliteDatabaseFile)
import Haskavel.Extension (acquireExtensions, validateExtensionConfigs)
import Haskavel.Observability (
  MetricsSink,
  SpanContext (..),
  Tracer,
  newRootSpanContext,
  noopMetrics,
  noopSpanContext,
  noopTracer,
  parseTraceparent,
  sanitizeOrMintRequestId,
  structuredLogTracerWithAudit,
 )
import Haskavel.RateLimit (
  RateLimiter (..),
  newLocalMemoryRateLimiter,
  postgresRateLimiter,
 )
import Haskavel.Services (
  Clock (..),
  Logger,
  Mailer,
  Storage,
  logWarn,
  stderrJsonLogger,
  systemClock,
 )
import Haskavel.Validation (FieldErrors, allFieldErrors, firstFieldErrors)
import Haskavel.Web.Security (
  ProxyResolution (..),
  defaultSecretAuditConfig,
  effectiveSecureCookies,
  parseTrustedProxyCidrs,
  resolveProxyContext,
 )
import Haskavel.Web.Session (
  ActiveSessionState (..),
  SessionConfig (..),
  SessionHandle,
  SessionId (..),
  SessionStore (..),
  SessionStoreUnavailable (..),
  currentSessionState,
  markEncryptHistoryHandle,
  newInMemorySessionStore,
  postgresSessionStore,
  putFlashClearHistory,
  putFlashError,
  putFlashErrors,
  putFlashNotice,
  putFlashOldInput,
  putFlashSuccess,
  putIntendedUrl,
  resolveOrInitSession,
  resolveSessionLazy,
  sessionSetCookieHeadersIfMaterialized,
 )
import Network.HTTP.Types (hContentType, hLocation, methodGet, methodHead)
import Network.Wai qualified as Wai
import Servant.Server (
  Handler,
  ServerError (..),
  err303,
  err401,
  err403,
  err404,
  err409,
  err413,
  err422,
  err504,
 )
import System.IO (hFlush, stderr)

-- | Injects account lookup from the starter app without creating a core -> starter cycle.
type PrincipalLoader = Int64 -> IO (Maybe Principal)

sessionConfigFromCore :: CoreConfig -> SessionConfig
sessionConfigFromCore cfg =
  SessionConfig
    { idleTimeout = cfg.auth.sessionIdleTimeout
    , absoluteLifetime = cfg.auth.sessionAbsoluteLifetime
    , touchInterval = cfg.auth.sessionTouchInterval
    , secureCookies = cfg.appEnv == Production
    }

argon2ParamsFromCore :: CoreConfig -> Argon2Params
argon2ParamsFromCore cfg =
  Argon2Params
    { memoryKiB = cfg.auth.argon2MemoryKiB
    , iterations = cfg.auth.argon2Iterations
    , parallelism = cfg.auth.argon2Parallelism
    , hashLengthBytes = productionArgon2Params.hashLengthBytes
    , saltLengthBytes = productionArgon2Params.saltLengthBytes
    }

throttleConfigFromCore :: CoreConfig -> ThrottleConfig
throttleConfigFromCore cfg =
  ThrottleConfig
    { maxEmailIpAttempts = cfg.auth.loginMaxAttempts
    , maxIpAttempts = cfg.auth.loginIpMaxAttempts
    , windowSeconds = cfg.auth.loginWindowSeconds
    }

-- | Long-lived process resources owned by ResourceScope during startup.
data AppResources = AppResources
  { coreConfig :: !CoreConfig
  , configFingerprint :: !ConfigFingerprint
  , dbPool :: !(Maybe (Pool SqlBackend))
  , sessionStore :: !SessionStore
  , passwordHasher :: !PasswordHasher
  , loginThrottle :: !LoginThrottle
  , cache :: !CacheStore
  , rateLimiter :: !RateLimiter
  , tracer :: !Tracer
  , metrics :: !MetricsSink
  , logger :: !Logger
  , shutdown :: !ShutdownHandle
  , assetVersion :: !Text
  }

{- | Immutable runtime capability environment supplied to AppM.
Does not use string-keyed service lookup, task-local state, or unsafePerformIO.
-}
data AppEnv = AppEnv
  { config :: !CoreConfig
  , dbPool :: !(Maybe (Pool SqlBackend))
  , clock :: !Clock
  , logger :: !Logger
  , mailer :: !Mailer
  , storage :: !Storage
  , sessionStore :: !SessionStore
  , passwordHasher :: !PasswordHasher
  , loginThrottle :: !LoginThrottle
  , cache :: !CacheStore
  , rateLimiter :: !RateLimiter
  , tracer :: !Tracer
  , metrics :: !MetricsSink
  , principalLoader :: !PrincipalLoader
  , shutdown :: !ShutdownHandle
  , assetVersion :: !Text
  }

data RequestContext = RequestContext
  { requestId :: !Text
  , traceId :: !Text
  , spanId :: !Text
  , sessionHandle :: !SessionHandle
  , csrfToken :: !Text
  , requestDeadline :: !UTCTime
  , principal :: !(Maybe Principal)
  , clientIp :: !(Maybe Text)
  , isHttpsRequest :: !Bool
  , isInertiaRequest :: !Bool
  , isHtmxRequest :: !Bool
  , rawRequest :: !Wai.Request
  }

data AppHttpError
  = NotFoundError !Text
  | ValidationError !(Map Text Text)
  | FieldValidationError !FieldErrors
  | UnauthorizedError !Text
  | ForbiddenError !Text
  | ConflictError !Text
  | StaleVersionConflict !Text !Int64
  | PageExpiredError !Text
  | TooManyRequestsError !NominalDiffTime !Text
  | RedirectSeeOtherError !Text
  | RequestTimeoutError !NominalDiffTime
  | PayloadTooLargeError !Int64
  deriving stock (Eq, Show)

instance Exception AppHttpError

newtype AppM a = AppM {unAppM :: ReaderT AppEnv IO a}
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader AppEnv
    , MonadUnliftIO
    )

newtype WebM a = WebM {unWebM :: ReaderT RequestContext AppM a}
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader RequestContext
    )

runAppM :: AppEnv -> AppM a -> IO a
runAppM env action = runReaderT action.unAppM env

runWebM :: AppEnv -> RequestContext -> WebM a -> IO a
runWebM env reqCtx action = runAppM env (runReaderT action.unWebM reqCtx)

liftApp :: AppM a -> WebM a
liftApp action = WebM (ReaderT (\_ -> action))

askConfig :: AppM CoreConfig
askConfig = asks (.config)

-- | Typed JSON cache helper specialized to 'AppM' with an explicit 'CacheStore'.
cacheRemember ::
  (ToJSON a, FromJSON a) =>
  CacheStore ->
  CacheKey ->
  NominalDiffTime ->
  AppM a ->
  AppM a
cacheRemember store key ttl action = do
  logger <- asks (.logger)
  cacheRememberWith store logger key ttl action

-- | Typed JSON cache helper using the active 'AppEnv' 'CacheStore' and 'Logger'.
rememberCached ::
  (ToJSON a, FromJSON a) =>
  CacheKey ->
  NominalDiffTime ->
  AppM a ->
  AppM a
rememberCached key ttl action = do
  store <- asks (.cache)
  cacheRemember store key ttl action

askAppEnv :: WebM AppEnv
askAppEnv = liftApp ask

askRequestContext :: WebM RequestContext
askRequestContext = ask

askWaiRequest :: WebM Wai.Request
askWaiRequest = asks (.rawRequest)

askSessionHandle :: WebM SessionHandle
askSessionHandle = asks (.sessionHandle)

currentPrincipal :: WebM (Maybe Principal)
currentPrincipal = asks (.principal)

-- | Given loginPath and currentPath, saves sanitized relative intendedUrl on GET/HEAD and returns Left loginPath if unauthenticated.
requireAuthenticatedWeb :: Text -> Text -> WebM (Either Text Principal)
requireAuthenticatedWeb loginPath currentPath = do
  reqCtx <- askRequestContext
  case reqCtx.principal of
    Just p | isAuthenticated p -> pure (Right p)
    _ -> do
      let method = Wai.requestMethod reqCtx.rawRequest
      when (method == methodGet || method == methodHead) $
        liftIO (putIntendedUrl reqCtx.sessionHandle currentPath)
      pure (Left loginPath)

-- | Redirects authenticated users to homePath (/posts or /html/posts).
requireGuestWeb :: Text -> WebM (Either Text ())
requireGuestWeb homePath = do
  mPrincipal <- currentPrincipal
  case mPrincipal of
    Just p | isAuthenticated p -> pure (Left homePath)
    _ -> pure (Right ())

-- | Requires an authenticated principal with principalEmailVerified == True.
requireVerifiedWeb :: Text -> Text -> Text -> WebM (Either Text Principal)
requireVerifiedWeb loginPath verifyNoticePath currentPath = do
  authRes <- requireAuthenticatedWeb loginPath currentPath
  case authRes of
    Left redir -> pure (Left redir)
    Right p
      | p.principalEmailVerified -> pure (Right p)
      | otherwise -> pure (Left verifyNoticePath)

currentRequestRelativePath :: Wai.Request -> Text
currentRequestRelativePath req =
  TE.decodeUtf8Lenient (Wai.rawPathInfo req <> Wai.rawQueryString req)

requireAuthenticatedBrowser :: Text -> WebM Principal
requireAuthenticatedBrowser loginPath = do
  rawReq <- askWaiRequest
  res <- requireAuthenticatedWeb loginPath (currentRequestRelativePath rawReq)
  either (liftIO . throwIO . RedirectSeeOtherError) pure res

requireGuestBrowser :: Text -> WebM ()
requireGuestBrowser homePath = do
  res <- requireGuestWeb homePath
  either (liftIO . throwIO . RedirectSeeOtherError) pure res

requireVerifiedBrowser :: Text -> Text -> WebM Principal
requireVerifiedBrowser loginPath verifyNoticePath = do
  rawReq <- askWaiRequest
  res <- requireVerifiedWeb loginPath verifyNoticePath (currentRequestRelativePath rawReq)
  either (liftIO . throwIO . RedirectSeeOtherError) pure res

-- | Throws AppHttpError.UnauthorizedError (HTTP 401 JSON, no redirect).
requireAuthenticatedApi :: WebM Principal
requireAuthenticatedApi = do
  mPrincipal <- currentPrincipal
  case mPrincipal of
    Just p | isAuthenticated p -> pure p
    _ -> liftIO (throwIO (UnauthorizedError "Authentication required."))

policyErrorToAppHttpError :: PolicyError -> AppHttpError
policyErrorToAppHttpError err =
  case err of
    PolicyUnauthenticated _ -> UnauthorizedError "Authentication required."
    PolicyForbidden _ publicReason -> ForbiddenError publicReason

authorizePolicy :: Either PolicyError () -> AppM ()
authorizePolicy (Right ()) = pure ()
authorizePolicy (Left pErr) = liftIO (throwIO (policyErrorToAppHttpError pErr))

authorizePolicyWeb :: Either PolicyError () -> WebM ()
authorizePolicyWeb = liftApp . authorizePolicy

flashErrors :: Map Text Text -> WebM ()
flashErrors errs = do
  sh <- askSessionHandle
  liftIO (putFlashErrors sh errs)

flashFieldErrors :: FieldErrors -> WebM ()
flashFieldErrors = flashErrors . firstFieldErrors

flashSuccess :: Text -> WebM ()
flashSuccess msg = do
  sh <- askSessionHandle
  liftIO (putFlashSuccess sh msg)

flashNotice :: Text -> WebM ()
flashNotice msg = do
  sh <- askSessionHandle
  liftIO (putFlashNotice sh msg)

flashError :: Text -> WebM ()
flashError msg = do
  sh <- askSessionHandle
  liftIO (putFlashError sh msg)

flashOldInput :: Map Text Text -> WebM ()
flashOldInput inputMap = do
  sh <- askSessionHandle
  liftIO (putFlashOldInput sh inputMap)

-- | Enables Inertia v3 @encryptHistory: true@ for the current page response.
encryptHistoryWeb :: WebM ()
encryptHistoryWeb = do
  sh <- askSessionHandle
  liftIO (markEncryptHistoryHandle sh)

{- | Schedules Inertia v3 @clearHistory: true@ across the current or redirected
response (surviving logout @POST -> 303 -> GET@).
-}
clearHistoryWeb :: WebM ()
clearHistoryWeb = do
  sh <- askSessionHandle
  liftIO (putFlashClearHistory sh)

mkRequestContext :: AppEnv -> Wai.Request -> IO RequestContext
mkRequestContext = mkRequestContextWith resolveOrInitSession

{- | Builds a 'RequestContext' whose session is resolved lazily so unmatched
routes and unauthenticated API calls do not insert orphaned rows into
@auth_session@.
-}
mkLazyRequestContext :: AppEnv -> Wai.Request -> IO RequestContext
mkLazyRequestContext = mkRequestContextWith resolveSessionLazy

mkRequestContextWith ::
  ( SessionStore ->
    Secret ByteString ->
    SessionConfig ->
    Maybe Text ->
    Wai.Request ->
    IO (SessionHandle, Text)
  ) ->
  AppEnv ->
  Wai.Request ->
  IO RequestContext
mkRequestContextWith resolveSessionFn env req = do
  let parsedCidrs = either (const []) id (parseTrustedProxyCidrs env.config.server.trustedProxyCidrs)
      proxyRes = resolveProxyContext env.config.server.trustProxyHeaders parsedCidrs req
      clientAddr = Just proxyRes.resolvedClientIp
      isHttps = proxyRes.resolvedIsHttps
      sessCfg =
        (sessionConfigFromCore env.config)
          { secureCookies = effectiveSecureCookies env.config.appEnv isHttps
          }
  (sh, csrf) <- resolveSessionFn env.sessionStore env.config.sessionSecret sessCfg clientAddr req
  activeState <- currentSessionState sh
  resolvedPrincipal <-
    case activeState.activeAccountId of
      Nothing -> pure Nothing
      Just acctId -> do
        mLoaded <- env.principalLoader acctId
        pure (fmap (\p -> p {principalSessionId = Just activeState.activeSessionId.unSessionId}) mLoaded)
  reqId <- sanitizeOrMintRequestId req
  spanCtx <-
    case lookup "traceparent" (Wai.requestHeaders req) >>= parseTraceparent . TE.decodeUtf8Lenient of
      Just activeSpan -> pure activeSpan
      Nothing ->
        if env.config.observability.obsTracingEnabled
          then newRootSpanContext True
          else pure noopSpanContext
  now <- env.clock.nowUtc
  let hdrs = Wai.requestHeaders req
      deadline = addUTCTime env.config.server.requestTimeout now
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      isHtmx = lookup "HX-Request" hdrs == Just "true"
  pure
    RequestContext
      { requestId = reqId
      , traceId = spanCtx.traceId
      , spanId = spanCtx.spanId
      , sessionHandle = sh
      , csrfToken = csrf
      , requestDeadline = deadline
      , principal = resolvedPrincipal
      , clientIp = clientAddr
      , isHttpsRequest = isHttps
      , isInertiaRequest = isInertia
      , isHtmxRequest = isHtmx
      , rawRequest = req
      }

createConfiguredPostgresPool :: ByteString -> PoolConfig -> IO (Pool SqlBackend)
createConfiguredPostgresPool connBytes poolCfg = do
  let effectiveMax = max 1 poolCfg.maxConnections
      idleSecs = max 1.0 (realToFrac poolCfg.idleSeconds :: Double)
      noLogFn _ _ _ _ = pure ()
      createBackend = do
        rawConn <- PG.connectPostgreSQL connBytes
        openSimpleConn noLogFn rawConn `onException` PG.close rawConn
      basePoolCfg = defaultPoolConfig createBackend connClose idleSecs effectiveMax
      finalPoolCfg =
        case poolCfg.stripeCount of
          Just n -> setNumStripes (Just (max 1 n)) basePoolCfg
          Nothing -> basePoolCfg
  newPool finalPoolCfg

-- | Acquire long-lived core process resources and register LIFO cleanups on ResourceScope.
acquireCoreResources :: ResourceScope -> CoreConfig -> IO AppResources
acquireCoreResources scope cfg = do
  let logger = stderrJsonLogger cfg.logLevel
      sessCfg = sessionConfigFromCore cfg
      argonParams = argon2ParamsFromCore cfg
      throttleCfg = throttleConfigFromCore cfg
  registerCleanup scope "core.logger.flush" (hFlush stderr)
  pool <-
    acquireInScope
      scope
      "core.db-pool"
      ( case cfg.dbDialect of
          DbPostgres ->
            createConfiguredPostgresPool (exposeDatabaseUrl cfg.databaseUrl) cfg.pool
          DbSqlite -> do
            created <- ensureSqliteDatabaseFile cfg.databaseUrl
            when created $
              case sqliteFilePathFromUrl cfg.databaseUrl of
                Just targetPath -> do
                  TIO.hPutStrLn stderr ("Created SQLite database file: " <> targetPath)
                  hFlush stderr
                Nothing -> pure ()
            when (cfg.appEnv == Production) $
              logWarn
                logger
                Nothing
                "Running Production with single-node SQLite (ALLOW_SQLITE_PRODUCTION=true). Multi-instance deployments, concurrent index builds, and Stage 3 multi-worker queues require PostgreSQL 16."
            createConfiguredSqlitePool cfg.databaseUrl cfg.pool cfg.dbBusyTimeoutMs
      )
      destroyAllResources
  sessions <-
    acquireInScope
      scope
      "core.session-store"
      ( case cfg.auth.sessionDriver of
          SessionDriverPostgres -> pure (postgresSessionStore pool systemClock sessCfg)
          SessionDriverMemory -> newInMemorySessionStore systemClock sessCfg
          SessionDriverExternal driverName -> pure (unwiredExternalSessionStore driverName)
      )
      (\_ -> pure ())
  hasher <-
    acquireInScope
      scope
      "core.password-hasher"
      (newPasswordHasher cfg.auth.hashConcurrency argonParams)
      (\_ -> pure ())
  throttle <-
    acquireInScope
      scope
      "core.login-throttle"
      ( case cfg.auth.sessionDriver of
          SessionDriverPostgres -> pure (postgresLoginThrottle pool systemClock throttleCfg)
          SessionDriverMemory -> inMemoryLoginThrottle systemClock throttleCfg
          SessionDriverExternal _ -> pure (postgresLoginThrottle pool systemClock throttleCfg)
      )
      (\_ -> pure ())
  cacheStore <-
    acquireInScope
      scope
      "core.cache-store"
      ( case cfg.cache.cacheDriver of
          CacheDriverPostgres -> pure (postgresCacheStore pool systemClock)
          CacheDriverMemory -> newLocalMemoryCache systemClock defaultLocalCacheMaxEntries
          CacheDriverExternal driverName -> pure (unwiredExternalCacheStore driverName)
      )
      (\_ -> pure ())
  rlStore <-
    acquireInScope
      scope
      "core.rate-limiter"
      ( case cfg.rateLimit.rateLimitDriver of
          RateLimitDriverPostgres -> pure (postgresRateLimiter pool systemClock)
          RateLimitDriverMemory -> newLocalMemoryRateLimiter systemClock
          RateLimitDriverExternal driverName -> pure (unwiredExternalRateLimiter driverName)
      )
      (\_ -> pure ())
  when
    ( cfg.appEnv == Production
        && cfg.allowLocalStateInProduction
        && ( cfg.cache.cacheDriver == CacheDriverMemory
               || cfg.rateLimit.rateLimitDriver == RateLimitDriverMemory
           )
    )
    $ logWarn
      logger
      Nothing
      "Running Production with process-local memory cache or rate-limit state (ALLOW_LOCAL_STATE_IN_PRODUCTION=true). State is not shared across replicas; configure CACHE_DRIVER=postgres and RATE_LIMIT_DRIVER=postgres for multi-instance deployments."
  shutdown <-
    acquireInScope
      scope
      "core.shutdown-handle"
      newShutdownHandle
      requestShutdown
  let tracer =
        if cfg.observability.obsTracingEnabled
          then structuredLogTracerWithAudit systemClock logger True (defaultSecretAuditConfig cfg)
          else noopTracer
      metrics = noopMetrics
  pure
    AppResources
      { coreConfig = cfg
      , configFingerprint = computeConfigFingerprint cfg
      , dbPool = Just pool
      , sessionStore = sessions
      , passwordHasher = hasher
      , loginThrottle = throttle
      , cache = cacheStore
      , rateLimiter = rlStore
      , tracer = tracer
      , metrics = metrics
      , logger = logger
      , shutdown = shutdown
      , assetVersion = cfg.assetVersion
      }

{- | Servant hoisting seams consumed directly by routing and Inertia adapters.
Catches ONLY synchronous AppHttpError; SomeAsyncException propagates untouched.
-}
hoistAppMToHandler :: AppEnv -> AppM a -> Handler a
hoistAppMToHandler env action = do
  res <- liftIO (try @AppHttpError (runAppM env action))
  either (throwError . appHttpErrorToServerError) pure res

hoistWebMToHandler :: AppEnv -> RequestContext -> WebM a -> Handler a
hoistWebMToHandler env reqCtx action = do
  preState <- liftIO (currentSessionState reqCtx.sessionHandle)
  res <- liftIO (try @AppHttpError (runWebM env reqCtx action))
  case res of
    Right val -> pure val
    Left appErr -> do
      postState <- liftIO (currentSessionState reqCtx.sessionHandle)
      cookieHdrs <-
        if postState /= preState
          then
            liftIO
              ( sessionSetCookieHeadersIfMaterialized
                  (effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest)
                  reqCtx.sessionHandle
              )
          else pure []
      let baseErr = appHttpErrorToServerError appErr
      throwError baseErr {errHeaders = errHeaders baseErr <> cookieHdrs}

appHttpErrorToServerError :: AppHttpError -> ServerError
appHttpErrorToServerError err =
  case err of
    NotFoundError msg -> jsonErr err404 (object ["error" .= msg])
    ValidationError fieldErrs -> jsonErr err422 (object ["errors" .= fieldErrs])
    FieldValidationError fe ->
      jsonErr
        err422
        ( object
            [ "error" .= ("Validation failed." :: Text)
            , "errors" .= firstFieldErrors fe
            , "fieldErrors" .= allFieldErrors fe
            ]
        )
    UnauthorizedError msg -> jsonErr err401 (object ["error" .= msg])
    ForbiddenError msg -> jsonErr err403 (object ["error" .= msg])
    ConflictError msg -> jsonErr err409 (object ["error" .= msg])
    StaleVersionConflict msg currentVer ->
      jsonErr
        err409
        ( object
            [ "error" .= msg
            , "code" .= ("stale_version" :: Text)
            , "currentVersion" .= T.pack (show currentVer)
            ]
        )
    PageExpiredError msg ->
      ServerError
        { errHTTPCode = 419
        , errReasonPhrase = "Page Expired"
        , errBody = encode (object ["error" .= msg])
        , errHeaders = [(hContentType, "application/json; charset=utf-8")]
        }
    TooManyRequestsError retryAfter msg ->
      let secs :: Int
          secs = max 1 (ceiling retryAfter)
       in ServerError
            { errHTTPCode = 429
            , errReasonPhrase = "Too Many Requests"
            , errBody = encode (object ["error" .= msg, "retryAfterSeconds" .= secs])
            , errHeaders =
                [ (hContentType, "application/json; charset=utf-8")
                , ("Retry-After", BS8.pack (show secs))
                ]
            }
    RedirectSeeOtherError loc ->
      err303
        { errBody = ""
        , errHeaders = [(hLocation, TE.encodeUtf8 loc)]
        }
    RequestTimeoutError _ -> jsonErr err504 (object ["error" .= ("Request timed out" :: Text)])
    PayloadTooLargeError lim ->
      jsonErr err413 (object ["error" .= ("Request body exceeds limit" :: Text), "maxBytes" .= lim])
  where
    jsonErr baseErr bodyVal =
      baseErr
        { errBody = encode bodyVal
        , errHeaders = [(hContentType, "application/json; charset=utf-8")]
        }

unwiredExternalSessionStore :: Text -> SessionStore
unwiredExternalSessionStore driverName =
  let failUnwired :: IO a
      failUnwired =
        throwIO
          ( SessionStoreUnavailable
              ( "External session driver '"
                  <> driverName
                  <> "' is configured but not wired into AppEnv.sessionStore"
              )
          )
   in SessionStore
        { loadSession = const failUnwired
        , createSession = \_ _ _ -> failUnwired
        , saveFlash = \_ _ -> failUnwired
        , popFlash = const failUnwired
        , rotateSession = \_ _ _ _ -> failUnwired
        , bindAccount = \_ _ -> failUnwired
        , revokeSession = const failUnwired
        , revokeAccountSessions = \_ _ -> failUnwired
        , pruneExpiredSessions = failUnwired
        }

unwiredExternalCacheStore :: Text -> CacheStore
unwiredExternalCacheStore driverName =
  let failUnwired :: IO a
      failUnwired =
        ioError
          ( userError
              ( "External cache driver '"
                  <> T.unpack driverName
                  <> "' is configured but not wired into AppEnv.cache"
              )
          )
   in CacheStore
        { cacheScope = SharedExternal driverName
        , cacheGet = const failUnwired
        , cachePut = \_ _ _ -> failUnwired
        , cacheDelete = const failUnwired
        , cachePruneExpired = failUnwired
        }

unwiredExternalRateLimiter :: Text -> RateLimiter
unwiredExternalRateLimiter driverName =
  let failUnwired :: IO a
      failUnwired =
        ioError
          ( userError
              ( "External rate-limit driver '"
                  <> T.unpack driverName
                  <> "' is configured but not wired into AppEnv.rateLimiter"
              )
          )
   in RateLimiter
        { rateLimitScope = SharedExternal driverName
        , checkAndIncrementRateLimit = \_ _ -> failUnwired
        , resetRateLimitKey = \_ _ -> failUnwired
        , pruneExpiredBuckets = failUnwired
        }
