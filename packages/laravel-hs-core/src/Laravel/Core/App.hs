module Laravel.Core.App (
  AppResources (..),
  AppEnv (..),
  RequestContext (..),
  AppHttpError (..),
  AppM (..),
  WebM (..),
  runAppM,
  runWebM,
  liftApp,
  askConfig,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  askSessionHandle,
  flashErrors,
  flashSuccess,
  flashNotice,
  flashError,
  flashOldInput,
  mkRequestContext,
  acquireCoreResources,
  acquireExtensions,
  validateExtensionConfigs,
  hoistAppMToHandler,
  hoistWebMToHandler,
) where

import Control.Concurrent.STM (atomically, writeTVar)
import Control.Exception (Exception, try)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Reader (MonadReader, ReaderT (..), ask, asks, runReaderT)
import Crypto.Random (getRandomBytes)
import Data.Aeson (encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Database.Persist.Postgresql (createPostgresqlPool)
import Database.Persist.Sql (SqlBackend)
import Laravel.Auth (Principal)
import Laravel.Config (
  ConfigFingerprint,
  CoreConfig (..),
  PoolConfig (..),
  ServerConfig (..),
  computeConfigFingerprint,
 )
import Laravel.Config.Secret (exposeDatabaseUrl)
import Laravel.Core.Lifecycle (
  ResourceScope,
  ShutdownHandle,
  acquireInScope,
  newShutdownHandle,
  registerCleanup,
  requestShutdown,
 )
import Laravel.Extension (acquireExtensions, validateExtensionConfigs)
import Laravel.Services (Clock (..), Logger, Mailer, Storage, stderrJsonLogger)
import Laravel.Web.Session (
  SessionHandle,
  SessionStore (..),
  newInMemorySessionStore,
  putFlashError,
  putFlashErrors,
  putFlashNotice,
  putFlashOldInput,
  putFlashSuccess,
  resolveOrInitSession,
 )
import Network.HTTP.Types (hContentType)
import Network.Wai qualified as Wai
import Servant.Server (
  Handler,
  ServerError (..),
  err401,
  err403,
  err404,
  err409,
  err413,
  err422,
  err504,
 )
import System.IO (hFlush, stderr)

-- | Long-lived process resources owned by ResourceScope during startup.
data AppResources = AppResources
  { coreConfig :: !CoreConfig
  , configFingerprint :: !ConfigFingerprint
  , dbPool :: !(Maybe (Pool SqlBackend))
  , sessionStore :: !SessionStore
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
  , shutdown :: !ShutdownHandle
  , assetVersion :: !Text
  }

data RequestContext = RequestContext
  { requestId :: !Text
  , sessionHandle :: !SessionHandle
  , csrfToken :: !Text
  , requestDeadline :: !UTCTime
  , principal :: !(Maybe Principal)
  , clientIp :: !(Maybe Text)
  , isInertiaRequest :: !Bool
  , isHtmxRequest :: !Bool
  , rawRequest :: !Wai.Request
  }

data AppHttpError
  = NotFoundError !Text
  | ValidationError !(Map Text Text)
  | UnauthorizedError !Text
  | ForbiddenError !Text
  | ConflictError !Text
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

askAppEnv :: WebM AppEnv
askAppEnv = liftApp ask

askRequestContext :: WebM RequestContext
askRequestContext = ask

askWaiRequest :: WebM Wai.Request
askWaiRequest = asks (.rawRequest)

askSessionHandle :: WebM SessionHandle
askSessionHandle = asks (.sessionHandle)

flashErrors :: Map Text Text -> WebM ()
flashErrors errs = do
  sh <- askSessionHandle
  liftIO (putFlashErrors sh errs)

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

mkRequestContext :: AppEnv -> Wai.Request -> IO RequestContext
mkRequestContext env req = do
  (sh, csrf) <- resolveOrInitSession env.sessionStore env.config.sessionSecret req
  reqId <- resolveRequestId req
  now <- env.clock.nowUtc
  let hdrs = Wai.requestHeaders req
      deadline = addUTCTime env.config.server.requestTimeout now
      clientAddr = resolveClientIp env.config.server.trustProxyHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      isHtmx = lookup "HX-Request" hdrs == Just "true"
  pure
    RequestContext
      { requestId = reqId
      , sessionHandle = sh
      , csrfToken = csrf
      , requestDeadline = deadline
      , principal = Nothing
      , clientIp = clientAddr
      , isInertiaRequest = isInertia
      , isHtmxRequest = isHtmx
      , rawRequest = req
      }
  where
    resolveRequestId r =
      case lookup "X-Request-Id" (Wai.requestHeaders r) of
        Just raw ->
          let txt = T.strip (TE.decodeUtf8Lenient raw)
           in if T.null txt then generateRequestId else pure txt
        Nothing -> generateRequestId

    generateRequestId = do
      bytes <- getRandomBytes 16 :: IO ByteString
      pure (TE.decodeUtf8Lenient (convertToBase Base16 bytes))

    resolveClientIp trustProxy r =
      if trustProxy
        then case lookup "X-Forwarded-For" (Wai.requestHeaders r) of
          Just raw ->
            case T.splitOn "," (TE.decodeUtf8Lenient raw) of
              (firstIp : _) ->
                let trimmed = T.strip firstIp
                 in if T.null trimmed then Just (T.pack (show (Wai.remoteHost r))) else Just trimmed
              [] -> Just (T.pack (show (Wai.remoteHost r)))
          Nothing -> Just (T.pack (show (Wai.remoteHost r)))
        else Just (T.pack (show (Wai.remoteHost r)))

-- | Acquire long-lived core process resources and register LIFO cleanups on ResourceScope.
acquireCoreResources :: ResourceScope -> CoreConfig -> IO AppResources
acquireCoreResources scope cfg = do
  let logger = stderrJsonLogger cfg.logLevel
  registerCleanup scope "core.logger.flush" (hFlush stderr)
  pool <-
    acquireInScope
      scope
      "core.db-pool"
      (runNoLoggingT (createPostgresqlPool (exposeDatabaseUrl cfg.databaseUrl) cfg.pool.maxConnections))
      destroyAllResources
  sessions <-
    acquireInScope
      scope
      "core.session-store"
      newInMemorySessionStore
      (\store -> atomically (writeTVar store.sessionsVar Map.empty))
  shutdown <-
    acquireInScope
      scope
      "core.shutdown-handle"
      newShutdownHandle
      requestShutdown
  pure
    AppResources
      { coreConfig = cfg
      , configFingerprint = computeConfigFingerprint cfg
      , dbPool = Just pool
      , sessionStore = sessions
      , logger = logger
      , shutdown = shutdown
      , assetVersion = cfg.assetVersion
      }

{- | Servant hoisting seams consumed directly by Square 1.3 routing and Inertia.
Catches ONLY synchronous AppHttpError; SomeAsyncException propagates untouched.
-}
hoistAppMToHandler :: AppEnv -> AppM a -> Handler a
hoistAppMToHandler env action = do
  res <- liftIO (try @AppHttpError (runAppM env action))
  either (throwError . appHttpErrorToServerError) pure res

hoistWebMToHandler :: AppEnv -> RequestContext -> WebM a -> Handler a
hoistWebMToHandler env reqCtx action = do
  res <- liftIO (try @AppHttpError (runWebM env reqCtx action))
  either (throwError . appHttpErrorToServerError) pure res

appHttpErrorToServerError :: AppHttpError -> ServerError
appHttpErrorToServerError err =
  case err of
    NotFoundError msg -> jsonErr err404 (object ["error" .= msg])
    ValidationError fieldErrs -> jsonErr err422 (object ["errors" .= fieldErrs])
    UnauthorizedError msg -> jsonErr err401 (object ["error" .= msg])
    ForbiddenError msg -> jsonErr err403 (object ["error" .= msg])
    ConflictError msg -> jsonErr err409 (object ["error" .= msg])
    RequestTimeoutError _ -> jsonErr err504 (object ["error" .= ("Request timed out" :: Text)])
    PayloadTooLargeError lim ->
      jsonErr err413 (object ["error" .= ("Request body exceeds limit" :: Text), "maxBytes" .= lim])
  where
    jsonErr baseErr bodyVal =
      baseErr
        { errBody = encode bodyVal
        , errHeaders = [(hContentType, "application/json; charset=utf-8")]
        }
