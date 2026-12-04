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
  askRequestContext,
  flashErrors,
  flashSuccess,
) where

import Control.Monad.Except (ExceptT (..), MonadError, runExceptT)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..), asks, runReaderT)
import Data.IORef (IORef, modifyIORef')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Laravel.Auth (Principal)
import Laravel.Config (CoreConfig)
import Laravel.Extension (ExtensionRegistry)
import Laravel.Services (Clock, Logger, Mailer, Storage)
import Laravel.Web.Session (FlashBag (..), SessionHandle)

data AppResources = AppResources
  { resClock :: !Clock
  , resLogger :: !Logger
  , resMailer :: !Mailer
  , resStorage :: !Storage
  }

data AppEnv = AppEnv
  { appConfig :: !CoreConfig
  , appResources :: !AppResources
  , appExtensions :: !ExtensionRegistry
  }

data RequestContext = RequestContext
  { reqId :: !Text
  , reqPrincipal :: !(Maybe Principal)
  , reqSession :: !(Maybe SessionHandle)
  , reqFlashRef :: !(Maybe (IORef FlashBag))
  }

data AppHttpError
  = NotFoundError !Text
  | ValidationError !(Map Text [Text])
  | ForbiddenError !Text
  | InternalAppError !Text
  deriving stock (Eq, Show)

newtype AppM a = AppM
  { unAppM :: ReaderT AppEnv (ExceptT AppHttpError IO) a
  }
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader AppEnv
    , MonadError AppHttpError
    )

newtype WebM a = WebM
  { unWebM :: ReaderT (AppEnv, RequestContext) (ExceptT AppHttpError IO) a
  }
  deriving newtype
    ( Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadReader (AppEnv, RequestContext)
    , MonadError AppHttpError
    )

runAppM :: AppEnv -> AppM a -> IO (Either AppHttpError a)
runAppM env action =
  runExceptT (runReaderT action.unAppM env)

runWebM :: AppEnv -> RequestContext -> WebM a -> IO (Either AppHttpError a)
runWebM env reqCtx action =
  runExceptT (runReaderT action.unWebM (env, reqCtx))

liftApp :: AppM a -> WebM a
liftApp action =
  WebM $
    ReaderT $ \(env, _reqCtx) ->
      runReaderT action.unAppM env

askConfig :: AppM CoreConfig
askConfig = asks (.appConfig)

askRequestContext :: WebM RequestContext
askRequestContext = asks snd

flashErrors :: Map Text [Text] -> WebM ()
flashErrors errs = do
  reqCtx <- askRequestContext
  case reqCtx.reqFlashRef of
    Nothing -> pure ()
    Just ref ->
      liftIO $
        modifyIORef' ref $ \bag ->
          bag {flashErrors = Map.unionWith (<>) bag.flashErrors errs}

flashSuccess :: Text -> WebM ()
flashSuccess msg = do
  reqCtx <- askRequestContext
  case reqCtx.reqFlashRef of
    Nothing -> pure ()
    Just ref ->
      liftIO $
        modifyIORef' ref $ \bag ->
          bag {flashNotice = Just msg}
