module Application.Monad
  ( PostSummary (..)
  , PostStore (..)
  , newSeededPostStore
  , AppResources (..)
  , AppEnv (..)
  , AppM (..)
  , WebM (..)
  , runAppM
  , runWebM
  , liftApp
  , askSessionHandle
  , flashErrors
  , flashSuccess
  , lookupPost
  , upsertPost
  , listPostSummaries
  , pingDatabase
  ) where

import Config (AppConfig)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..), ask, runReaderT)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql, runSqlPool)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PostTitle
  , UserId (..)
  , mkPostTitle
  , unPostTitle
  )
import Framework.Web.Session (SessionData (..), SessionHandle (..), SessionStore (..))

data PostSummary = PostSummary
  { postId :: PostId
  , title  :: Text
  }
  deriving stock (Eq, Show)

newtype PostStore = PostStore
  { postsVar :: TVar (Map PostId DomainPost)
  }

newSeededPostStore :: IO PostStore
newSeededPostStore = do
  let seedTitle :: PostTitle
      seedTitle =
        case mkPostTitle "Welcome to Laravel Haskell" of
          Right t -> t
          Left _  -> error "unreachable: valid seed title"
      seedPost =
        DomainPost
          { postId = PostId 1
          , authorId = UserId 1
          , title = seedTitle
          , subtitle = Just "Stage 0 vertical slice"
          , body = "Initial Stage 0 seed body."
          , status = Draft
          }
  PostStore <$> newTVarIO (Map.singleton (PostId 1) seedPost)

data AppResources = AppResources
  { config            :: AppConfig
  , configFingerprint :: ByteString
  , schemaFingerprint :: ByteString
  , dbPool            :: Pool SqlBackend
  , sessionStore      :: SessionStore
  , assetVersion      :: Text
  }

data AppEnv = AppEnv
  { config       :: AppConfig
  , dbPool       :: Maybe (Pool SqlBackend)
  , sessionStore :: SessionStore
  , postStore    :: PostStore
  , assetVersion :: Text
  , nowUtc       :: IO UTCTime
  }

newtype AppM a = AppM { unAppM :: ReaderT AppEnv IO a }
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadReader AppEnv)

newtype WebM a = WebM { unWebM :: ReaderT SessionHandle AppM a }
  deriving newtype (Functor, Applicative, Monad, MonadIO)

runAppM :: AppEnv -> AppM a -> IO a
runAppM env action = runReaderT action.unAppM env

runWebM :: AppEnv -> SessionHandle -> WebM a -> IO a
runWebM env session action = runAppM env (runReaderT action.unWebM session)

liftApp :: AppM a -> WebM a
liftApp action = WebM (ReaderT (\_ -> action))

askSessionHandle :: WebM SessionHandle
askSessionHandle = WebM ask

flashErrors :: Map Text Text -> WebM ()
flashErrors errs = do
  sh <- askSessionHandle
  liftIO . atomically $
    modifyTVar' sh.store.sessionsVar $
      Map.adjust (\sd -> sd { pendingErrors = errs }) sh.sessionId

flashSuccess :: Text -> WebM ()
flashSuccess msg = do
  sh <- askSessionHandle
  liftIO . atomically $
    modifyTVar' sh.store.sessionsVar $
      Map.adjust (\sd -> sd { flashBanner = Just msg, pendingErrors = Map.empty }) sh.sessionId

lookupPost :: PostId -> AppM (Maybe DomainPost)
lookupPost pid = do
  env <- ask
  posts <- liftIO (readTVarIO env.postStore.postsVar)
  pure (Map.lookup pid posts)

upsertPost :: DomainPost -> AppM DomainPost
upsertPost post = do
  env <- ask
  liftIO . atomically $
    modifyTVar' env.postStore.postsVar (Map.insert post.postId post)
  pure post

listPostSummaries :: AppM [PostSummary]
listPostSummaries = do
  env <- ask
  posts <- liftIO (readTVarIO env.postStore.postsVar)
  pure [PostSummary { postId = p.postId, title = unPostTitle p.title } | p <- Map.elems posts]

pingDatabase :: AppM Int
pingDatabase = do
  env <- ask
  case env.dbPool of
    Nothing -> pure 0
    Just pool -> liftIO $ do
      rows <- runSqlPool (rawSql "SELECT 1" [] :: ReaderT SqlBackend IO [Single Int]) pool
      case rows of
        Single n : _ -> pure n
        []           -> pure 0
