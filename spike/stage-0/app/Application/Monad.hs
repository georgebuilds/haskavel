module Application.Monad
  ( PostSummary (..)
  , StoredPost (..)
  , PostStore (..)
  , AppHttpError (..)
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
  , lookupStoredPost
  , lookupPostOr404
  , upsertPost
  , savePostPatch
  , savePostPatchWithBody
  , listPostSummaries
  , pingDatabase
  , TxM
  , TxInfrastructureError (..)
  , PgConstraintError (..)
  , CapturedMail (..)
  , transaction
  , withSavepoint
  , runSql
  , runSqlStrictList
  , tryConstraint
  ) where

import Config (AppConfig)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, throwSTM, writeTVar)
import Control.Exception (Exception, throwIO)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ReaderT (..), ask, runReaderT)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist.Sql (Single (..), SqlBackend, rawSql, runSqlPool)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PostTitle
  , UserId (..)
  , applyPostEdits
  , mkPostTitle
  , unPostTitle
  )
import Framework.Contract (Patch (..))
import Framework.Data.Tx
  ( PgConstraintError (..)
  , TxInfrastructureError (..)
  , TxM
  , runSql
  , runSqlStrictList
  , runTxPool
  , tryConstraint
  , withSavepoint
  )
import Framework.Web.Session (SessionHandle (..), SessionStore (..), putFlashErrors, putFlashSuccess)

data PostSummary = PostSummary
  { postId :: PostId
  , title  :: Text
  }
  deriving stock (Eq, Show)

data StoredPost = StoredPost
  { domainPost  :: DomainPost
  , embargoDate :: Maybe Day
  , wordBudget  :: Int64
  , updatedAt   :: UTCTime
  }
  deriving stock (Eq, Show)

newtype PostStore = PostStore
  { postsVar :: TVar (Map PostId StoredPost)
  }

data AppHttpError
  = NotFoundError Text
  | ValidationError (Map Text Text)
  deriving stock (Eq, Show)

instance Exception AppHttpError

newSeededPostStore :: IO PostStore
newSeededPostStore = do
  let seedTitle :: Text -> PostTitle
      seedTitle raw =
        case mkPostTitle raw of
          Right t -> t
          Left _  -> error "unreachable: valid seed title"
      seedTime = UTCTime (fromGregorian 2026 12 3) (secondsToDiffTime 70200)
      seedDay = fromGregorian 2026 12 3
      post1 =
        StoredPost
          { domainPost =
              DomainPost
                { postId = PostId 1
                , authorId = UserId 1
                , title = seedTitle "Welcome to Laravel Haskell"
                , subtitle = Just "Stage 0 vertical slice"
                , body = "Initial Stage 0 seed body."
                , status = Draft
                }
          , embargoDate = Just seedDay
          , wordBudget = 1200
          , updatedAt = seedTime
          }
      postBig =
        StoredPost
          { domainPost =
              DomainPost
                { postId = PostId 9007199254740993
                , authorId = UserId 42
                , title = seedTitle "Stage 0 architecture proof"
                , subtitle = Just "Verified contracts"
                , body = "Initial 64-bit ID seed post body."
                , status = Published seedTime (UserId 7)
                }
          , embargoDate = Just seedDay
          , wordBudget = 9007199254740993
          , updatedAt = seedTime
          }
  PostStore <$> newTVarIO (Map.fromList [(PostId 1, post1), (PostId 9007199254740993, postBig)])

data AppResources = AppResources
  { config            :: AppConfig
  , configFingerprint :: ByteString
  , schemaFingerprint :: ByteString
  , dbPool            :: Pool SqlBackend
  , sessionStore      :: SessionStore
  , assetVersion      :: Text
  }

data CapturedMail = CapturedMail
  { mailTo             :: !Text
  , mailSubject        :: !Text
  , mailHtmlBody       :: !LazyByteString
  , mailTextBody       :: !Text
  , mailIdempotencyKey :: !Text
  }
  deriving stock (Eq, Show)

data AppEnv = AppEnv
  { config       :: AppConfig
  , dbPool       :: Maybe (Pool SqlBackend)
  , sessionStore :: SessionStore
  , postStore    :: PostStore
  , mailSink     :: TVar [CapturedMail]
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
  liftIO (putFlashErrors sh errs)

flashSuccess :: Text -> WebM ()
flashSuccess msg = do
  sh <- askSessionHandle
  liftIO (putFlashSuccess sh msg)

lookupStoredPost :: PostId -> AppM (Maybe StoredPost)
lookupStoredPost pid = do
  env <- ask
  posts <- liftIO (readTVarIO env.postStore.postsVar)
  pure (Map.lookup pid posts)

lookupPost :: PostId -> AppM (Maybe DomainPost)
lookupPost pid = fmap (.domainPost) <$> lookupStoredPost pid

lookupPostOr404 :: PostId -> WebM StoredPost
lookupPostOr404 pid = do
  mPost <- liftApp (lookupStoredPost pid)
  case mPost of
    Just sp -> pure sp
    Nothing -> liftIO (throwIO (NotFoundError ("Post not found: " <> T.pack (show pid.unPostId))))

upsertPost :: DomainPost -> AppM DomainPost
upsertPost post = do
  env <- ask
  now <- liftIO env.nowUtc
  liftIO . atomically $
    modifyTVar' env.postStore.postsVar $
      Map.alter
        ( \mOld ->
            Just $
              case mOld of
                Nothing  -> StoredPost post Nothing 1200 now
                Just old -> old { domainPost = post, updatedAt = now }
        )
        post.postId
  pure post

savePostPatch ::
  PostId ->
  PostTitle ->
  Patch Text ->
  Patch Day ->
  PostStatus ->
  Int64 ->
  AppM StoredPost
savePostPatch pid newTitle subPatch embargoPatch newStatus newBudget =
  savePostPatchWithBody pid newTitle subPatch embargoPatch newStatus newBudget Nothing

savePostPatchWithBody ::
  PostId ->
  PostTitle ->
  Patch Text ->
  Patch Day ->
  PostStatus ->
  Int64 ->
  Maybe Text ->
  AppM StoredPost
savePostPatchWithBody pid newTitle subPatch embargoPatch newStatus newBudget newBody = do
  env <- ask
  now <- liftIO env.nowUtc
  liftIO . atomically $ do
    posts <- readTVar env.postStore.postsVar
    existing <- maybe (throwSTM (NotFoundError "Post not found")) pure (Map.lookup pid posts)
    let original = existing.domainPost
        nextSub = applyPatch subPatch original.subtitle
        nextBody = maybe original.body id newBody
        updated =
          existing
            { domainPost = (applyPostEdits newTitle nextSub nextBody original) { status = newStatus }
            , embargoDate = applyPatch embargoPatch existing.embargoDate
            , wordBudget = newBudget
            , updatedAt = now
            }
    writeTVar env.postStore.postsVar (Map.insert pid updated posts)
    pure updated
  where
    applyPatch Keep existing = existing
    applyPatch Clear _ = Nothing
    applyPatch (Set value) _ = Just value

listPostSummaries :: AppM [PostSummary]
listPostSummaries = do
  env <- ask
  posts <- liftIO (readTVarIO env.postStore.postsVar)
  pure [PostSummary { postId = sp.domainPost.postId, title = unPostTitle sp.domainPost.title } | sp <- Map.elems posts]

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

transaction :: TxM (Either e a) -> AppM (Either e a)
transaction txAction = do
  env <- ask
  case env.dbPool of
    Nothing   -> liftIO (throwIO MissingDatabasePool)
    Just pool -> liftIO (runTxPool pool txAction)
