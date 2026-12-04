module Http.Controllers.Posts (
  StoredPost (..),
  PostStore,
  seedPostId,
  newStarterPostStore,
  postApiShowUrl,
  index,
  edit,
  update,
  destroy,
  apiShow,
  apiPatch,
) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, stateTVar)
import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  applyPostEdits,
  mkPostTitle,
  unPostTitle,
 )
import Http.Requests.StorePost (
  PostDto,
  PostEditProps (..),
  PostsIndexItemDto (..),
  PostsIndexProps (..),
  UpdatePostInput,
  ValidatedPostPatch (..),
  toPostDto,
  validateUpdatePost,
 )
import Laravel.Contract (Patch (..), ViaContract (..))
import Laravel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  AppM,
  WebM,
  flashErrors,
  flashSuccess,
  liftApp,
 )
import Laravel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Laravel.Services (Clock (..))
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiLinks)
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)

data StoredPost = StoredPost
  { domainPost :: !DomainPost
  , embargoDate :: !(Maybe Day)
  , wordBudget :: !Int64
  , updatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

newtype PostStore = PostStore
  { postsVar :: TVar (Map PostId StoredPost)
  }

seedPostId :: PostId
seedPostId = PostId 9007199254740993

newStarterPostStore :: IO PostStore
newStarterPostStore = do
  let seedTitle =
        case mkPostTitle "Laravel Haskell Starter Post" of
          Right t -> t
          Left err -> error ("Invalid seed title: " <> show err)
      seedTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 36000)
      seedPost =
        StoredPost
          { domainPost =
              DomainPost
                { postId = seedPostId
                , authorId = UserId 42
                , title = seedTitle
                , subtitle = Just "Typed routing and contracts"
                , body = "Single-source contracts keep Haskell and TypeScript aligned."
                , status = Draft
                }
          , embargoDate = Just (fromGregorian 2026 12 10)
          , wordBudget = 9007199254740993
          , updatedAt = seedTime
          }
  PostStore <$> newTVarIO (Map.singleton seedPostId seedPost)

postApiShowUrl :: PostId -> Text
postApiShowUrl = apiLinks.posts.show

applyPatch :: Patch a -> Maybe a -> Maybe a
applyPatch Keep current = current
applyPatch Clear _ = Nothing
applyPatch (Set val) _ = Just val

lookupStoredPost :: PostStore -> PostId -> IO (Maybe StoredPost)
lookupStoredPost store pid = Map.lookup pid <$> readTVarIO store.postsVar

savePostPatch :: PostStore -> PostId -> ValidatedPostPatch -> AppM StoredPost
savePostPatch store pid vp = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc
  mUpdated <-
    liftIO $
      atomically $
        stateTVar store.postsVar $ \m ->
          case Map.lookup pid m of
            Nothing -> (Nothing, m)
            Just sp ->
              let dp = sp.domainPost
                  nextSub = applyPatch vp.validSubtitle dp.subtitle
                  nextEmbargo = applyPatch vp.validEmbargoDate sp.embargoDate
                  updatedDom =
                    (applyPostEdits vp.validTitle nextSub dp.body dp)
                      { status = vp.validStatus
                      }
                  nextStored =
                    sp
                      { domainPost = updatedDom
                      , embargoDate = nextEmbargo
                      , wordBudget = vp.validWordBudget
                      , updatedAt = now
                      }
               in (Just nextStored, Map.insert pid nextStored m)
  case mUpdated of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just sp -> pure sp

index :: PostStore -> Maybe Text -> WebM (Page "Posts/Index" PostsIndexProps)
index store mSearch = do
  postsMap <- liftIO (readTVarIO store.postsVar)
  let needle = fmap (T.toLower . T.strip) mSearch
      matches sp =
        case needle of
          Just q | not (T.null q) -> q `T.isInfixOf` T.toLower (unPostTitle sp.domainPost.title)
          _ -> True
      ordered = sortOn (\sp -> sp.domainPost.postId) (filter matches (Map.elems postsMap))
      items =
        [ PostsIndexItemDto
            { id = sp.domainPost.postId
            , title = unPostTitle sp.domainPost.title
            }
        | sp <- ordered
        ]
  pure (page PostsIndexProps {posts = items})

edit :: PostStore -> PostId -> WebM (Page "Posts/Edit" PostEditProps)
edit store pid = do
  mSp <- liftIO (lookupStoredPost store pid)
  case mSp of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just sp ->
      pure $
        page
          PostEditProps
            { post = toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt
            , submitUrl = webLinks.posts.update pid
            , indexUrl = webLinks.posts.index Nothing
            }

update :: PostStore -> PostId -> UpdatePostInput -> WebM BrowserAction
update store pid rawInput =
  case validateUpdatePost rawInput of
    Left fieldErrors -> do
      flashErrors fieldErrors
      redirectSeeOther (webLinks.posts.edit pid)
    Right vp -> do
      _ <- liftApp (savePostPatch store pid vp)
      flashSuccess "Post changes saved."
      redirectSeeOther (webLinks.posts.edit pid)

destroy :: PostStore -> PostId -> WebM BrowserAction
destroy store pid = do
  existed <-
    liftIO $
      atomically $ do
        m <- stateTVar store.postsVar $ \posts ->
          (Map.member pid posts, Map.delete pid posts)
        pure m
  if existed
    then do
      flashSuccess "Post deleted."
      redirectSeeOther (webLinks.posts.index Nothing)
    else liftIO (throwIO (NotFoundError "Post not found"))

apiShow :: PostStore -> PostId -> AppM (ViaContract PostDto)
apiShow store pid = do
  mSp <- liftIO (lookupStoredPost store pid)
  case mSp of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just sp ->
      pure (ViaContract (toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt))

apiPatch :: PostStore -> PostId -> ViaContract UpdatePostInput -> AppM (ViaContract PostDto)
apiPatch store pid (ViaContract rawInput) =
  case validateUpdatePost rawInput of
    Left fieldErrs -> liftIO (throwIO (ValidationError fieldErrs))
    Right vp -> do
      saved <- savePostPatch store pid vp
      pure (ViaContract (toPostDto saved.domainPost saved.embargoDate saved.wordBudget saved.updatedAt))
