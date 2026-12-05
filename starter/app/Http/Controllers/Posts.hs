module Http.Controllers.Posts (
  StoredPost (..),
  PostStore,
  StarterViewRuntime (..),
  defaultStarterViewRuntime,
  seedPostId,
  newStarterPostStore,
  postApiShowUrl,
  index,
  create,
  store,
  edit,
  update,
  destroy,
  htmlIndex,
  htmlCreate,
  htmlStore,
  htmlEdit,
  htmlUpdate,
  apiShow,
  apiPatch,
) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, stateTVar)
import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (Day, UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Database.Persist (Entity (..), delete, get, insert, replace, selectFirst)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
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
  CreatePostInput,
  PaginationMetaDto (..),
  PostCreateProps (..),
  PostDto (..),
  PostEditProps (..),
  PostsIndexFiltersDto (..),
  PostsIndexItemDto (..),
  PostsIndexProps (..),
  UpdatePostInput,
  ValidatedCreatePost (..),
  ValidatedPostPatch (..),
  decodeCreatePostForm,
  decodeUpdatePostForm,
  parseUrlEncodedForm,
  toPostDto,
  validateCreatePost,
  validateUpdatePost,
 )
import Laravel.Auth (Principal (..))
import Laravel.Auth.Password (emptyPasswordHash)
import Laravel.Config (AppEnvMode (Production), CoreConfig (..))
import Laravel.Contract (Patch (..), ViaContract (..))
import Laravel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  AppM,
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  flashErrors,
  flashOldInput,
  flashSuccess,
  liftApp,
  requireAuthenticatedApi,
  requireAuthenticatedBrowser,
  requireAuthenticatedWeb,
  requireVerifiedBrowser,
  requireVerifiedWeb,
 )
import Laravel.Data (
  OffsetPage (..),
  OffsetParams (..),
  TxM,
  defaultOffsetParams,
  requireFound,
  runSql,
  transaction,
 )
import Laravel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Laravel.Services (Clock (..))
import Laravel.Views (
  HtmlResponse (..),
  ViteConfig,
  ViteManifest,
  defaultDevViteConfig,
  emptyFlashBanner,
  flashBannerFromBag,
  htmxOrRedirectResponse,
  renderHtmlResponse,
  renderHtmxOrLayout,
  renderNotFoundHtmlResponse,
 )
import Laravel.Web.Session (
  FlashBag (..),
  checkRequestOrFormCsrf,
  popFlashBag,
  sessionSetCookieHeadersFromHandle,
 )
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (
  PostRecord (..),
  PostRecordId,
  PostWithAuthor (..),
  listPostsOffset,
  loadAuthorsForPosts,
  postRecordToDomain,
  postsSearchTitleScope,
 )
import Network.HTTP.Types (Header, mkStatus, status200, status422)
import Network.Wai qualified as Wai
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiLinks)
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
 )
import Text.Blaze.Html5 qualified as H
import Text.Read (readMaybe)
import Views.Posts (
  NotFoundViewModel (..),
  PostCreateViewModel (..),
  PostEditViewModel (..),
  PostSummaryRow (..),
  PostsIndexViewModel (..),
  renderCreatePost,
  renderCreatePostFragment,
  renderEditPost,
  renderEditPostDevReload,
  renderEditPostFragment,
  renderNotFoundPost,
  renderNotFoundPostFragment,
  renderPostsIndex,
  renderPostsIndexFragment,
 )

data StarterViewRuntime = StarterViewRuntime
  { viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  , devRuntimeTemplates :: !Bool
  , runtimeEditTemplatePath :: !FilePath
  , postsPerPage :: !Int
  }
  deriving stock (Eq, Show)

defaultStarterViewRuntime :: StarterViewRuntime
defaultStarterViewRuntime =
  StarterViewRuntime
    { viteConfig = defaultDevViteConfig
    , viteManifest = Nothing
    , devRuntimeTemplates = False
    , runtimeEditTemplatePath = "resources/views/posts/edit-runtime.hamlet"
    , postsPerPage = 20
    }

data StoredPost = StoredPost
  { domainPost :: !DomainPost
  , authorName :: !Text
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
          , authorName = "Starter Author"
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

applyBodyPatch :: Patch Text -> Text -> Text
applyBodyPatch Keep current = current
applyBodyPatch Clear _ = ""
applyBodyPatch (Set val) _ = val

statusFields :: PostStatus -> (Text, Maybe UTCTime, Maybe UTCTime, Maybe AccountRecordId)
statusFields st =
  case st of
    Draft -> ("Draft", Nothing, Nothing, Nothing)
    Scheduled schedAt -> ("Scheduled", Just schedAt, Nothing, Nothing)
    Published pubAt revId -> ("Published", Nothing, Just pubAt, Just (toSqlKey revId.unUserId))

postRecordToDto :: Entity PostRecord -> PostDto
postRecordToDto (Entity key rec) =
  let fallbackDom =
        DomainPost
          { postId = PostId (fromSqlKey key)
          , authorId = UserId (fromSqlKey (postRecordAuthorId rec))
          , title = either (const fallbackTitle) id (mkPostTitle (postRecordTitle rec))
          , subtitle = postRecordSubtitle rec
          , body = postRecordBody rec
          , status = Draft
          }
      fallbackTitle =
        case mkPostTitle "Untitled" of
          Right t -> t
          Left _ -> error "Unreachable: valid fallback title"
      dom = either (const fallbackDom) id (postRecordToDomain key rec)
   in toPostDto dom (postRecordEmbargoDate rec) (postRecordWordBudget rec) (postRecordUpdatedAt rec)

postWithAuthorToIndexItem :: PostWithAuthor -> PostsIndexItemDto
postWithAuthorToIndexItem pwa =
  let dto = postRecordToDto pwa.postEntity
   in PostsIndexItemDto
        { id = dto.id
        , title = dto.title
        , subtitle = dto.subtitle
        , authorName = accountRecordDisplayName (entityVal pwa.postAuthor)
        , status = dto.status
        , wordBudget = dto.wordBudget
        , updatedAt = dto.updatedAt
        }

normalizeSearch :: Maybe Text -> Maybe Text
normalizeSearch mSearch =
  case fmap T.strip mSearch of
    Just q | not (T.null q) -> Just q
    _ -> Nothing

-- * Unified persistence service helpers (PostgreSQL when dbPool present, in-memory fallback otherwise)

resolveOrCreateDefaultAuthorTx :: Maybe Principal -> UTCTime -> TxM AccountRecordId
resolveOrCreateDefaultAuthorTx mPrincipal now = do
  mByPrincipal <-
    case mPrincipal >>= (.principalAccountId) of
      Just uid -> do
        let key = toSqlKey uid
        mAcct <- runSql (get key)
        pure (fmap (const key) mAcct)
      Nothing ->
        case mPrincipal >>= (\p -> readMaybe @Int64 (T.unpack p.principalId)) of
          Just uid -> do
            let key = toSqlKey uid
            mAcct <- runSql (get key)
            pure (fmap (const key) mAcct)
          Nothing -> pure Nothing
  case mByPrincipal of
    Just k -> pure k
    Nothing -> do
      mFirst <- runSql (selectFirst [] [])
      case mFirst of
        Just (Entity k _) -> pure k
        Nothing ->
          runSql $
            insert
              AccountRecord
                { accountRecordEmail = "author@example.test"
                , accountRecordDisplayName = "Starter Author"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }

loadPostsPageService ::
  PostStore ->
  Int ->
  Maybe Text ->
  Maybe Int ->
  AppM PostsIndexProps
loadPostsPageService postStore perPage rawSearch mPage = do
  let mSearch = normalizeSearch rawSearch
      reqPage = max 1 (fromMaybe 1 mPage)
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let scopes = [postsSearchTitleScope q | Just q <- [mSearch]]
              params =
                defaultOffsetParams
                  { offsetPage = reqPage
                  , offsetPerPage = perPage
                  }
          offsetRes <- listPostsOffset scopes params
          authorsRes <- loadAuthorsForPosts offsetRes.items
          pure $ fmap (\withAuthors -> (offsetRes, withAuthors)) authorsRes
      case res of
        Left err -> liftIO (throwIO err)
        Right (offsetRes, withAuthors) ->
          pure
            PostsIndexProps
              { posts = map postWithAuthorToIndexItem withAuthors
              , pagination =
                  PaginationMetaDto
                    { currentPage = offsetRes.currentPage
                    , perPage = offsetRes.perPage
                    , totalCount = offsetRes.totalCount
                    , totalPages = offsetRes.totalPages
                    , hasNextPage = offsetRes.hasNextPage
                    , hasPrevPage = offsetRes.hasPrevPage
                    }
              , filters = PostsIndexFiltersDto {search = mSearch}
              }
    Nothing -> do
      postsMap <- liftIO (readTVarIO postStore.postsVar)
      let needle = fmap T.toLower mSearch
          matches sp =
            case needle of
              Just q -> q `T.isInfixOf` T.toLower (unPostTitle sp.domainPost.title)
              Nothing -> True
          ordered =
            sortOn
              (\sp -> (Down sp.updatedAt, Down sp.domainPost.postId))
              (filter matches (Map.elems postsMap))
          totalCnt = fromIntegral (length ordered) :: Int64
          safePerPage = max 1 perPage
          totalPgs =
            if totalCnt <= 0
              then 0
              else fromIntegral ((totalCnt + fromIntegral safePerPage - 1) `div` fromIntegral safePerPage)
          slice = take safePerPage (drop ((reqPage - 1) * safePerPage) ordered)
          items =
            [ PostsIndexItemDto
                { id = sp.domainPost.postId
                , title = unPostTitle sp.domainPost.title
                , subtitle = sp.domainPost.subtitle
                , authorName = sp.authorName
                , status = sp.domainPost.status
                , wordBudget = sp.wordBudget
                , updatedAt = sp.updatedAt
                }
            | sp <- slice
            ]
      pure
        PostsIndexProps
          { posts = items
          , pagination =
              PaginationMetaDto
                { currentPage = reqPage
                , perPage = safePerPage
                , totalCount = totalCnt
                , totalPages = totalPgs
                , hasNextPage = reqPage < totalPgs
                , hasPrevPage = reqPage > 1
                }
          , filters = PostsIndexFiltersDto {search = mSearch}
          }

loadPostByIdService :: PostStore -> PostId -> AppM (Maybe PostDto)
loadPostByIdService postStore pid = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let key :: PostRecordId
              key = toSqlKey pid.unPostId
          mRec <- runSql (get key)
          pure (Right @AppHttpError (fmap (postRecordToDto . Entity key) mRec))
      case res of
        Left err -> liftIO (throwIO err)
        Right mDto -> pure mDto
    Nothing -> do
      mSp <- liftIO (Map.lookup pid <$> readTVarIO postStore.postsVar)
      pure (fmap (\sp -> toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt) mSp)

requirePostByIdService :: PostStore -> PostId -> AppM PostDto
requirePostByIdService postStore pid = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let key :: PostRecordId
              key = toSqlKey pid.unPostId
          mRec <- runSql (get key)
          found <- requireFound "Post not found" mRec
          pure (fmap (postRecordToDto . Entity key) found)
      case res of
        Left err -> liftIO (throwIO err)
        Right dto -> pure dto
    Nothing -> do
      mDto <- loadPostByIdService postStore pid
      case mDto of
        Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
        Just dto -> pure dto

createPostService :: PostStore -> Maybe Principal -> ValidatedCreatePost -> AppM PostDto
createPostService postStore mPrincipal vc = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          authorKey <- resolveOrCreateDefaultAuthorTx mPrincipal now
          let newRec =
                PostRecord
                  { postRecordAuthorId = authorKey
                  , postRecordTitle = unPostTitle vc.validTitle
                  , postRecordSubtitle = vc.validSubtitle
                  , postRecordEditorId = Nothing
                  , postRecordBody = vc.validBody
                  , postRecordStatusTag = "Draft"
                  , postRecordScheduledFor = Nothing
                  , postRecordPublishedAt = Nothing
                  , postRecordReviewerId = Nothing
                  , postRecordEmbargoDate = vc.validEmbargoDate
                  , postRecordWordBudget = vc.validWordBudget
                  , postRecordUpdatedAt = now
                  }
          newKey <- runSql (insert newRec)
          pure (Right @AppHttpError (postRecordToDto (Entity newKey newRec)))
      case res of
        Left err -> liftIO (throwIO err)
        Right dto -> pure dto
    Nothing ->
      liftIO . atomically $
        stateTVar postStore.postsVar $ \m ->
          let nextIdNum =
                case Map.lookupMax m of
                  Nothing -> 1
                  Just (PostId maxId, _) -> maxId + 1
              pid = PostId nextIdNum
              dom =
                DomainPost
                  { postId = pid
                  , authorId = UserId 42
                  , title = vc.validTitle
                  , subtitle = vc.validSubtitle
                  , body = vc.validBody
                  , status = Draft
                  }
              stored =
                StoredPost
                  { domainPost = dom
                  , authorName = "Starter Author"
                  , embargoDate = vc.validEmbargoDate
                  , wordBudget = vc.validWordBudget
                  , updatedAt = now
                  }
           in (toPostDto dom vc.validEmbargoDate vc.validWordBudget now, Map.insert pid stored m)

savePostPatchService :: PostStore -> PostId -> ValidatedPostPatch -> AppM PostDto
savePostPatchService postStore pid vp = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let key :: PostRecordId
              key = toSqlKey pid.unPostId
          mRec <- runSql (get key)
          found <- requireFound "Post not found" mRec
          case found of
            Left err -> pure (Left err)
            Right existing -> do
              let (stTag, schedFor, pubAt, revId) = statusFields vp.validStatus
                  updatedRec =
                    existing
                      { postRecordTitle = unPostTitle vp.validTitle
                      , postRecordSubtitle = applyPatch vp.validSubtitle (postRecordSubtitle existing)
                      , postRecordBody = applyBodyPatch vp.validBody (postRecordBody existing)
                      , postRecordStatusTag = stTag
                      , postRecordScheduledFor = schedFor
                      , postRecordPublishedAt = pubAt
                      , postRecordReviewerId = revId
                      , postRecordEmbargoDate = applyPatch vp.validEmbargoDate (postRecordEmbargoDate existing)
                      , postRecordWordBudget = vp.validWordBudget
                      , postRecordUpdatedAt = now
                      }
              runSql (replace key updatedRec)
              pure (Right (postRecordToDto (Entity key updatedRec)))
      case res of
        Left err -> liftIO (throwIO err)
        Right dto -> pure dto
    Nothing -> do
      mUpdated <-
        liftIO $
          atomically $
            stateTVar postStore.postsVar $ \m ->
              case Map.lookup pid m of
                Nothing -> (Nothing, m)
                Just sp ->
                  let dp = sp.domainPost
                      nextSub = applyPatch vp.validSubtitle dp.subtitle
                      nextEmbargo = applyPatch vp.validEmbargoDate sp.embargoDate
                      nextBody = applyBodyPatch vp.validBody dp.body
                      editedDom = applyPostEdits vp.validTitle nextSub nextBody dp
                      updatedDom =
                        DomainPost
                          { postId = editedDom.postId
                          , authorId = editedDom.authorId
                          , title = editedDom.title
                          , subtitle = editedDom.subtitle
                          , body = editedDom.body
                          , status = vp.validStatus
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
        Just sp -> pure (toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt)

deletePostService :: PostStore -> PostId -> AppM Bool
deletePostService postStore pid = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let key :: PostRecordId
              key = toSqlKey pid.unPostId
          mRec <- runSql (get key)
          found <- requireFound "Post not found" mRec
          case found of
            Left err -> pure (Left err)
            Right _ -> do
              runSql (delete key)
              pure (Right True)
      case res of
        Left (NotFoundError _) -> pure False
        Left err -> liftIO (throwIO err)
        Right ok -> pure ok
    Nothing ->
      liftIO . atomically $
        stateTVar postStore.postsVar $ \posts ->
          (Map.member pid posts, Map.delete pid posts)

-- * Inertia / Vue 3 WebM handlers

index ::
  PostStore ->
  StarterViewRuntime ->
  Maybe Text ->
  Maybe Int ->
  WebM (Page "Posts/Index" PostsIndexProps)
index postStore viewRt mSearch mPage = do
  _ <- requireAuthenticatedBrowser webLinks.auth.loginPage
  props <- liftApp (loadPostsPageService postStore viewRt.postsPerPage mSearch mPage)
  pure (page props)

create :: WebM (Page "Posts/Create" PostCreateProps)
create = do
  _ <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  pure $
    page
      PostCreateProps
        { defaultWordBudget = 1200
        , defaultStatus = Draft
        }

store :: PostStore -> CreatePostInput -> WebM BrowserAction
store postStore rawInput = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  case validateCreatePost rawInput of
    Left fieldErrors -> do
      flashErrors fieldErrors
      redirectSeeOther webLinks.posts.create
    Right vc -> do
      created <- liftApp (createPostService postStore (Just principal) vc)
      flashSuccess "Post created."
      redirectSeeOther (webLinks.posts.edit created.id)

edit :: PostStore -> PostId -> WebM (Page "Posts/Edit" PostEditProps)
edit postStore pid = do
  _ <- requireAuthenticatedBrowser webLinks.auth.loginPage
  dto <- liftApp (requirePostByIdService postStore pid)
  pure $
    page
      PostEditProps
        { post = dto
        , submitUrl = webLinks.posts.update pid
        , indexUrl = webLinks.posts.index Nothing Nothing
        }

update :: PostStore -> PostId -> UpdatePostInput -> WebM BrowserAction
update postStore pid rawInput = do
  _ <- requireAuthenticatedBrowser webLinks.auth.loginPage
  case validateUpdatePost rawInput of
    Left fieldErrors -> do
      flashErrors fieldErrors
      redirectSeeOther (webLinks.posts.edit pid)
    Right vp -> do
      _ <- liftApp (savePostPatchService postStore pid vp)
      flashSuccess "Post changes saved."
      redirectSeeOther (webLinks.posts.edit pid)

destroy :: PostStore -> PostId -> WebM BrowserAction
destroy postStore pid = do
  _ <- requireAuthenticatedBrowser webLinks.auth.loginPage
  existed <- liftApp (deletePostService postStore pid)
  if existed
    then do
      flashSuccess "Post deleted."
      redirectSeeOther (webLinks.posts.index Nothing Nothing)
    else liftIO (throwIO (NotFoundError "Post not found"))

-- * Server HTML / HTMX Companion WebM handlers

webCookieHeaders :: WebM [Header]
webCookieHeaders = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  liftIO (sessionSetCookieHeadersFromHandle (env.config.appEnv == Production) reqCtx.sessionHandle)

currentHtmlPath :: Wai.Request -> Text
currentHtmlPath req = TE.decodeUtf8Lenient (Wai.rawPathInfo req <> Wai.rawQueryString req)

flatFieldErrorsFromBag :: FlashBag -> Map Text Text
flatFieldErrorsFromBag bag =
  Map.fromList
    [ (Key.toText k, msg)
    | (k, String msg) <- KM.toList bag.pendingErrors
    ]

formatUtcIso :: UTCTime -> Text
formatUtcIso = T.pack . iso8601Show

formatDayIso :: Maybe Day -> Text
formatDayIso = maybe "" (T.pack . iso8601Show)

htmlIndex ::
  PostStore ->
  StarterViewRuntime ->
  Maybe Text ->
  Maybe Int ->
  WebM HtmlResponse
htmlIndex postStore viewRt mSearch mPage = do
  reqCtx <- askRequestContext
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage (currentHtmlPath reqCtx.rawRequest)
  case authChk of
    Left loginPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs loginPath)
    Right _ -> do
      cookieHdrs <- webCookieHeaders
      (bag, csrf) <- liftIO (popFlashBag reqCtx.sessionHandle)
      props <- liftApp (loadPostsPageService postStore viewRt.postsPerPage mSearch mPage)
      let rows =
            [ PostSummaryRow
                { postId = item.id
                , title = item.title
                , subtitle = item.subtitle
                , authorName = item.authorName
                , status = item.status
                , wordBudget = item.wordBudget
                , updatedAtText = formatUtcIso item.updatedAt
                }
            | item <- props.posts
            ]
          vm =
            PostsIndexViewModel
              { posts = rows
              , searchQuery = props.filters.search
              , currentPage = props.pagination.currentPage
              , totalPages = props.pagination.totalPages
              , totalCount = props.pagination.totalCount
              , hasPrevPage = props.pagination.hasPrevPage
              , hasNextPage = props.pagination.hasNextPage
              , csrfToken = csrf
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookieHdrs
          (renderPostsIndex vm)
          (renderPostsIndexFragment vm)

htmlCreate :: StarterViewRuntime -> WebM HtmlResponse
htmlCreate viewRt = do
  reqCtx <- askRequestContext
  authChk <-
    requireVerifiedWeb
      webLinks.htmlAuth.loginPage
      webLinks.htmlAuth.verifyNotice
      (currentHtmlPath reqCtx.rawRequest)
  case authChk of
    Left redirPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs redirPath)
    Right _ -> do
      cookieHdrs <- webCookieHeaders
      (bag, csrf) <- liftIO (popFlashBag reqCtx.sessionHandle)
      let old = bag.oldInput
          vm =
            PostCreateViewModel
              { titleText = fromMaybe "" (Map.lookup "title" old)
              , subtitleText = fromMaybe "" (Map.lookup "subtitle" old)
              , embargoDateText = fromMaybe "" (Map.lookup "embargoDate" old)
              , wordBudgetText = fromMaybe "1200" (Map.lookup "wordBudget" old)
              , bodyText = fromMaybe "" (Map.lookup "body" old)
              , csrfToken = csrf
              , fieldErrors = flatFieldErrorsFromBag bag
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookieHdrs
          (renderCreatePost vm)
          (renderCreatePostFragment vm)

htmlCsrfFailure :: [Header] -> HtmlResponse
htmlCsrfFailure cookieHdrs =
  renderHtmlResponse
    (mkStatus 419 "Page Expired")
    cookieHdrs
    (H.p "CSRF token mismatch (419 Page Expired).")

htmlStore :: PostStore -> StarterViewRuntime -> WebM HtmlResponse
htmlStore postStore viewRt = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  authChk <-
    requireVerifiedWeb
      webLinks.htmlAuth.loginPage
      webLinks.htmlAuth.verifyNotice
      (currentHtmlPath rawReq)
  case authChk of
    Left redirPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs redirPath)
    Right principal -> do
      cookieHdrs <- webCookieHeaders
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then pure (htmlCsrfFailure cookieHdrs)
        else case decodeCreatePostForm form >>= validateCreatePost of
          Left fieldErrs ->
            if reqCtx.isHtmxRequest
              then
                let vm =
                      PostCreateViewModel
                        { titleText = fromMaybe "" (Map.lookup "title" form)
                        , subtitleText = fromMaybe "" (Map.lookup "subtitle" form)
                        , embargoDateText = fromMaybe "" (Map.lookup "embargoDate" form)
                        , wordBudgetText = fromMaybe "" (Map.lookup "wordBudget" form)
                        , bodyText = fromMaybe "" (Map.lookup "body" form)
                        , csrfToken = reqCtx.csrfToken
                        , fieldErrors = fieldErrs
                        , flashBanner = emptyFlashBanner
                        , viteConfig = viewRt.viteConfig
                        , viteManifest = viewRt.viteManifest
                        }
                 in pure $
                      renderHtmlResponse status422 cookieHdrs (renderCreatePostFragment vm)
              else do
                flashErrors fieldErrs
                flashOldInput form
                pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
          Right vc -> do
            created <- liftApp (createPostService postStore (Just principal) vc)
            flashSuccess "Post created."
            pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit created.id))

htmlEdit :: PostStore -> StarterViewRuntime -> PostId -> WebM HtmlResponse
htmlEdit postStore viewRt pid = do
  reqCtx <- askRequestContext
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage (currentHtmlPath reqCtx.rawRequest)
  case authChk of
    Left loginPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs loginPath)
    Right _ -> do
      cookieHdrs <- webCookieHeaders
      mDto <- liftApp (loadPostByIdService postStore pid)
      case mDto of
        Nothing ->
          let nfVm =
                NotFoundViewModel
                  { message = "Post not found"
                  , viteConfig = viewRt.viteConfig
                  , viteManifest = viewRt.viteManifest
                  }
           in pure $
                renderNotFoundHtmlResponse
                  reqCtx.isHtmxRequest
                  cookieHdrs
                  (renderNotFoundPost nfVm)
                  (renderNotFoundPostFragment nfVm)
        Just dto -> do
          (bag, csrf) <- liftIO (popFlashBag reqCtx.sessionHandle)
          let old = bag.oldInput
              vm =
                PostEditViewModel
                  { postId = dto.id
                  , titleText = fromMaybe dto.title (Map.lookup "title" old)
                  , subtitleText = fromMaybe (fromMaybe "" dto.subtitle) (Map.lookup "subtitle" old)
                  , embargoDateText = fromMaybe (formatDayIso dto.embargoDate) (Map.lookup "embargoDate" old)
                  , wordBudgetText = fromMaybe (T.pack (show dto.wordBudget)) (Map.lookup "wordBudget" old)
                  , bodyText = fromMaybe dto.body (Map.lookup "body" old)
                  , status = dto.status
                  , csrfToken = csrf
                  , fieldErrors = flatFieldErrorsFromBag bag
                  , flashBanner = flashBannerFromBag bag
                  , viteConfig = viewRt.viteConfig
                  , viteManifest = viewRt.viteManifest
                  }
          if viewRt.devRuntimeTemplates
            then do
              rtHtml <- liftIO (renderEditPostDevReload viewRt.runtimeEditTemplatePath vm)
              pure (renderHtmlResponse status200 cookieHdrs rtHtml)
            else
              pure $
                renderHtmxOrLayout
                  reqCtx.isHtmxRequest
                  status200
                  cookieHdrs
                  (renderEditPost vm)
                  (renderEditPostFragment vm)

htmlUpdate :: PostStore -> StarterViewRuntime -> PostId -> WebM HtmlResponse
htmlUpdate postStore viewRt pid = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage (currentHtmlPath rawReq)
  case authChk of
    Left loginPath -> do
      cookieHdrs <- webCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs loginPath)
    Right _ -> do
      cookieHdrs <- webCookieHeaders
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then pure (htmlCsrfFailure cookieHdrs)
        else do
          let overrideMethod = T.toUpper (T.strip (fromMaybe "PUT" (Map.lookup "_method" form)))
          if overrideMethod == "DELETE"
            then do
              existed <- liftApp (deletePostService postStore pid)
              if existed
                then do
                  flashSuccess "Post deleted."
                  pure
                    ( htmxOrRedirectResponse
                        reqCtx.isHtmxRequest
                        cookieHdrs
                        (webLinks.htmlPosts.index Nothing Nothing)
                    )
                else
                  let nfVm =
                        NotFoundViewModel
                          { message = "Post not found"
                          , viteConfig = viewRt.viteConfig
                          , viteManifest = viewRt.viteManifest
                          }
                   in pure $
                        renderNotFoundHtmlResponse
                          reqCtx.isHtmxRequest
                          cookieHdrs
                          (renderNotFoundPost nfVm)
                          (renderNotFoundPostFragment nfVm)
            else do
              mExisting <- liftApp (loadPostByIdService postStore pid)
              case mExisting of
                Nothing ->
                  let nfVm =
                        NotFoundViewModel
                          { message = "Post not found"
                          , viteConfig = viewRt.viteConfig
                          , viteManifest = viewRt.viteManifest
                          }
                   in pure $
                        renderNotFoundHtmlResponse
                          reqCtx.isHtmxRequest
                          cookieHdrs
                          (renderNotFoundPost nfVm)
                          (renderNotFoundPostFragment nfVm)
                Just existing ->
                  case decodeUpdatePostForm existing.status form >>= validateUpdatePost of
                    Left fieldErrs ->
                      if reqCtx.isHtmxRequest
                        then
                          let vm =
                                PostEditViewModel
                                  { postId = existing.id
                                  , titleText = fromMaybe "" (Map.lookup "title" form)
                                  , subtitleText = fromMaybe "" (Map.lookup "subtitle" form)
                                  , embargoDateText = fromMaybe "" (Map.lookup "embargoDate" form)
                                  , wordBudgetText = fromMaybe "" (Map.lookup "wordBudget" form)
                                  , bodyText = fromMaybe existing.body (Map.lookup "body" form)
                                  , status = existing.status
                                  , csrfToken = reqCtx.csrfToken
                                  , fieldErrors = fieldErrs
                                  , flashBanner = emptyFlashBanner
                                  , viteConfig = viewRt.viteConfig
                                  , viteManifest = viewRt.viteManifest
                                  }
                           in pure $
                                renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                        else do
                          flashErrors fieldErrs
                          flashOldInput form
                          pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                    Right vp -> do
                      _ <- liftApp (savePostPatchService postStore pid vp)
                      flashSuccess "Post changes saved."
                      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))

-- * Authenticated JSON API handlers (401 JSON when unauthenticated, never redirect)

apiShow :: PostStore -> PostId -> WebM (ViaContract PostDto)
apiShow postStore pid = do
  _ <- requireAuthenticatedApi
  ViaContract <$> liftApp (requirePostByIdService postStore pid)

apiPatch :: PostStore -> PostId -> ViaContract UpdatePostInput -> WebM (ViaContract PostDto)
apiPatch postStore pid (ViaContract rawInput) = do
  _ <- requireAuthenticatedApi
  case validateUpdatePost rawInput of
    Left fieldErrs -> liftIO (throwIO (ValidationError fieldErrs))
    Right vp -> ViaContract <$> liftApp (savePostPatchService postStore pid vp)
