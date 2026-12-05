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
import Data.Char (isAsciiLower, isDigit)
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
import Database.Persist (Entity (..), delete, get, insert, selectFirst)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  ValidatedPostPatch (..),
  applyPostEdits,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
  unExpectedVersion,
  unPostSlug,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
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
  decodeAndValidateCreatePostForm,
  decodeAndValidateUpdatePostForm,
  parseUrlEncodedForm,
  toPostDto,
  updateInputToOldInput,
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
  flashError,
  flashErrors,
  flashFieldErrors,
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
  applyPatchValue,
  defaultOffsetParams,
  requireFound,
  runSql,
  transaction,
 )
import Laravel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Laravel.Services (Clock (..))
import Laravel.Validation (
  Validation (..),
  firstFieldErrors,
  singletonFieldError,
 )
import Laravel.Views (
  FlashBanner (..),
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
  PostPersistenceError (..),
  PostRecord (..),
  PostRecordId,
  PostWithAuthor (..),
  listPostsOffset,
  loadAuthorsForPosts,
  postRecordToDomain,
  postsSearchTitleScope,
  updatePostWithVersion,
 )
import Network.HTTP.Types (Header, mkStatus, status200, status409, status422)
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
  }
  deriving stock (Eq, Show)

data PostStore = PostStore
  { postsVar :: !(TVar (Map PostId StoredPost))
  , slugSeqVar :: !(TVar Int64)
  }

seedPostId :: PostId
seedPostId = PostId 9007199254740993

newStarterPostStore :: IO PostStore
newStarterPostStore = do
  let seedTitle =
        either (error . show) id (mkPostTitle "Laravel Haskell Starter Post")
      seedSlug =
        either (error . show) id (mkPostSlug "laravel-haskell-starter-post")
      seedSubtitle =
        either (error . show) id (mkPostSubtitle "Typed routing and contracts")
      seedBudget =
        either (error . show) id (mkWordBudget 1500)
      seedTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 36000)
      seedPost =
        StoredPost
          { domainPost =
              DomainPost
                { postId = seedPostId
                , authorId = UserId 42
                , slug = seedSlug
                , title = seedTitle
                , subtitle = Just seedSubtitle
                , body = "Single-source contracts keep Haskell and TypeScript aligned."
                , status = Draft
                , embargoDate = Just (fromGregorian 2026 12 10)
                , wordBudget = seedBudget
                , version = 1
                , updatedAt = seedTime
                }
          , authorName = "Starter Author"
          }
  pVar <- newTVarIO (Map.singleton seedPostId seedPost)
  sVar <- newTVarIO 0
  pure PostStore {postsVar = pVar, slugSeqVar = sVar}

postApiShowUrl :: PostId -> Text
postApiShowUrl = apiLinks.posts.show

applyBodyPatch :: Patch Text -> Text -> Text
applyBodyPatch Keep current = current
applyBodyPatch Clear _ = ""
applyBodyPatch (Set val) _ = val

postRecordToDto :: Entity PostRecord -> PostDto
postRecordToDto (Entity key rec) =
  case postRecordToDomain key rec of
    Right dom -> toPostDto dom
    Left _ ->
      PostDto
        { id = PostId (fromSqlKey key)
        , authorId = UserId (fromSqlKey (postRecordAuthorId rec))
        , slug = postRecordSlug rec
        , title = postRecordTitle rec
        , subtitle = postRecordSubtitle rec
        , embargoDate = postRecordEmbargoDate rec
        , body = postRecordBody rec
        , status = Draft
        , wordBudget = postRecordWordBudget rec
        , version = postRecordVersion rec
        , updatedAt = postRecordUpdatedAt rec
        }

postWithAuthorToIndexItem :: PostWithAuthor -> PostsIndexItemDto
postWithAuthorToIndexItem pwa =
  let dto = postRecordToDto pwa.postEntity
   in PostsIndexItemDto
        { id = dto.id
        , slug = dto.slug
        , title = dto.title
        , subtitle = dto.subtitle
        , authorName = accountRecordDisplayName (entityVal pwa.postAuthor)
        , status = dto.status
        , wordBudget = dto.wordBudget
        , version = dto.version
        , updatedAt = dto.updatedAt
        }

normalizeSearch :: Maybe Text -> Maybe Text
normalizeSearch mSearch =
  case fmap T.strip mSearch of
    Just q | not (T.null q) -> Just q
    _ -> Nothing

nextAutoSlug :: PostStore -> Text -> IO Text
nextAutoSlug postStore rawTitle = do
  seqNum <-
    atomically $
      stateTVar postStore.slugSeqVar $ \n ->
        let !n' = n + 1 in (n', n')
  let lower = T.toLower (T.strip rawTitle)
      mapped = T.map (\c -> if isAsciiLower c || isDigit c then c else '-') lower
      collapsed = T.intercalate "-" (filter (not . T.null) (T.splitOn "-" mapped))
      base = T.take 80 (if T.null collapsed then "post" else collapsed)
      trimmedBase = T.dropWhileEnd (== '-') (T.dropWhile (== '-') base)
      prefix = if T.null trimmedBase then "post" else trimmedBase
      candidate = prefix <> "-" <> T.pack (show seqNum)
   in pure (if T.length candidate < 3 then "post-" <> T.pack (show seqNum) else candidate)

-- * Unified persistence service helpers (PostgreSQL/SQLite when dbPool present, in-memory fallback otherwise)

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
              (\sp -> (Down sp.domainPost.updatedAt, Down sp.domainPost.postId))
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
                , slug = unPostSlug sp.domainPost.slug
                , title = unPostTitle sp.domainPost.title
                , subtitle = fmap unPostSubtitle sp.domainPost.subtitle
                , authorName = sp.authorName
                , status = sp.domainPost.status
                , wordBudget = unWordBudget sp.domainPost.wordBudget
                , version = sp.domainPost.version
                , updatedAt = sp.domainPost.updatedAt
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
      pure (fmap (toPostDto . (.domainPost)) mSp)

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
  autoSlugTxt <- liftIO (nextAutoSlug postStore (unPostTitle vc.validTitle))
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          authorKey <- resolveOrCreateDefaultAuthorTx mPrincipal now
          let newRec =
                PostRecord
                  { postRecordAuthorId = authorKey
                  , postRecordSlug = autoSlugTxt
                  , postRecordTitle = unPostTitle vc.validTitle
                  , postRecordSubtitle = fmap unPostSubtitle vc.validSubtitle
                  , postRecordEditorId = Nothing
                  , postRecordBody = vc.validBody
                  , postRecordStatusTag = "Draft"
                  , postRecordScheduledFor = Nothing
                  , postRecordPublishedAt = Nothing
                  , postRecordReviewerId = Nothing
                  , postRecordEmbargoDate = vc.validEmbargoDate
                  , postRecordWordBudget = unWordBudget vc.validWordBudget
                  , postRecordVersion = 1
                  , postRecordUpdatedAt = now
                  }
          newKey <- runSql (insert newRec)
          pure (Right @AppHttpError (postRecordToDto (Entity newKey newRec)))
      case res of
        Left err -> liftIO (throwIO err)
        Right dto -> pure dto
    Nothing ->
      let autoSlug = either (error . show) id (mkPostSlug autoSlugTxt)
       in liftIO . atomically $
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
                      , slug = autoSlug
                      , title = vc.validTitle
                      , subtitle = vc.validSubtitle
                      , body = vc.validBody
                      , status = Draft
                      , embargoDate = vc.validEmbargoDate
                      , wordBudget = vc.validWordBudget
                      , version = 1
                      , updatedAt = now
                      }
                  stored =
                    StoredPost
                      { domainPost = dom
                      , authorName = "Starter Author"
                      }
               in (toPostDto dom, Map.insert pid stored m)

savePostPatchService ::
  PostStore ->
  PostId ->
  ValidatedPostPatch ->
  AppM (Either PostPersistenceError PostDto)
savePostPatchService postStore pid vp = do
  clk <- asks (.clock)
  now <- liftIO clk.nowUtc
  mPool <- asks (.dbPool)
  case mPool of
    Just _ ->
      fmap (fmap postRecordToDto) (transaction (updatePostWithVersion pid vp now))
    Nothing ->
      liftIO $
        atomically $
          stateTVar postStore.postsVar $ \m ->
            case Map.lookup pid m of
              Nothing -> (Left PostPersistNotFound, m)
              Just sp ->
                let dp = sp.domainPost
                    slugTaken =
                      any
                        (\(otherPid, otherSp) -> otherPid /= pid && otherSp.domainPost.slug == vp.validSlug)
                        (Map.toList m)
                 in if slugTaken
                      then
                        ( Left
                            ( PostPersistValidation
                                (singletonFieldError "slug" "This slug is already in use. Choose a different URL slug.")
                            )
                        , m
                        )
                      else
                        if dp.version /= unExpectedVersion vp.validExpectedVersion
                          then (Left (PostPersistStaleVersion dp.version), m)
                          else
                            let nextSub = applyPatchValue vp.validSubtitle dp.subtitle
                                nextEmbargo = applyPatchValue vp.validEmbargoDate dp.embargoDate
                                nextBody = applyBodyPatch vp.validBody dp.body
                                editedDom = applyPostEdits vp.validTitle nextSub nextBody dp
                                updatedDom =
                                  DomainPost
                                    { postId = editedDom.postId
                                    , authorId = editedDom.authorId
                                    , slug = vp.validSlug
                                    , title = editedDom.title
                                    , subtitle = editedDom.subtitle
                                    , body = editedDom.body
                                    , status = vp.validStatus
                                    , embargoDate = nextEmbargo
                                    , wordBudget = vp.validWordBudget
                                    , version = dp.version + 1
                                    , updatedAt = now
                                    }
                                nextStored = sp {domainPost = updatedDom}
                             in (Right (toPostDto updatedDom), Map.insert pid nextStored m)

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

staleVersionBannerText :: Int64 -> Text
staleVersionBannerText curVer =
  "This post was updated by another session (current version "
    <> T.pack (show curVer)
    <> "). Review the latest changes before saving again."

staleVersionFieldErrorText :: Int64 -> Text
staleVersionFieldErrorText curVer =
  "Stale version conflict. Latest version is " <> T.pack (show curVer) <> "."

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
    VFailure fe -> do
      flashFieldErrors fe
      redirectSeeOther webLinks.posts.create
    VSuccess vc -> do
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
  let oldInputMap = updateInputToOldInput rawInput
  case validateUpdatePost rawInput of
    VFailure fe -> do
      flashFieldErrors fe
      flashOldInput oldInputMap
      redirectSeeOther (webLinks.posts.edit pid)
    VSuccess vp -> do
      res <- liftApp (savePostPatchService postStore pid vp)
      case res of
        Right _ -> do
          flashSuccess "Post changes saved."
          redirectSeeOther (webLinks.posts.edit pid)
        Left (PostPersistValidation fe) -> do
          flashFieldErrors fe
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left (PostPersistStaleVersion curVer) -> do
          flashError (staleVersionBannerText curVer)
          flashErrors (Map.singleton "version" (staleVersionFieldErrorText curVer))
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left PostPersistNotFound ->
          liftIO (throwIO (NotFoundError "Post not found"))
        Left (PostPersistConflict msg) ->
          liftIO (throwIO (ConflictError msg))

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
        else case decodeAndValidateCreatePostForm form of
          VFailure fe ->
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
                        , fieldErrors = firstFieldErrors fe
                        , flashBanner = emptyFlashBanner
                        , viteConfig = viewRt.viteConfig
                        , viteManifest = viewRt.viteManifest
                        }
                 in pure $
                      renderHtmlResponse status422 cookieHdrs (renderCreatePostFragment vm)
              else do
                flashFieldErrors fe
                flashOldInput form
                pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
          VSuccess vc -> do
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
              serverSub = fromMaybe "" dto.subtitle
              serverEmbargo = formatDayIso dto.embargoDate
              vm =
                PostEditViewModel
                  { postId = dto.id
                  , slugText = fromMaybe dto.slug (Map.lookup "slug" old)
                  , titleText = fromMaybe dto.title (Map.lookup "title" old)
                  , subtitleText = fromMaybe serverSub (Map.lookup "subtitle" old)
                  , initialSubtitleText = serverSub
                  , clearSubtitleChecked = Map.lookup "clear_subtitle" old == Just "1"
                  , embargoDateText = fromMaybe serverEmbargo (Map.lookup "embargoDate" old)
                  , initialEmbargoDateText = serverEmbargo
                  , clearEmbargoDateChecked = Map.lookup "clear_embargo_date" old == Just "1"
                  , wordBudgetText = fromMaybe (T.pack (show dto.wordBudget)) (Map.lookup "wordBudget" old)
                  , bodyText = fromMaybe dto.body (Map.lookup "body" old)
                  , version = dto.version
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

buildHtmlEditErrorVm ::
  StarterViewRuntime ->
  RequestContext ->
  PostDto ->
  Map Text Text ->
  Int64 ->
  Map Text Text ->
  FlashBanner ->
  PostEditViewModel
buildHtmlEditErrorVm viewRt reqCtx existing form displayVersion flatErrs banner =
  PostEditViewModel
    { postId = existing.id
    , slugText = fromMaybe existing.slug (Map.lookup "slug" form)
    , titleText = fromMaybe "" (Map.lookup "title" form)
    , subtitleText = fromMaybe "" (Map.lookup "subtitle" form)
    , initialSubtitleText = fromMaybe "" existing.subtitle
    , clearSubtitleChecked = Map.lookup "clear_subtitle" form == Just "1"
    , embargoDateText = fromMaybe "" (Map.lookup "embargoDate" form)
    , initialEmbargoDateText = formatDayIso existing.embargoDate
    , clearEmbargoDateChecked = Map.lookup "clear_embargo_date" form == Just "1"
    , wordBudgetText = fromMaybe "" (Map.lookup "wordBudget" form)
    , bodyText = fromMaybe existing.body (Map.lookup "body" form)
    , version = displayVersion
    , status = existing.status
    , csrfToken = reqCtx.csrfToken
    , fieldErrors = flatErrs
    , flashBanner = banner
    , viteConfig = viewRt.viteConfig
    , viteManifest = viewRt.viteManifest
    }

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
                  case decodeAndValidateUpdatePostForm existing.status form of
                    VFailure fe ->
                      if reqCtx.isHtmxRequest
                        then
                          let vm =
                                buildHtmlEditErrorVm
                                  viewRt
                                  reqCtx
                                  existing
                                  form
                                  existing.version
                                  (firstFieldErrors fe)
                                  emptyFlashBanner
                           in pure $
                                renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                        else do
                          flashFieldErrors fe
                          flashOldInput form
                          pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                    VSuccess vp -> do
                      res <- liftApp (savePostPatchService postStore pid vp)
                      case res of
                        Right _ -> do
                          flashSuccess "Post changes saved."
                          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
                        Left (PostPersistValidation fe) ->
                          if reqCtx.isHtmxRequest
                            then
                              let vm =
                                    buildHtmlEditErrorVm
                                      viewRt
                                      reqCtx
                                      existing
                                      form
                                      existing.version
                                      (firstFieldErrors fe)
                                      emptyFlashBanner
                               in pure $
                                    renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                            else do
                              flashFieldErrors fe
                              flashOldInput form
                              pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                        Left (PostPersistStaleVersion curVer) ->
                          let conflictMsg = staleVersionBannerText curVer
                              verErrs = Map.singleton "version" (staleVersionFieldErrorText curVer)
                           in if reqCtx.isHtmxRequest
                                then
                                  let vm =
                                        buildHtmlEditErrorVm
                                          viewRt
                                          reqCtx
                                          existing
                                          form
                                          curVer
                                          verErrs
                                          (emptyFlashBanner {flashErrorText = Just conflictMsg})
                                   in pure $
                                        renderHtmlResponse status409 cookieHdrs (renderEditPostFragment vm)
                                else do
                                  flashError conflictMsg
                                  flashErrors verErrs
                                  flashOldInput form
                                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                        Left PostPersistNotFound ->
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
                        Left (PostPersistConflict msg) ->
                          liftIO (throwIO (ConflictError msg))

-- * Authenticated JSON API handlers (401 JSON when unauthenticated, never redirect)

apiShow :: PostStore -> PostId -> WebM (ViaContract PostDto)
apiShow postStore pid = do
  _ <- requireAuthenticatedApi
  ViaContract <$> liftApp (requirePostByIdService postStore pid)

apiPatch :: PostStore -> PostId -> ViaContract UpdatePostInput -> WebM (ViaContract PostDto)
apiPatch postStore pid (ViaContract rawInput) = do
  _ <- requireAuthenticatedApi
  case validateUpdatePost rawInput of
    VFailure fe -> liftIO (throwIO (FieldValidationError fe))
    VSuccess vp -> do
      res <- liftApp (savePostPatchService postStore pid vp)
      case res of
        Right dto -> pure (ViaContract dto)
        Left (PostPersistValidation fe) ->
          liftIO (throwIO (FieldValidationError fe))
        Left (PostPersistStaleVersion curVer) ->
          liftIO (throwIO (StaleVersionConflict (staleVersionBannerText curVer) curVer))
        Left PostPersistNotFound ->
          liftIO (throwIO (NotFoundError "Post not found"))
        Left (PostPersistConflict msg) ->
          liftIO (throwIO (ConflictError msg))
