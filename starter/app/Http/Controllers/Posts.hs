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
  publish,
  destroy,
  htmlIndex,
  htmlCreate,
  htmlStore,
  htmlEdit,
  htmlUpdate,
  htmlPublish,
  apiShow,
  apiPatch,
  apiPublish,
  apiDestroy,
) where

import Actions.Attachments (listPostAttachments)
import Actions.Posts (
  ActionError (..),
  actionErrorToAppHttpError,
  createPostAction,
  deletePostAction,
  publishPostActionWithCorrelation,
  updatePostAction,
 )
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
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (Day, UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Database.Persist (Entity (..))
import Database.Persist.Sql (fromSqlKey)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  PublishError (..),
  UserId (..),
  ValidatedPostPatch (..),
  applyPostEdits,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
  publishPost,
  unExpectedVersion,
  unPostSlug,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
 )
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Config (CoreConfig (..))
import Haskavel.Contract (Patch (..), ViaContract (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  AppM,
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  authorizePolicyWeb,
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
import Haskavel.Data (
  OffsetPage (..),
  OffsetParams (..),
  applyPatchValue,
  defaultOffsetParams,
  runSql,
  transaction,
 )
import Haskavel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Haskavel.Observability (SpanContext (..), formatTraceparent)
import Haskavel.Services (Clock (..))
import Haskavel.Storage.Upload (UploadPolicy (..), defaultAttachmentUploadPolicy)
import Haskavel.Validation (
  Validation (..),
  firstFieldErrors,
  singletonFieldError,
 )
import Haskavel.Views (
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
import Haskavel.Web.Security (effectiveSecureCookies)
import Haskavel.Web.Session (
  FlashBag (..),
  checkRequestOrFormCsrf,
  peekFlashBag,
  popFlashBag,
  sessionSetCookieHeadersFromHandle,
 )
import Http.Requests.Attachment (AttachmentDto (..))
import Http.Requests.Auth (EmptyBody)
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
import Models.Accounts (AccountRecord (..))
import Models.Publishing (
  PostRecord (..),
  PostWithAuthor (..),
  listPostsOffset,
  loadAuthorsForPosts,
  loadDomainPost,
  postRecordToDomain,
  postsSearchTitleScope,
  postsVisibleToPrincipalScope,
 )
import Network.HTTP.Types (Header, methodHead, mkStatus, status200, status403, status409, status422)
import Network.Wai qualified as Wai
import Policies.Post (canCreatePost, canDeletePost, canEditPost, canPublishPost, canViewPost)
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiLinks)
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
 )
import Servant.API (NoContent (..))
import Text.Blaze.Html5 qualified as H
import Views.Posts (
  AttachmentViewModel (..),
  NotFoundViewModel (..),
  PostCreateViewModel (..),
  PostEditViewModel (..),
  PostSummaryRow (..),
  PostsIndexViewModel (..),
  StatusErrorViewModel (..),
  formatAttachmentBytes,
  renderCreatePost,
  renderCreatePostFragment,
  renderEditPost,
  renderEditPostDevReload,
  renderEditPostFragment,
  renderNotFoundPost,
  renderNotFoundPostFragment,
  renderPostsIndex,
  renderPostsIndexFragment,
  renderStatusErrorFragment,
  renderStatusErrorPage,
 )

data StarterViewRuntime = StarterViewRuntime
  { viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  , devRuntimeTemplates :: !Bool
  , runtimeEditTemplatePath :: !FilePath
  , postsPerPage :: !Int
  , uploadPolicy :: !UploadPolicy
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
    , uploadPolicy = defaultAttachmentUploadPolicy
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
        either (error . show) id (mkPostTitle "Haskavel Starter Post")
      seedSlug =
        either (error . show) id (mkPostSlug "haskavel-starter-post")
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

-- * Unified persistence service helpers (Actions.Posts on PostgreSQL/SQLite, policy-checked PostStore fallback)

loadPostsPageService ::
  PostStore ->
  Principal ->
  Int ->
  Maybe Text ->
  Maybe Int ->
  AppM PostsIndexProps
loadPostsPageService postStore principal perPage rawSearch mPage = do
  let mSearch = normalizeSearch rawSearch
      reqPage = max 1 (fromMaybe 1 mPage)
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <-
        transaction $ do
          let scopes =
                postsVisibleToPrincipalScope principal
                  : [postsSearchTitleScope q | Just q <- [mSearch]]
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
          canSee sp =
            case canViewPost principal sp.domainPost of
              Right () -> True
              Left _ -> False
          matches sp =
            canSee sp
              && case needle of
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

loadDomainPostService :: PostStore -> PostId -> AppM (Maybe DomainPost)
loadDomainPostService postStore pid = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> do
      res <- transaction (Right @AppHttpError <$> runSql (loadDomainPost pid))
      case res of
        Left err -> liftIO (throwIO err)
        Right mDom -> pure mDom
    Nothing -> do
      mSp <- liftIO (Map.lookup pid <$> readTVarIO postStore.postsVar)
      pure (fmap (.domainPost) mSp)

createPostService ::
  PostStore -> Principal -> ValidatedCreatePost -> AppM (Either ActionError PostDto)
createPostService postStore actor vc = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> createPostAction actor vc
    Nothing ->
      case (canCreatePost actor, actor.principalAccountId) of
        (Left pErr, _) -> pure (Left (ActionPolicyError pErr))
        (Right (), Nothing) -> pure (Left (ActionPolicyError (PolicyUnauthenticated "posts.create")))
        (Right (), Just acctId) -> do
          clk <- asks (.clock)
          now <- liftIO clk.nowUtc
          autoSlugTxt <- liftIO (nextAutoSlug postStore (unPostTitle vc.validTitle))
          let autoSlug = either (error . show) id (mkPostSlug autoSlugTxt)
          created <-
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
                        , authorId = UserId acctId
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
                        , authorName = fromMaybe "Starter Author" actor.principalDisplayName
                        }
                 in (toPostDto dom, Map.insert pid stored m)
          pure (Right created)

savePostPatchService ::
  PostStore ->
  Principal ->
  PostId ->
  ValidatedPostPatch ->
  AppM (Either ActionError PostDto)
savePostPatchService postStore actor pid vp = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> updatePostAction actor pid vp
    Nothing -> do
      clk <- asks (.clock)
      now <- liftIO clk.nowUtc
      liftIO $
        atomically $
          stateTVar postStore.postsVar $ \m ->
            case Map.lookup pid m of
              Nothing -> (Left (ActionNotFound "Post not found."), m)
              Just sp ->
                let dp = sp.domainPost
                 in case canEditPost actor dp of
                      Left pErr -> (Left (ActionPolicyError pErr), m)
                      Right () ->
                        let slugTaken =
                              any
                                (\(otherPid, otherSp) -> otherPid /= pid && otherSp.domainPost.slug == vp.validSlug)
                                (Map.toList m)
                         in if slugTaken
                              then
                                ( Left
                                    ( ActionFieldErrors
                                        (singletonFieldError "slug" "This slug is already in use. Choose a different URL slug.")
                                    )
                                , m
                                )
                              else
                                if dp.version /= unExpectedVersion vp.validExpectedVersion
                                  then (Left (ActionStaleVersion dp.version), m)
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
                                            , status = dp.status
                                            , embargoDate = nextEmbargo
                                            , wordBudget = vp.validWordBudget
                                            , version = dp.version + 1
                                            , updatedAt = now
                                            }
                                        nextStored = sp {domainPost = updatedDom}
                                     in (Right (toPostDto updatedDom), Map.insert pid nextStored m)

publishPostService ::
  PostStore ->
  Principal ->
  PostId ->
  Maybe Text ->
  Maybe Text ->
  AppM (Either ActionError PostDto)
publishPostService postStore actor pid mCorrId mTraceparent = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> publishPostActionWithCorrelation actor pid mCorrId mTraceparent
    Nothing -> do
      clk <- asks (.clock)
      now <- liftIO clk.nowUtc
      liftIO $
        atomically $
          stateTVar postStore.postsVar $ \m ->
            case Map.lookup pid m of
              Nothing -> (Left (ActionNotFound "Post not found."), m)
              Just sp ->
                case (canPublishPost actor sp.domainPost, actor.principalAccountId) of
                  (Left pErr, _) -> (Left (ActionPolicyError pErr), m)
                  (Right (), Nothing) ->
                    (Left (ActionPolicyError (PolicyUnauthenticated "posts.publish")), m)
                  (Right (), Just acctId) ->
                    case publishPost (UserId acctId) now sp.domainPost of
                      Left pubErr -> (Left (ActionDomainError pubErr), m)
                      Right publishedDom ->
                        let updatedDom =
                              DomainPost
                                { postId = publishedDom.postId
                                , authorId = publishedDom.authorId
                                , slug = publishedDom.slug
                                , title = publishedDom.title
                                , subtitle = publishedDom.subtitle
                                , body = publishedDom.body
                                , status = publishedDom.status
                                , embargoDate = publishedDom.embargoDate
                                , wordBudget = publishedDom.wordBudget
                                , version = publishedDom.version
                                , updatedAt = now
                                }
                         in (Right (toPostDto updatedDom), Map.insert pid sp {domainPost = updatedDom} m)

deletePostService :: PostStore -> Principal -> PostId -> AppM (Either ActionError ())
deletePostService postStore actor pid = do
  mPool <- asks (.dbPool)
  case mPool of
    Just _ -> deletePostAction actor pid
    Nothing ->
      liftIO . atomically $
        stateTVar postStore.postsVar $ \posts ->
          case Map.lookup pid posts of
            Nothing -> (Left (ActionNotFound "Post not found."), posts)
            Just sp ->
              case canDeletePost actor sp.domainPost of
                Left pErr -> (Left (ActionPolicyError pErr), posts)
                Right () -> (Right (), Map.delete pid posts)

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
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  props <- liftApp (loadPostsPageService postStore principal viewRt.postsPerPage mSearch mPage)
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
      res <- liftApp (createPostService postStore principal vc)
      case res of
        Left (ActionFieldErrors fe) -> do
          flashFieldErrors fe
          redirectSeeOther webLinks.posts.create
        Left (ActionValidationError errs) -> do
          flashErrors errs
          redirectSeeOther webLinks.posts.create
        Left (ActionConflict msg) -> do
          flashError msg
          redirectSeeOther webLinks.posts.create
        Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))
        Right created -> do
          flashSuccess "Post created."
          redirectSeeOther (webLinks.posts.edit created.id)

edit :: PostStore -> StarterViewRuntime -> PostId -> WebM (Page "Posts/Edit" PostEditProps)
edit postStore viewRt pid = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  mDom <- liftApp (loadDomainPostService postStore pid)
  domPost <- case mDom of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just dp -> pure dp
  authorizePolicyWeb (canEditPost principal domPost)
  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
  pure $
    page
      PostEditProps
        { post = toPostDto domPost
        , submitUrl = webLinks.posts.update pid
        , indexUrl = webLinks.posts.index Nothing Nothing
        , attachments = atts
        , attachmentUploadUrl = webLinks.posts.attachmentsStore pid
        , maxAttachmentBytes = viewRt.uploadPolicy.maxFileSizeBytes
        , allowedAttachmentMimes = Set.toAscList viewRt.uploadPolicy.allowedMimeTypes
        }

update :: PostStore -> PostId -> UpdatePostInput -> WebM BrowserAction
update postStore pid rawInput = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  let oldInputMap = updateInputToOldInput rawInput
  case validateUpdatePost rawInput of
    VFailure fe -> do
      flashFieldErrors fe
      flashOldInput oldInputMap
      redirectSeeOther (webLinks.posts.edit pid)
    VSuccess vp -> do
      res <- liftApp (savePostPatchService postStore principal pid vp)
      case res of
        Right _ -> do
          flashSuccess "Post changes saved."
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionFieldErrors fe) -> do
          flashFieldErrors fe
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionStaleVersion curVer) -> do
          flashError (staleVersionBannerText curVer)
          flashErrors (Map.singleton "version" (staleVersionFieldErrorText curVer))
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionValidationError errs) -> do
          flashErrors errs
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left (ActionConflict msg) -> do
          flashError msg
          flashOldInput oldInputMap
          redirectSeeOther (webLinks.posts.edit pid)
        Left otherErr ->
          liftIO (throwIO (actionErrorToAppHttpError otherErr))

publish :: PostStore -> PostId -> EmptyBody -> WebM BrowserAction
publish postStore pid _ = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  reqCtx <- askRequestContext
  let tp = formatTraceparent (SpanContext reqCtx.traceId reqCtx.spanId Nothing True)
  res <- liftApp (publishPostService postStore principal pid (Just reqCtx.requestId) (Just tp))
  case res of
    Left (ActionDomainError EmptyBodyCannotPublish) -> do
      flashErrors (Map.singleton "body" "Post body cannot be empty when publishing.")
      flashError "Post body cannot be empty when publishing."
      redirectSeeOther (webLinks.posts.edit pid)
    Left (ActionDomainError AlreadyPublished {}) -> do
      flashError "Post is already published."
      redirectSeeOther (webLinks.posts.edit pid)
    Left (ActionConflict msg) -> do
      flashError msg
      redirectSeeOther (webLinks.posts.edit pid)
    Left (ActionValidationError errs) -> do
      flashErrors errs
      redirectSeeOther (webLinks.posts.edit pid)
    Left (ActionFieldErrors fe) -> do
      flashFieldErrors fe
      redirectSeeOther (webLinks.posts.edit pid)
    Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))
    Right _ -> do
      flashSuccess "Post published."
      redirectSeeOther (webLinks.posts.edit pid)

destroy :: PostStore -> PostId -> WebM BrowserAction
destroy postStore pid = do
  principal <- requireVerifiedBrowser webLinks.auth.loginPage webLinks.auth.verifyNotice
  res <- liftApp (deletePostService postStore principal pid)
  case res of
    Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))
    Right () -> do
      flashSuccess "Post deleted."
      redirectSeeOther (webLinks.posts.index Nothing Nothing)

-- * Server HTML / HTMX Companion WebM handlers

webCookieHeaders :: WebM [Header]
webCookieHeaders = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let isSec = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest
  liftIO (sessionSetCookieHeadersFromHandle isSec reqCtx.sessionHandle)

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

readHtmlFlashBag :: RequestContext -> WebM (FlashBag, Text)
readHtmlFlashBag reqCtx =
  liftIO $
    if Wai.requestMethod reqCtx.rawRequest == methodHead
      then peekFlashBag reqCtx.sessionHandle
      else popFlashBag reqCtx.sessionHandle

loadHtmlAttachmentViewModels :: PostId -> WebM [AttachmentViewModel]
loadHtmlAttachmentViewModels pid = do
  atts <- liftApp (listPostAttachments pid webLinks.posts.attachmentsDownload)
  pure
    [ AttachmentViewModel
        { id = a.id
        , originalFilename = a.originalFilename
        , contentType = a.contentType
        , formattedSize = formatAttachmentBytes a.byteSize
        , downloadUrl = a.downloadUrl
        }
    | a <- atts
    ]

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
    Right principal -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookieHdrs <- webCookieHeaders
      props <- liftApp (loadPostsPageService postStore principal viewRt.postsPerPage mSearch mPage)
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
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookieHdrs <- webCookieHeaders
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

buildHtmlCreateErrorVm ::
  StarterViewRuntime ->
  RequestContext ->
  Map Text Text ->
  Map Text Text ->
  FlashBanner ->
  PostCreateViewModel
buildHtmlCreateErrorVm viewRt reqCtx form flatErrs banner =
  PostCreateViewModel
    { titleText = fromMaybe "" (Map.lookup "title" form)
    , subtitleText = fromMaybe "" (Map.lookup "subtitle" form)
    , embargoDateText = fromMaybe "" (Map.lookup "embargoDate" form)
    , wordBudgetText = fromMaybe "" (Map.lookup "wordBudget" form)
    , bodyText = fromMaybe "" (Map.lookup "body" form)
    , csrfToken = reqCtx.csrfToken
    , fieldErrors = flatErrs
    , flashBanner = banner
    , viteConfig = viewRt.viteConfig
    , viteManifest = viewRt.viteManifest
    }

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
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookieHdrs <- webCookieHeaders
          pure (htmlCsrfFailure cookieHdrs)
        else case decodeAndValidateCreatePostForm form of
          VFailure fe ->
            if reqCtx.isHtmxRequest
              then do
                cookieHdrs <- webCookieHeaders
                let vm = buildHtmlCreateErrorVm viewRt reqCtx form (firstFieldErrors fe) emptyFlashBanner
                pure $
                  renderHtmlResponse status422 cookieHdrs (renderCreatePostFragment vm)
              else do
                flashFieldErrors fe
                flashOldInput form
                cookieHdrs <- webCookieHeaders
                pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
          VSuccess vc -> do
            res <- liftApp (createPostService postStore principal vc)
            case res of
              Left (ActionPolicyError (PolicyForbidden _ reason)) -> do
                cookieHdrs <- webCookieHeaders
                pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
              Left (ActionPolicyError (PolicyUnauthenticated _)) -> do
                cookieHdrs <- webCookieHeaders
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
              Left (ActionFieldErrors fe) ->
                if reqCtx.isHtmxRequest
                  then do
                    cookieHdrs <- webCookieHeaders
                    let vm = buildHtmlCreateErrorVm viewRt reqCtx form (firstFieldErrors fe) emptyFlashBanner
                    pure $
                      renderHtmlResponse status422 cookieHdrs (renderCreatePostFragment vm)
                  else do
                    flashFieldErrors fe
                    flashOldInput form
                    cookieHdrs <- webCookieHeaders
                    pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
              Left (ActionValidationError errs) ->
                if reqCtx.isHtmxRequest
                  then do
                    cookieHdrs <- webCookieHeaders
                    let vm = buildHtmlCreateErrorVm viewRt reqCtx form errs emptyFlashBanner
                    pure $
                      renderHtmlResponse status422 cookieHdrs (renderCreatePostFragment vm)
                  else do
                    flashErrors errs
                    flashOldInput form
                    cookieHdrs <- webCookieHeaders
                    pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
              Left (ActionConflict msg) ->
                if reqCtx.isHtmxRequest
                  then do
                    cookieHdrs <- webCookieHeaders
                    let vm =
                          buildHtmlCreateErrorVm
                            viewRt
                            reqCtx
                            form
                            Map.empty
                            (emptyFlashBanner {flashErrorText = Just msg})
                    pure $
                      renderHtmlResponse status409 cookieHdrs (renderCreatePostFragment vm)
                  else do
                    flashError msg
                    flashOldInput form
                    cookieHdrs <- webCookieHeaders
                    pure (htmxOrRedirectResponse False cookieHdrs webLinks.htmlPosts.create)
              Left actErr ->
                liftIO (throwIO (actionErrorToAppHttpError actErr))
              Right created -> do
                flashSuccess "Post created."
                cookieHdrs <- webCookieHeaders
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit created.id))

htmlForbiddenResponse :: Bool -> StarterViewRuntime -> [Header] -> Text -> HtmlResponse
htmlForbiddenResponse isHtmx viewRt cookieHdrs msg =
  let vm =
        StatusErrorViewModel
          { statusCodeNum = 403
          , heading = "403 Forbidden"
          , message = msg
          , errorReference = Nothing
          , debugDetail = Nothing
          , viteConfig = viewRt.viteConfig
          , viteManifest = viewRt.viteManifest
          }
   in renderHtmxOrLayout
        isHtmx
        status403
        cookieHdrs
        (renderStatusErrorPage vm)
        (renderStatusErrorFragment vm)

htmlEdit :: PostStore -> StarterViewRuntime -> PostId -> WebM HtmlResponse
htmlEdit postStore viewRt pid = do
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
    Right principal -> do
      mDom <- liftApp (loadDomainPostService postStore pid)
      case mDom of
        Nothing -> do
          cookieHdrs <- webCookieHeaders
          let nfVm =
                NotFoundViewModel
                  { message = "Post not found"
                  , viteConfig = viewRt.viteConfig
                  , viteManifest = viewRt.viteManifest
                  }
          pure $
            renderNotFoundHtmlResponse
              reqCtx.isHtmxRequest
              cookieHdrs
              (renderNotFoundPost nfVm)
              (renderNotFoundPostFragment nfVm)
        Just domPost ->
          case canEditPost principal domPost of
            Left (PolicyForbidden _ reason) -> do
              cookieHdrs <- webCookieHeaders
              pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
            Left (PolicyUnauthenticated _) -> do
              cookieHdrs <- webCookieHeaders
              pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
            Right () -> do
              let dto = toPostDto domPost
              attVms <- loadHtmlAttachmentViewModels pid
              let acceptMimes = T.intercalate "," (Set.toAscList viewRt.uploadPolicy.allowedMimeTypes)
              (bag, csrf) <- readHtmlFlashBag reqCtx
              cookieHdrs <- webCookieHeaders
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
                      , attachments = attVms
                      , acceptAttachmentMimes = acceptMimes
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
  [AttachmentViewModel] ->
  PostEditViewModel
buildHtmlEditErrorVm viewRt reqCtx existing form displayVersion flatErrs banner attVms =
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
    , attachments = attVms
    , acceptAttachmentMimes = T.intercalate "," (Set.toAscList viewRt.uploadPolicy.allowedMimeTypes)
    , viteConfig = viewRt.viteConfig
    , viteManifest = viewRt.viteManifest
    }

htmlUpdate :: PostStore -> StarterViewRuntime -> PostId -> WebM HtmlResponse
htmlUpdate postStore viewRt pid = do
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
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookieHdrs <- webCookieHeaders
          pure (htmlCsrfFailure cookieHdrs)
        else do
          let overrideMethod = T.toUpper (T.strip (fromMaybe "PUT" (Map.lookup "_method" form)))
          if overrideMethod == "DELETE"
            then do
              delRes <- liftApp (deletePostService postStore principal pid)
              case delRes of
                Right () -> do
                  flashSuccess "Post deleted."
                  cookieHdrs <- webCookieHeaders
                  pure
                    ( htmxOrRedirectResponse
                        reqCtx.isHtmxRequest
                        cookieHdrs
                        (webLinks.htmlPosts.index Nothing Nothing)
                    )
                Left (ActionPolicyError (PolicyForbidden _ reason)) -> do
                  cookieHdrs <- webCookieHeaders
                  pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
                Left (ActionPolicyError (PolicyUnauthenticated _)) -> do
                  cookieHdrs <- webCookieHeaders
                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
                Left (ActionNotFound _) -> do
                  cookieHdrs <- webCookieHeaders
                  let nfVm =
                        NotFoundViewModel
                          { message = "Post not found"
                          , viteConfig = viewRt.viteConfig
                          , viteManifest = viewRt.viteManifest
                          }
                  pure $
                    renderNotFoundHtmlResponse
                      reqCtx.isHtmxRequest
                      cookieHdrs
                      (renderNotFoundPost nfVm)
                      (renderNotFoundPostFragment nfVm)
                Left (ActionConflict msg) -> do
                  flashError msg
                  cookieHdrs <- webCookieHeaders
                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
                Left (ActionValidationError errs) -> do
                  flashErrors errs
                  cookieHdrs <- webCookieHeaders
                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
                Left (ActionFieldErrors fe) -> do
                  flashFieldErrors fe
                  cookieHdrs <- webCookieHeaders
                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
                Left otherErr -> liftIO (throwIO (actionErrorToAppHttpError otherErr))
            else do
              mDom <- liftApp (loadDomainPostService postStore pid)
              case mDom of
                Nothing -> do
                  cookieHdrs <- webCookieHeaders
                  let nfVm =
                        NotFoundViewModel
                          { message = "Post not found"
                          , viteConfig = viewRt.viteConfig
                          , viteManifest = viewRt.viteManifest
                          }
                  pure $
                    renderNotFoundHtmlResponse
                      reqCtx.isHtmxRequest
                      cookieHdrs
                      (renderNotFoundPost nfVm)
                      (renderNotFoundPostFragment nfVm)
                Just domPost ->
                  case canEditPost principal domPost of
                    Left (PolicyForbidden _ reason) -> do
                      cookieHdrs <- webCookieHeaders
                      pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
                    Left (PolicyUnauthenticated _) -> do
                      cookieHdrs <- webCookieHeaders
                      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
                    Right () ->
                      let existing = toPostDto domPost
                       in case decodeAndValidateUpdatePostForm form of
                            VFailure fe ->
                              if reqCtx.isHtmxRequest
                                then do
                                  attVms <- loadHtmlAttachmentViewModels pid
                                  cookieHdrs <- webCookieHeaders
                                  let vm =
                                        buildHtmlEditErrorVm
                                          viewRt
                                          reqCtx
                                          existing
                                          form
                                          existing.version
                                          (firstFieldErrors fe)
                                          emptyFlashBanner
                                          attVms
                                  pure $
                                    renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                                else do
                                  flashFieldErrors fe
                                  flashOldInput form
                                  cookieHdrs <- webCookieHeaders
                                  pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                            VSuccess vp -> do
                              res <- liftApp (savePostPatchService postStore principal pid vp)
                              case res of
                                Right _ -> do
                                  flashSuccess "Post changes saved."
                                  cookieHdrs <- webCookieHeaders
                                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
                                Left (ActionPolicyError (PolicyForbidden _ reason)) -> do
                                  cookieHdrs <- webCookieHeaders
                                  pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
                                Left (ActionPolicyError (PolicyUnauthenticated _)) -> do
                                  cookieHdrs <- webCookieHeaders
                                  pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
                                Left (ActionFieldErrors fe) ->
                                  if reqCtx.isHtmxRequest
                                    then do
                                      attVms <- loadHtmlAttachmentViewModels pid
                                      cookieHdrs <- webCookieHeaders
                                      let vm =
                                            buildHtmlEditErrorVm
                                              viewRt
                                              reqCtx
                                              existing
                                              form
                                              existing.version
                                              (firstFieldErrors fe)
                                              emptyFlashBanner
                                              attVms
                                      pure $
                                        renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                                    else do
                                      flashFieldErrors fe
                                      flashOldInput form
                                      cookieHdrs <- webCookieHeaders
                                      pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                                Left (ActionValidationError errs) ->
                                  if reqCtx.isHtmxRequest
                                    then do
                                      attVms <- loadHtmlAttachmentViewModels pid
                                      cookieHdrs <- webCookieHeaders
                                      let vm =
                                            buildHtmlEditErrorVm
                                              viewRt
                                              reqCtx
                                              existing
                                              form
                                              existing.version
                                              errs
                                              emptyFlashBanner
                                              attVms
                                      pure $
                                        renderHtmlResponse status422 cookieHdrs (renderEditPostFragment vm)
                                    else do
                                      flashErrors errs
                                      flashOldInput form
                                      cookieHdrs <- webCookieHeaders
                                      pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                                Left (ActionConflict msg) ->
                                  if reqCtx.isHtmxRequest
                                    then do
                                      attVms <- loadHtmlAttachmentViewModels pid
                                      cookieHdrs <- webCookieHeaders
                                      let vm =
                                            buildHtmlEditErrorVm
                                              viewRt
                                              reqCtx
                                              existing
                                              form
                                              existing.version
                                              Map.empty
                                              (emptyFlashBanner {flashErrorText = Just msg})
                                              attVms
                                      pure $
                                        renderHtmlResponse status409 cookieHdrs (renderEditPostFragment vm)
                                    else do
                                      flashError msg
                                      flashOldInput form
                                      cookieHdrs <- webCookieHeaders
                                      pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                                Left (ActionStaleVersion curVer) ->
                                  let conflictMsg = staleVersionBannerText curVer
                                      verErrs = Map.singleton "version" (staleVersionFieldErrorText curVer)
                                   in if reqCtx.isHtmxRequest
                                        then do
                                          attVms <- loadHtmlAttachmentViewModels pid
                                          cookieHdrs <- webCookieHeaders
                                          let vm =
                                                buildHtmlEditErrorVm
                                                  viewRt
                                                  reqCtx
                                                  existing
                                                  form
                                                  curVer
                                                  verErrs
                                                  (emptyFlashBanner {flashErrorText = Just conflictMsg})
                                                  attVms
                                          pure $
                                            renderHtmlResponse status409 cookieHdrs (renderEditPostFragment vm)
                                        else do
                                          flashError conflictMsg
                                          flashErrors verErrs
                                          flashOldInput form
                                          cookieHdrs <- webCookieHeaders
                                          pure (htmxOrRedirectResponse False cookieHdrs (webLinks.htmlPosts.edit pid))
                                Left (ActionNotFound _) -> do
                                  cookieHdrs <- webCookieHeaders
                                  let nfVm =
                                        NotFoundViewModel
                                          { message = "Post not found"
                                          , viteConfig = viewRt.viteConfig
                                          , viteManifest = viewRt.viteManifest
                                          }
                                  pure $
                                    renderNotFoundHtmlResponse
                                      reqCtx.isHtmxRequest
                                      cookieHdrs
                                      (renderNotFoundPost nfVm)
                                      (renderNotFoundPostFragment nfVm)
                                Left otherErr ->
                                  liftIO (throwIO (actionErrorToAppHttpError otherErr))

htmlPublish :: PostStore -> StarterViewRuntime -> PostId -> WebM HtmlResponse
htmlPublish postStore viewRt pid = do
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
    Right principal -> do
      let tp = formatTraceparent (SpanContext reqCtx.traceId reqCtx.spanId Nothing True)
      res <- liftApp (publishPostService postStore principal pid (Just reqCtx.requestId) (Just tp))
      case res of
        Right _ -> do
          flashSuccess "Post published."
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left (ActionPolicyError (PolicyForbidden _ reason)) -> do
          cookieHdrs <- webCookieHeaders
          pure (htmlForbiddenResponse reqCtx.isHtmxRequest viewRt cookieHdrs reason)
        Left (ActionPolicyError (PolicyUnauthenticated _)) -> do
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs webLinks.htmlAuth.loginPage)
        Left (ActionNotFound _) -> do
          cookieHdrs <- webCookieHeaders
          let nfVm =
                NotFoundViewModel
                  { message = "Post not found"
                  , viteConfig = viewRt.viteConfig
                  , viteManifest = viewRt.viteManifest
                  }
          pure $
            renderNotFoundHtmlResponse
              reqCtx.isHtmxRequest
              cookieHdrs
              (renderNotFoundPost nfVm)
              (renderNotFoundPostFragment nfVm)
        Left (ActionDomainError EmptyBodyCannotPublish) -> do
          flashErrors (Map.singleton "body" "Post body cannot be empty when publishing.")
          flashError "Post body cannot be empty when publishing."
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left (ActionDomainError AlreadyPublished {}) -> do
          flashError "Post is already published."
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left (ActionConflict msg) -> do
          flashError msg
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left (ActionValidationError errs) -> do
          flashErrors errs
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left (ActionFieldErrors fe) -> do
          flashFieldErrors fe
          cookieHdrs <- webCookieHeaders
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookieHdrs (webLinks.htmlPosts.edit pid))
        Left otherErr -> liftIO (throwIO (actionErrorToAppHttpError otherErr))

-- * Authenticated JSON API handlers (401/403 JSON, never redirect)

apiShow :: PostStore -> PostId -> WebM (ViaContract PostDto)
apiShow postStore pid = do
  principal <- requireAuthenticatedApi
  mDom <- liftApp (loadDomainPostService postStore pid)
  domPost <- case mDom of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just dp -> pure dp
  authorizePolicyWeb (canViewPost principal domPost)
  pure (ViaContract (toPostDto domPost))

apiPatch :: PostStore -> PostId -> ViaContract UpdatePostInput -> WebM (ViaContract PostDto)
apiPatch postStore pid (ViaContract rawInput) = do
  principal <- requireAuthenticatedApi
  case validateUpdatePost rawInput of
    VFailure fe -> liftIO (throwIO (FieldValidationError fe))
    VSuccess vp -> do
      res <- liftApp (savePostPatchService postStore principal pid vp)
      case res of
        Right dto -> pure (ViaContract dto)
        Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))

apiPublish :: PostStore -> PostId -> WebM (ViaContract PostDto)
apiPublish postStore pid = do
  principal <- requireAuthenticatedApi
  reqCtx <- askRequestContext
  let tp = formatTraceparent (SpanContext reqCtx.traceId reqCtx.spanId Nothing True)
  res <- liftApp (publishPostService postStore principal pid (Just reqCtx.requestId) (Just tp))
  case res of
    Right dto -> pure (ViaContract dto)
    Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))

apiDestroy :: PostStore -> PostId -> WebM NoContent
apiDestroy postStore pid = do
  principal <- requireAuthenticatedApi
  res <- liftApp (deletePostService postStore principal pid)
  case res of
    Right () -> pure NoContent
    Left actErr -> liftIO (throwIO (actionErrorToAppHttpError actErr))
