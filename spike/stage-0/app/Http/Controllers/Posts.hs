module Http.Controllers.Posts
  ( controllerHealthMarker
  , editBannerCopy
  , index
  , edit
  , editHtmlPreview
  , editHtmlPreviewRuntime
  , update
  , apiShow
  , apiPatch
  ) where

import Application.Monad
  ( AppM
  , PostSummary (..)
  , WebM
  , flashErrors
  , flashSuccess
  , liftApp
  , listPostSummaries
  , lookupPost
  , upsertPost
  )
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Domain.Posts (DomainPost (..), PostId (..), UserId (..), applyPostEdits)
import Framework.Contract (Patch (..))
import Framework.Web.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Http.Requests.StorePost
  ( PostDto
  , PostEditProps (..)
  , PostsIndexItemDto (..)
  , PostsIndexProps (..)
  , UpdatePostInput
  , ValidatedPostPatch (..)
  , domainPostToDto
  , validateUpdatePost
  )
import Models.Publishing (PostRecord)
import Policies.Post (Principal (..), Role (..), canEditPost)
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)
import Views.Posts (renderEditPostRuntimeFallback, renderEditPostUtf8, toPostEditViewModel)

controllerHealthMarker :: Text
controllerHealthMarker = "posts-ok"

-- | Editable banner copy exercised by Square 0.2 Edit A reload benchmarks
-- without altering any exported function signature.
editBannerCopy :: Text
editBannerCopy = "controller-banner-v1"
{-# NOINLINE editBannerCopy #-}

index :: WebM (Page "Posts/Index" PostsIndexProps)
index = do
  summaries <- liftApp listPostSummaries
  let items =
        [ PostsIndexItemDto
            { id = fromIntegral s.postId.unPostId
            , title = s.title
            }
        | s <- summaries
        ]
  pure (page PostsIndexProps { posts = items })

edit :: PostId -> WebM (Maybe (Page "Posts/Edit" PostEditProps))
edit pid = do
  mPost <- liftApp (lookupPost pid)
  case mPost of
    Nothing -> pure Nothing
    Just domPost ->
      let dto = domainPostToDto domPost
          props =
            PostEditProps
              { post = dto
              , updateUrl = webLinks.posts.update pid
              , indexUrl = webLinks.posts.index
              }
       in pure (Just (page props))

editHtmlPreview :: Text -> DomainPost -> LazyByteString
editHtmlPreview csrf domPost =
  let vm = toPostEditViewModel csrf domPost
      bodyHtml = renderEditPostUtf8 vm
      bannerHtml =
        LBS.fromStrict . TE.encodeUtf8 $
          "<div class=\"controller-banner\" data-controller-banner=\""
            <> editBannerCopy
            <> "\">"
            <> editBannerCopy
            <> "</div>"
   in bannerHtml <> bodyHtml
{-# NOINLINE editHtmlPreview #-}

editHtmlPreviewRuntime :: Text -> Text -> DomainPost -> LazyByteString
editHtmlPreviewRuntime rawTemplate csrf domPost =
  let vm = toPostEditViewModel csrf domPost
      bodyHtml = renderEditPostRuntimeFallback rawTemplate vm
      bannerHtml =
        LBS.fromStrict . TE.encodeUtf8 $
          "<div class=\"controller-banner\" data-controller-banner=\""
            <> editBannerCopy
            <> "\">"
            <> editBannerCopy
            <> "</div>"
   in bannerHtml <> bodyHtml
{-# NOINLINE editHtmlPreviewRuntime #-}

update :: Principal -> PostId -> UpdatePostInput -> WebM (Maybe BrowserAction)
update principal pid input = do
  mPost <- liftApp (lookupPost pid)
  case mPost of
    Nothing -> pure Nothing
    Just existing
      | not (canEditPost principal existing) ->
          redirectSeeOther webLinks.posts.index >>= (pure . Just)
      | otherwise ->
          case validateUpdatePost input of
            Left fieldErrs -> do
              flashErrors fieldErrs
              Just <$> redirectSeeOther (webLinks.posts.edit pid)
            Right patchVal -> do
              let updated = applyValidatedPatch patchVal existing
              _ <- liftApp (upsertPost updated)
              flashSuccess "Post updated."
              Just <$> redirectSeeOther (webLinks.posts.edit pid)

apiShow :: PostId -> AppM (Maybe PostDto)
apiShow pid = fmap domainPostToDto <$> lookupPost pid

apiPatch :: PostId -> UpdatePostInput -> AppM (Either Text (Maybe PostDto))
apiPatch pid input = do
  mPost <- lookupPost pid
  case mPost of
    Nothing -> pure (Right Nothing)
    Just existing ->
      case validateUpdatePost input of
        Left _ -> pure (Left "Validation failed.")
        Right patchVal -> do
          saved <- upsertPost (applyValidatedPatch patchVal existing)
          pure (Right (Just (domainPostToDto saved)))

applyValidatedPatch :: ValidatedPostPatch -> DomainPost -> DomainPost
applyValidatedPatch patchVal existing =
  let nextSub =
        case patchVal.validSubtitle of
          Keep  -> existing.subtitle
          Clear -> Nothing
          Set s -> Just s
   in applyPostEdits patchVal.validTitle nextSub patchVal.validBody existing

_publishingModelWitness :: Maybe PostRecord -> Principal
_publishingModelWitness _ = Principal { userId = UserId 1, role = EditorRole }
