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
  ( AppHttpError (..)
  , AppM
  , PostSummary (..)
  , StoredPost (..)
  , WebM
  , flashErrors
  , flashSuccess
  , liftApp
  , listPostSummaries
  , lookupPostOr404
  , lookupStoredPost
  , pingDatabase
  , savePostPatch
  )
import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Domain.Posts (DomainPost (..), PostId (..), UserId (..))
import Framework.Contract (ViaContract (..))
import Framework.Web.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Http.Requests.StorePost
  ( PostDto
  , PostEditProps (..)
  , PostsIndexItemDto (..)
  , PostsIndexProps (..)
  , UpdatePostInput
  , ValidatedPostPatch (..)
  , toPostDto
  , validateUpdatePost
  )
import Models.Publishing (PostRecord)
import Policies.Post (Principal (..), Role (..))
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
            { id = s.postId
            , title = s.title
            }
        | s <- summaries
        ]
  pure (page PostsIndexProps { posts = items })

edit :: PostId -> WebM (Page "Posts/Edit" PostEditProps)
edit pid = do
  _ <- liftApp pingDatabase
  sp <- lookupPostOr404 pid
  pure $
    page
      PostEditProps
        { post = toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt
        , submitUrl = webLinks.posts.update pid
        , indexUrl = webLinks.posts.index
        }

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

update :: PostId -> UpdatePostInput -> WebM BrowserAction
update pid rawInput =
  case validateUpdatePost rawInput of
    Left fieldErrors -> do
      flashErrors fieldErrors
      redirectSeeOther (webLinks.posts.edit pid)
    Right vp -> do
      _ <- liftApp (savePostPatch pid vp.validTitle vp.validSubtitle vp.validEmbargoDate vp.validStatus vp.validWordBudget)
      flashSuccess "Post changes saved."
      redirectSeeOther (webLinks.posts.edit pid)

apiShow :: PostId -> AppM (ViaContract PostDto)
apiShow pid = do
  mSp <- lookupStoredPost pid
  case mSp of
    Nothing -> liftIO (throwIO (NotFoundError "Post not found"))
    Just sp -> pure (ViaContract (toPostDto sp.domainPost sp.embargoDate sp.wordBudget sp.updatedAt))

apiPatch :: PostId -> ViaContract UpdatePostInput -> AppM (ViaContract PostDto)
apiPatch pid (ViaContract rawInput) =
  case validateUpdatePost rawInput of
    Left fieldErrs -> liftIO (throwIO (ValidationError fieldErrs))
    Right vp -> do
      saved <- savePostPatch pid vp.validTitle vp.validSubtitle vp.validEmbargoDate vp.validStatus vp.validWordBudget
      pure (ViaContract (toPostDto saved.domainPost saved.embargoDate saved.wordBudget saved.updatedAt))

_publishingModelWitness :: Maybe PostRecord -> Principal
_publishingModelWitness _ = Principal { userId = UserId 1, role = EditorRole }
