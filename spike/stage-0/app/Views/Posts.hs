{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE TemplateHaskell #-}

module Views.Posts
  ( AppUrl (..)
  , PostEditViewModel (..)
  , EditPostView
  , renderAppUrl
  , toPostEditViewModel
  , renderEditPost
  , renderEditPostUtf8
  , renderEditPostRuntimeFallback
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Domain.Posts (DomainPost (..), PostId, PostStatus (..), unPostTitle)
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)
import Text.Blaze.Html (Html)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Hamlet (HtmlUrl, hamletFile)

data AppUrl
  = PostsIndexUrl
  | PostEditUrl PostId
  | PostUpdateUrl PostId
  deriving stock (Eq, Show)

renderAppUrl :: AppUrl -> [(Text, Text)] -> Text
renderAppUrl route _ =
  case route of
    PostsIndexUrl     -> webLinks.posts.index
    PostEditUrl pid   -> webLinks.posts.edit pid
    PostUpdateUrl pid -> webLinks.posts.update pid

data PostEditViewModel = PostEditViewModel
  { postId        :: PostId
  , titleText     :: Text
  , subtitleText  :: Maybe Text
  , bodyText      :: Text
  , statusSummary :: Text
  , csrfToken     :: Text
  , updateRoute   :: AppUrl
  , indexRoute    :: AppUrl
  }
  deriving stock (Eq, Show)

type EditPostView = PostEditViewModel

toPostEditViewModel :: Text -> DomainPost -> PostEditViewModel
toPostEditViewModel csrf post =
  let summary =
        case post.status of
          Draft         -> "Draft"
          Scheduled _   -> "Scheduled"
          Published _ _ -> "Published"
   in PostEditViewModel
        { postId = post.postId
        , titleText = unPostTitle post.title
        , subtitleText = post.subtitle
        , bodyText = post.body
        , statusSummary = summary
        , csrfToken = csrf
        , updateRoute = PostUpdateUrl post.postId
        , indexRoute = PostsIndexUrl
        }

editPostTemplate :: PostEditViewModel -> HtmlUrl AppUrl
editPostTemplate viewModel = $(hamletFile "resources/views/posts/edit.hamlet")

renderEditPost :: EditPostView -> Html
renderEditPost vm = editPostTemplate vm renderAppUrl
{-# NOINLINE renderEditPost #-}

renderEditPostUtf8 :: EditPostView -> LazyByteString
renderEditPostUtf8 = renderHtml . renderEditPost
{-# NOINLINE renderEditPostUtf8 #-}

-- | Pure runtime-mode renderer for Square 0.2 Edit B2 comparison benchmarks.
-- Shakespeare 2.1.7.1's built-in hamletFileReload rejects $maybe at compile time,
-- so runtime template mode evaluates raw template markup passed from IO without
-- recompiling any Haskell module.
renderEditPostRuntimeFallback :: Text -> EditPostView -> LazyByteString
renderEditPostRuntimeFallback rawTemplate vm =
  let rendered =
        T.replace "#{statusSummary viewModel}" vm.statusSummary
          . T.replace "#{csrfToken viewModel}" vm.csrfToken
          . T.replace "#{titleText viewModel}" vm.titleText
          . T.replace "#{bodyText viewModel}" vm.bodyText
          . T.replace "@{updateRoute viewModel}" (renderAppUrl vm.updateRoute [])
          . T.replace "@{indexRoute viewModel}" (renderAppUrl vm.indexRoute [])
          $ rawTemplate
   in LBS.fromStrict (TE.encodeUtf8 ("<div class=\"runtime-template-preview\">" <> rendered <> "</div>"))
{-# NOINLINE renderEditPostRuntimeFallback #-}
