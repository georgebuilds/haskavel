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
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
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

renderEditPostUtf8 :: EditPostView -> LazyByteString
renderEditPostUtf8 = renderHtml . renderEditPost
