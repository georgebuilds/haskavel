module Routes.Web (
  WebRoutes (..),
  PostsWebRoutes (..),
  HtmlPostsWebRoutes (..),
  webLinks,
  webRouteInventory,
  starterPageRegistry,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Http.Requests.StorePost (
  CreatePostInput,
  PostCreateProps,
  PostEditProps,
  PostsIndexProps,
  UpdatePostInput,
 )
import Laravel.Inertia (
  BrowserDelete,
  BrowserPost,
  BrowserPut,
  InertiaGet,
  PageRegistry,
  PageRegistryError,
  pageRegistryFromApi,
 )
import Laravel.Routing (RouteMeta, renderRelativeLink, routeInventory)
import Laravel.Views (HTML, HtmlResponse)
import Servant.API (Capture, Get, NamedRoutes, Post, QueryParam, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data WebRoutes mode = WebRoutes
  { posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  , htmlPosts :: mode :- "html" :> "posts" :> NamedRoutes HtmlPostsWebRoutes
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index ::
      mode
        :- QueryParam "search" Text
          :> QueryParam "page" Int
          :> InertiaGet "Posts/Index" PostsIndexProps
  , create :: mode :- "create" :> InertiaGet "Posts/Create" PostCreateProps
  , store :: mode :- BrowserPost CreatePostInput
  , edit :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Capture "post" PostId :> BrowserPut UpdatePostInput
  , destroy :: mode :- Capture "post" PostId :> BrowserDelete
  }
  deriving stock (Generic)

data HtmlPostsWebRoutes mode = HtmlPostsWebRoutes
  { index :: mode :- QueryParam "search" Text :> QueryParam "page" Int :> Get '[HTML] HtmlResponse
  , create :: mode :- "create" :> Get '[HTML] HtmlResponse
  , store :: mode :- Post '[HTML] HtmlResponse
  , edit :: mode :- Capture "post" PostId :> "edit" :> Get '[HTML] HtmlResponse
  , update :: mode :- Capture "post" PostId :> Post '[HTML] HtmlResponse
  }
  deriving stock (Generic)

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' renderRelativeLink

webRouteInventory :: [RouteMeta]
webRouteInventory = routeInventory (Proxy @(NamedRoutes WebRoutes))

starterPageRegistry :: Either PageRegistryError PageRegistry
starterPageRegistry = pageRegistryFromApi (Proxy @(NamedRoutes WebRoutes))
