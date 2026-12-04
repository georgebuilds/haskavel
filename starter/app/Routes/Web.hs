module Routes.Web (
  WebRoutes (..),
  PostsWebRoutes (..),
  webLinks,
  webRouteInventory,
  starterPageRegistry,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Http.Requests.StorePost (PostEditProps, PostsIndexProps, UpdatePostInput)
import Laravel.Inertia (
  BrowserDelete,
  BrowserPut,
  InertiaGet,
  PageRegistry,
  PageRegistryError,
  pageRegistryFromApi,
 )
import Laravel.Routing (RouteMeta, renderRelativeLink, routeInventory)
import Servant.API (Capture, NamedRoutes, QueryParam, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data WebRoutes mode = WebRoutes
  { posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index :: mode :- QueryParam "search" Text :> InertiaGet "Posts/Index" PostsIndexProps
  , edit :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Capture "post" PostId :> BrowserPut UpdatePostInput
  , destroy :: mode :- Capture "post" PostId :> BrowserDelete
  }
  deriving stock (Generic)

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' renderRelativeLink

webRouteInventory :: [RouteMeta]
webRouteInventory = routeInventory (Proxy @(NamedRoutes WebRoutes))

starterPageRegistry :: Either PageRegistryError PageRegistry
starterPageRegistry = pageRegistryFromApi (Proxy @(NamedRoutes WebRoutes))
