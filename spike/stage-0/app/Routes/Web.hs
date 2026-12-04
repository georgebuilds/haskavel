module Routes.Web
  ( WebRoutes (..)
  , PostsWebRoutes (..)
  , webLinks
  , webRouteInventory
  ) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import Framework.Web.Inertia (BrowserPut, InertiaGet)
import Framework.Web.RouteInventory (RouteMeta, routeInventory)
import GHC.Generics (Generic)
import Http.Requests.StorePost (PostEditProps, PostsIndexProps, UpdatePostInput)
import Servant.API (Capture, NamedRoutes, (:-), (:>))
import Servant.Links (AsLink, Link, allFieldLinks')
import Web.HttpApiData (toUrlPiece)

data WebRoutes mode = WebRoutes
  { posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index  :: mode :- InertiaGet "Posts/Index" PostsIndexProps
  , edit   :: mode :- Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Capture "post" PostId :> BrowserPut UpdatePostInput
  }
  deriving stock (Generic)

renderRelativeLink :: Link -> Text
renderRelativeLink l = "/" <> toUrlPiece l

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' renderRelativeLink

webRouteInventory :: [RouteMeta]
webRouteInventory = routeInventory (Proxy @(NamedRoutes WebRoutes))
