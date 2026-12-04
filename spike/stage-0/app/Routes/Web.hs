module Routes.Web
  ( WebRoutes (..)
  , PostsWebRoutes (..)
  , webLinks
  , webRouteInventory
  ) where

import Data.Text (Text)
import Domain.Posts (PostId)
import Framework.Web.Inertia (BrowserPut, InertiaGet)
import Framework.Web.RouteInventory (RouteEntry (..), RouteSurface (..))
import GHC.Generics (Generic)
import Http.Requests.StorePost (PostEditProps, PostsIndexProps, UpdatePostInput)
import Servant.API (Capture, NamedRoutes, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')
import Web.HttpApiData (toUrlPiece)

data WebRoutes mode = WebRoutes
  { posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index  :: mode :- InertiaGet "Posts/Index" PostsIndexProps
  , edit   :: mode :- Capture "postId" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Capture "postId" PostId :> BrowserPut UpdatePostInput
  }
  deriving stock (Generic)

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' (\lnk -> "/" <> toUrlPiece lnk)

webRouteInventory :: [RouteEntry]
webRouteInventory =
  [ RouteEntry
      { routeName = "posts.index"
      , httpMethod = "GET"
      , pathPattern = "/posts"
      , surface = BrowserSurface
      , pageOrReturn = "Page Posts/Index"
      }
  , RouteEntry
      { routeName = "posts.edit"
      , httpMethod = "GET"
      , pathPattern = "/posts/:postId/edit"
      , surface = BrowserSurface
      , pageOrReturn = "Page Posts/Edit"
      }
  , RouteEntry
      { routeName = "posts.update"
      , httpMethod = "PUT"
      , pathPattern = "/posts/:postId"
      , surface = BrowserSurface
      , pageOrReturn = "303 See Other"
      }
  ]
