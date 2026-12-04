module Routes.Api
  ( ApiRoutes (..)
  , PostsApiRoutes (..)
  , apiLinks
  , apiRouteInventory
  ) where

import Data.Text (Text)
import Domain.Posts (PostId)
import Framework.Web.RouteInventory (RouteEntry (..), RouteSurface (..))
import GHC.Generics (Generic)
import Http.Requests.StorePost (PostDto, UpdatePostInput)
import Servant.API (Capture, Get, JSON, NamedRoutes, Patch, ReqBody, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')
import Web.HttpApiData (toUrlPiece)

data ApiRoutes mode = ApiRoutes
  { posts :: mode :- "api" :> "posts" :> NamedRoutes PostsApiRoutes
  }
  deriving stock (Generic)

data PostsApiRoutes mode = PostsApiRoutes
  { showPost  :: mode :- Capture "postId" PostId :> Get '[JSON] PostDto
  , patchPost :: mode :- Capture "postId" PostId :> ReqBody '[JSON] UpdatePostInput :> Patch '[JSON] PostDto
  }
  deriving stock (Generic)

apiLinks :: ApiRoutes (AsLink Text)
apiLinks = allFieldLinks' (\lnk -> "/" <> toUrlPiece lnk)

apiRouteInventory :: [RouteEntry]
apiRouteInventory =
  [ RouteEntry
      { routeName = "api.posts.show"
      , httpMethod = "GET"
      , pathPattern = "/api/posts/:postId"
      , surface = ApiSurface
      , pageOrReturn = "JSON PostDto"
      }
  , RouteEntry
      { routeName = "api.posts.patch"
      , httpMethod = "PATCH"
      , pathPattern = "/api/posts/:postId"
      , surface = ApiSurface
      , pageOrReturn = "JSON PostDto"
      }
  ]
