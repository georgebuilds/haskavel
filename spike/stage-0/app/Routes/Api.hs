module Routes.Api
  ( ApiRoutes (..)
  , PostsApiRoutes (..)
  , apiLinks
  , apiRouteInventory
  ) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import Framework.Contract (ViaContract)
import Framework.Web.RouteInventory (RouteMeta (..), routeInventory)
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
  { show  :: mode :- Capture "post" PostId :> Get '[JSON] (ViaContract PostDto)
  , patch :: mode :- Capture "post" PostId :> ReqBody '[JSON] (ViaContract UpdatePostInput) :> Patch '[JSON] (ViaContract PostDto)
  }
  deriving stock (Generic)

apiLinks :: ApiRoutes (AsLink Text)
apiLinks = allFieldLinks' (\l -> "/" <> toUrlPiece l)

apiRouteInventory :: [RouteMeta]
apiRouteInventory =
  [ r { routeNameParts = "api" : r.routeNameParts }
  | r <- routeInventory (Proxy @(NamedRoutes ApiRoutes))
  ]
