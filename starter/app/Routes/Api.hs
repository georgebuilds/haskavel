module Routes.Api (
  ApiRoutes (..),
  AuthApiRoutes (..),
  PostsApiRoutes (..),
  apiLinks,
  apiRouteInventory,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Http.Requests.Auth (CurrentUserDto, LoginInput)
import Http.Requests.StorePost (PostDto, UpdatePostInput)
import Laravel.Contract (ViaContract)
import Laravel.Routing (RouteMeta (..), renderRelativeLink, routeInventory)
import Servant.API (Capture, Get, JSON, NamedRoutes, Patch, Post, ReqBody, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data ApiRoutes mode = ApiRoutes
  { auth :: mode :- "api" :> "auth" :> NamedRoutes AuthApiRoutes
  , posts :: mode :- "api" :> "posts" :> NamedRoutes PostsApiRoutes
  }
  deriving stock (Generic)

data AuthApiRoutes mode = AuthApiRoutes
  { me :: mode :- "me" :> Get '[JSON] (ViaContract CurrentUserDto)
  , login ::
      mode
        :- "login" :> ReqBody '[JSON] (ViaContract LoginInput) :> Post '[JSON] (ViaContract CurrentUserDto)
  }
  deriving stock (Generic)

data PostsApiRoutes mode = PostsApiRoutes
  { show :: mode :- Capture "post" PostId :> Get '[JSON] (ViaContract PostDto)
  , patch ::
      mode
        :- Capture "post" PostId
          :> ReqBody '[JSON] (ViaContract UpdatePostInput)
          :> Patch '[JSON] (ViaContract PostDto)
  }
  deriving stock (Generic)

apiLinks :: ApiRoutes (AsLink Text)
apiLinks = allFieldLinks' renderRelativeLink

apiRouteInventory :: [RouteMeta]
apiRouteInventory =
  [ r {routeNameParts = "api" : r.routeNameParts}
  | r <- routeInventory (Proxy @(NamedRoutes ApiRoutes))
  ]
