module Routes.Api (
  ApiRoutes (..),
  AuthApiRoutes (..),
  PostsApiRoutes (..),
  apiLinks,
  apiRouteInventory,
  _verifyApiRoutesAccess,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Haskavel.Auth.Policy (
  Access,
  RouteAccessLevel (..),
  assertApiAccessDeclared,
 )
import Haskavel.Contract (ViaContract)
import Haskavel.Routing (RouteMeta (..), renderRelativeLink, routeInventory)
import Http.Requests.Auth (CurrentUserDto, LoginInput)
import Http.Requests.StorePost (PostDto, UpdatePostInput)
import Servant.API (
  Capture,
  DeleteNoContent,
  Get,
  Header,
  Headers,
  JSON,
  NamedRoutes,
  Patch,
  Post,
  ReqBody,
  (:-),
  (:>),
 )
import Servant.Links (AsLink, allFieldLinks')

data ApiRoutes mode = ApiRoutes
  { auth :: mode :- "api" :> "auth" :> NamedRoutes AuthApiRoutes
  , posts :: mode :- "api" :> "posts" :> NamedRoutes PostsApiRoutes
  }
  deriving stock (Generic)

data AuthApiRoutes mode = AuthApiRoutes
  { me :: mode :- Access 'AuthenticatedAccess :> "me" :> Get '[JSON] (ViaContract CurrentUserDto)
  , login ::
      mode
        :- Access 'PublicAccess
          :> "login"
          :> ReqBody '[JSON] (ViaContract LoginInput)
          :> Post
               '[JSON]
               ( Headers
                   '[ Header "Set-Cookie" Text
                    , Header "Set-Cookie" Text
                    ]
                   (ViaContract CurrentUserDto)
               )
  }
  deriving stock (Generic)

data PostsApiRoutes mode = PostsApiRoutes
  { show ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> Get '[JSON] (ViaContract PostDto)
  , patch ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> ReqBody '[JSON] (ViaContract UpdatePostInput)
          :> Patch '[JSON] (ViaContract PostDto)
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
          :> Capture "post" PostId
          :> "publish"
          :> Post '[JSON] (ViaContract PostDto)
  , destroy ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> DeleteNoContent
  }
  deriving stock (Generic)

apiLinks :: ApiRoutes (AsLink Text)
apiLinks = allFieldLinks' renderRelativeLink

apiRouteInventory :: [RouteMeta]
apiRouteInventory =
  [ r {routeNameParts = "api" : r.routeNameParts}
  | r <- routeInventory (Proxy @(NamedRoutes ApiRoutes))
  ]

-- | Compile-time verification witness: fails compilation if any ApiRoutes endpoint omits Access.
_verifyApiRoutesAccess :: ()
_verifyApiRoutesAccess = assertApiAccessDeclared (Proxy @(NamedRoutes ApiRoutes))
