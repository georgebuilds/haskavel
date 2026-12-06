{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Haskavel.Auth.Policy (
  PolicyError (..),
  RouteAccessLevel (..),
  RouteAccessValue (..),
  Access,
  KnownRouteAccess (..),
  AccessContext (..),
  evaluateRouteAccess,
  renderRouteAccessTag,
  RequireDeclaredAccess,
  GRequireDeclaredAccess,
  assertApiAccessDeclared,
  assertAllRoutesDeclareAccess,
) where

import Control.Monad.IO.Class (liftIO)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (C, D, Generic (..), K1, M1, S, (:*:))
import GHC.TypeLits (ErrorMessage (..), KnownSymbol, Symbol, TypeError, symbolVal)
import Haskavel.Auth (Principal (..), hasRole, isAuthenticated)
import Haskavel.Routing (HasRouteInventory (..), RouteMeta (..), routeName, routeUri)
import Network.Wai qualified as Wai
import Servant.API (
  Capture',
  CaptureAll,
  HasLink (..),
  Header',
  NamedRoutes,
  QueryFlag,
  QueryParam',
  QueryParams,
  ReqBody',
  (:<|>),
  (:>),
 )
import Servant.API.Generic (AsApi)
import Servant.Server (HasContextEntry, HasServer (..), ServerError, getContextEntry)
import Servant.Server.Internal.Delayed (addAuthCheck)
import Servant.Server.Internal.DelayedIO (DelayedIO, delayedFailFatal, withRequest)

data PolicyError
  = -- | Action identifier (e.g. "posts.edit")
    PolicyUnauthenticated !Text
  | -- | Action identifier + public user-safe reason
    PolicyForbidden !Text !Text
  deriving stock (Eq, Show)

data RouteAccessLevel
  = PublicAccess
  | GuestOnlyAccess
  | AuthenticatedAccess
  | VerifiedAccess
  | RoleAccess Symbol

-- | Term-level reflection of RouteAccessLevel for pure evaluation and route inventory.
data RouteAccessValue
  = AccessPublic
  | AccessGuestOnly
  | AccessAuthenticated
  | AccessVerified
  | AccessRole !Text
  deriving stock (Eq, Show)

-- | Servant type-level combinator declaring the mandatory route access policy.
data Access (level :: RouteAccessLevel)

class KnownRouteAccess (level :: RouteAccessLevel) where
  reflectRouteAccess :: Proxy level -> RouteAccessValue

instance KnownRouteAccess 'PublicAccess where
  reflectRouteAccess _ = AccessPublic

instance KnownRouteAccess 'GuestOnlyAccess where
  reflectRouteAccess _ = AccessGuestOnly

instance KnownRouteAccess 'AuthenticatedAccess where
  reflectRouteAccess _ = AccessAuthenticated

instance KnownRouteAccess 'VerifiedAccess where
  reflectRouteAccess _ = AccessVerified

instance KnownSymbol r => KnownRouteAccess ('RoleAccess r) where
  reflectRouteAccess _ = AccessRole (T.pack (symbolVal (Proxy @r)))

renderRouteAccessTag :: RouteAccessValue -> Text
renderRouteAccessTag val =
  case val of
    AccessPublic -> "public"
    AccessGuestOnly -> "guest"
    AccessAuthenticated -> "auth"
    AccessVerified -> "verified"
    AccessRole roleName -> "role:" <> roleName

-- | Pure route-level access evaluator invoked both by Servant HasServer and unit tests.
evaluateRouteAccess :: RouteAccessValue -> Maybe Principal -> Either PolicyError ()
evaluateRouteAccess level mPrincipal =
  let signedIn = maybe False isAuthenticated mPrincipal
   in case level of
        AccessPublic -> Right ()
        AccessGuestOnly ->
          if signedIn
            then Left (PolicyForbidden "route.guest" "Already authenticated.")
            else Right ()
        AccessAuthenticated ->
          if signedIn
            then Right ()
            else Left (PolicyUnauthenticated "route.auth")
        AccessVerified ->
          case mPrincipal of
            Just p
              | isAuthenticated p ->
                  if p.principalEmailVerified
                    then Right ()
                    else Left (PolicyForbidden "route.verified" "Email address must be verified.")
            _ -> Left (PolicyUnauthenticated "route.verified")
        AccessRole requiredRole ->
          case mPrincipal of
            Just p
              | isAuthenticated p ->
                  if not p.principalEmailVerified
                    then Left (PolicyForbidden "route.verified" "Email address must be verified.")
                    else
                      if hasRole requiredRole p || hasRole "admin" p
                        then Right ()
                        else
                          Left
                            ( PolicyForbidden
                                ("route.role:" <> requiredRole)
                                "You do not have permission to perform this action."
                            )
            _ -> Left (PolicyUnauthenticated ("route.role:" <> requiredRole))

-- | Supplied in Servant Context per request by starter/app/Application.hs.
data AccessContext = AccessContext
  { accessPrincipal :: !(Maybe Principal)
  , accessRenderError :: !(Wai.Request -> RouteAccessValue -> PolicyError -> IO ServerError)
  }

-- | Non-orphan HasLink instance: Access does not alter generated URLs or link parameters.
instance HasLink sub => HasLink (Access level :> sub) where
  type MkLink (Access level :> sub) a = MkLink sub a
  toLink toA _ = toLink toA (Proxy @sub)

-- | Non-orphan HasRouteInventory instance: stamps routeAccess on every enclosed RouteMeta.
instance
  (KnownRouteAccess level, HasRouteInventory sub) =>
  HasRouteInventory (Access level :> sub)
  where
  routeInventory _ =
    let tag = renderRouteAccessTag (reflectRouteAccess (Proxy @level))
     in [ if r.routeAccess == "undeclared" then r {routeAccess = tag} else r
        | r <- routeInventory (Proxy @sub)
        ]

-- | Non-orphan HasServer instance: enforces access before body decoding or handler execution.
instance
  ( KnownRouteAccess level
  , HasServer sub ctx
  , HasContextEntry ctx AccessContext
  ) =>
  HasServer (Access level :> sub) ctx
  where
  type ServerT (Access level :> sub) m = ServerT sub m
  hoistServerWithContext _ pc nt s = hoistServerWithContext (Proxy @sub) pc nt s
  route Proxy ctx subserver =
    let accessCtx :: AccessContext
        accessCtx = getContextEntry ctx
        levelVal = reflectRouteAccess (Proxy @level)
        authCheck :: DelayedIO ()
        authCheck = withRequest $ \req ->
          case evaluateRouteAccess levelVal accessCtx.accessPrincipal of
            Right () -> pure ()
            Left policyErr -> do
              srvErr <- liftIO (accessCtx.accessRenderError req levelVal policyErr)
              delayedFailFatal srvErr
     in route (Proxy @sub) ctx (addAuthCheck (const <$> subserver) authCheck)

-- | Compile-time guard: fails compilation with TypeError if any route branch lacks an Access combinator.
type family RequireDeclaredAccess (api :: Type) :: Constraint where
  RequireDeclaredAccess (Access level :> sub) = ()
  RequireDeclaredAccess (a :<|> b) = (RequireDeclaredAccess a, RequireDeclaredAccess b)
  RequireDeclaredAccess (NamedRoutes routes) = GRequireDeclaredAccess (Rep (routes AsApi))
  RequireDeclaredAccess ((seg :: Symbol) :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (Capture' mods name a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (CaptureAll name a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (QueryParam' m name a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (QueryParams name a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (QueryFlag name :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (ReqBody' mods ct a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess (Header' mods name a :> sub) = RequireDeclaredAccess sub
  RequireDeclaredAccess leaf =
    TypeError
      ( 'Text "Route endpoint is missing an explicit `Access` policy declaration:"
          ':$$: 'Text "  "
          ':<>: 'ShowType leaf
          ':$$: 'Text "Wrap the route or route group in `Access 'PublicAccess :>`, `Access 'GuestOnlyAccess :>`,"
          ':$$: 'Text
                  "`Access 'AuthenticatedAccess :>`, `Access 'VerifiedAccess :>`, or `Access ('RoleAccess \"...\") :>`."
      )

type family GRequireDeclaredAccess (rep :: Type -> Type) :: Constraint where
  GRequireDeclaredAccess (M1 D c f) = GRequireDeclaredAccess f
  GRequireDeclaredAccess (M1 C c f) = GRequireDeclaredAccess f
  GRequireDeclaredAccess (a :*: b) = (GRequireDeclaredAccess a, GRequireDeclaredAccess b)
  GRequireDeclaredAccess (M1 S s (K1 i t)) = RequireDeclaredAccess t

assertApiAccessDeclared :: RequireDeclaredAccess api => Proxy api -> ()
assertApiAccessDeclared _ = ()

-- | Startup runtime guard: ensures that a Servant route or mounted WAI app does not boot with "undeclared" access.
assertAllRoutesDeclareAccess :: [RouteMeta] -> Either [Text] ()
assertAllRoutesDeclareAccess routes =
  let undeclared =
        [ "Route '"
            <> routeName r
            <> "' ("
            <> r.routeMethod
            <> " "
            <> routeUri r
            <> ") does not declare an Access policy."
        | r <- routes
        , let acc = T.strip r.routeAccess
        , T.null acc || acc == "undeclared"
        ]
   in if null undeclared then Right () else Left undeclared
