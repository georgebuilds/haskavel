{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeOperators #-}

module Haskavel.PolicySpec (spec) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (encode, object, (.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Haskavel.Auth (Principal (..), anonymousPrincipal)
import Haskavel.Auth.Policy (
  Access,
  AccessContext (..),
  PolicyError (..),
  RouteAccessLevel (..),
  RouteAccessValue (..),
  assertAllRoutesDeclareAccess,
  assertApiAccessDeclared,
  evaluateRouteAccess,
  renderRouteAccessTag,
 )
import Haskavel.Routing (RouteMeta (..), routeInventory)
import Network.HTTP.Types (
  hContentType,
  methodGet,
  methodPost,
  status200,
  status401,
  status403,
  status404,
  status405,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Servant.API (DeleteNoContent, Get, JSON, NamedRoutes, Post, (:-), (:>))
import Servant.Server (
  Context (..),
  Handler,
  ServerError (..),
  err401,
  err403,
  serveWithContext,
 )
import Servant.Server.Generic (AsServerT)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

data TestPolicyRoutes mode = TestPolicyRoutes
  { pub :: mode :- Access 'PublicAccess :> "public" :> Get '[JSON] Text
  , guest :: mode :- Access 'GuestOnlyAccess :> "guest" :> Get '[JSON] Text
  , authed :: mode :- Access 'AuthenticatedAccess :> "authed" :> Get '[JSON] Text
  , verified :: mode :- Access 'VerifiedAccess :> "verified" :> Post '[JSON] Text
  , editor :: mode :- Access ('RoleAccess "editor") :> "publish" :> Post '[JSON] Text
  }
  deriving stock (Generic)

_witness :: ()
_witness = assertApiAccessDeclared (Proxy @(NamedRoutes TestPolicyRoutes))

mkPrincipal :: Bool -> [Text] -> Principal
mkPrincipal verified roles =
  Principal
    { principalId = "10"
    , principalAccountId = Just 10
    , principalEmail = Just "user@example.test"
    , principalDisplayName = Just "Test User"
    , principalRoles = roles
    , principalEmailVerified = verified
    , principalSessionId = Just "secret-sid-123"
    }

spec :: Spec
spec = describe "Haskavel.Auth.Policy (P-01, P-02, R-04)" $ do
  it
    "evaluates every RouteAccessValue accurately across anonymous, unverified, author, editor, and admin"
    $ do
      let unverified = mkPrincipal False ["author"]
          author = mkPrincipal True ["author"]
          editor = mkPrincipal True ["editor"]
          admin = mkPrincipal True ["admin"]

      renderRouteAccessTag AccessPublic `shouldBe` "public"
      renderRouteAccessTag AccessGuestOnly `shouldBe` "guest"
      renderRouteAccessTag AccessAuthenticated `shouldBe` "auth"
      renderRouteAccessTag AccessVerified `shouldBe` "verified"
      renderRouteAccessTag (AccessRole "editor") `shouldBe` "role:editor"

      evaluateRouteAccess AccessPublic Nothing `shouldBe` Right ()
      evaluateRouteAccess AccessPublic (Just author) `shouldBe` Right ()

      evaluateRouteAccess AccessGuestOnly Nothing `shouldBe` Right ()
      evaluateRouteAccess AccessGuestOnly (Just anonymousPrincipal) `shouldBe` Right ()
      evaluateRouteAccess AccessGuestOnly (Just author)
        `shouldBe` Left (PolicyForbidden "route.guest" "Already authenticated.")

      evaluateRouteAccess AccessAuthenticated Nothing `shouldBe` Left (PolicyUnauthenticated "route.auth")
      evaluateRouteAccess AccessAuthenticated (Just anonymousPrincipal)
        `shouldBe` Left (PolicyUnauthenticated "route.auth")
      evaluateRouteAccess AccessAuthenticated (Just unverified) `shouldBe` Right ()

      evaluateRouteAccess AccessVerified Nothing `shouldBe` Left (PolicyUnauthenticated "route.verified")
      evaluateRouteAccess AccessVerified (Just unverified)
        `shouldBe` Left (PolicyForbidden "route.verified" "Email address must be verified.")
      evaluateRouteAccess AccessVerified (Just author) `shouldBe` Right ()

      evaluateRouteAccess (AccessRole "editor") Nothing
        `shouldBe` Left (PolicyUnauthenticated "route.role:editor")
      evaluateRouteAccess (AccessRole "editor") (Just unverified)
        `shouldBe` Left (PolicyForbidden "route.verified" "Email address must be verified.")
      evaluateRouteAccess (AccessRole "editor") (Just author)
        `shouldBe` Left (PolicyForbidden "route.role:editor" "You do not have permission to perform this action.")
      evaluateRouteAccess (AccessRole "editor") (Just editor) `shouldBe` Right ()
      evaluateRouteAccess (AccessRole "editor") (Just admin) `shouldBe` Right ()
      evaluateRouteAccess (AccessRole "admin") (Just editor)
        `shouldBe` Left (PolicyForbidden "route.role:admin" "You do not have permission to perform this action.")
      evaluateRouteAccess (AccessRole "admin") (Just admin) `shouldBe` Right ()

  it
    "P-01 & P-02: enforces Access via Servant addAuthCheck before handler execution without masking 404/405"
    $ do
      executedRef <- newIORef False
      let mkApp mPrincipal =
            let renderErr _ _ err =
                  case err of
                    PolicyUnauthenticated _ ->
                      pure
                        err401
                          { errBody = encode (object ["error" .= ("Authentication required." :: Text)])
                          , errHeaders = [(hContentType, "application/json; charset=utf-8")]
                          }
                    PolicyForbidden _ reason ->
                      pure
                        err403
                          { errBody = encode (object ["error" .= reason])
                          , errHeaders = [(hContentType, "application/json; charset=utf-8")]
                          }
                ctx = AccessContext mPrincipal renderErr :. EmptyContext
                markAndReturn :: Text -> Handler Text
                markAndReturn tag = do
                  liftIO (writeIORef executedRef True)
                  pure tag
                srv :: TestPolicyRoutes (AsServerT Handler)
                srv =
                  TestPolicyRoutes
                    { pub = markAndReturn "public"
                    , guest = markAndReturn "guest"
                    , authed = markAndReturn "authed"
                    , verified = markAndReturn "verified"
                    , editor = markAndReturn "editor"
                    }
             in serveWithContext (Proxy @(NamedRoutes TestPolicyRoutes)) ctx srv
          send app method path =
            runSession
              ( srequest
                  SRequest
                    { simpleRequest = (setPath defaultRequest path) {Wai.requestMethod = method}
                    , simpleRequestBody = ""
                    }
              )
              app

      -- Unauthenticated POST /verified -> 401 and handler spy stays False
      writeIORef executedRef False
      rUnauth <- send (mkApp Nothing) methodPost "/verified"
      simpleStatus rUnauth `shouldBe` status401
      readIORef executedRef >>= (`shouldBe` False)

      -- Author POST /publish (RoleAccess "editor") -> 403 and handler spy stays False
      writeIORef executedRef False
      rForbid <- send (mkApp (Just (mkPrincipal True ["author"]))) methodPost "/publish"
      simpleStatus rForbid `shouldBe` status403
      readIORef executedRef >>= (`shouldBe` False)

      -- Wrong method GET /publish -> 405 Method Not Allowed (Access does not mask 405)
      r405 <- send (mkApp Nothing) methodGet "/publish"
      simpleStatus r405 `shouldBe` status405

      -- Missing path GET /does-not-exist -> 404 Not Found
      r404 <- send (mkApp Nothing) methodGet "/does-not-exist"
      simpleStatus r404 `shouldBe` status404

      -- Editor POST /publish -> 200 and handler executes
      writeIORef executedRef False
      rOk <- send (mkApp (Just (mkPrincipal True ["editor"]))) methodPost "/publish"
      simpleStatus rOk `shouldBe` status200
      readIORef executedRef >>= (`shouldBe` True)

  it "R-04: rejects undeclared RouteMeta at startup and stamps Access tags on route inventory" $ do
    let undeclaredRoute =
          RouteMeta "GET" [Left "oops"] [] ["oops"] "api:json" "undeclared" Nothing Nothing Nothing
        declaredRoute =
          RouteMeta "GET" [Left "ok"] [] ["ok"] "api:json" "public" Nothing Nothing Nothing
    assertAllRoutesDeclareAccess [declaredRoute] `shouldBe` Right ()
    assertAllRoutesDeclareAccess [declaredRoute, undeclaredRoute]
      `shouldSatisfy` either (not . null) (const False)

    let inv = routeInventory (Proxy @(Access ('RoleAccess "editor") :> "posts" :> DeleteNoContent))
    map (.routeAccess) inv `shouldBe` ["role:editor"]
    _witness `shouldBe` ()
