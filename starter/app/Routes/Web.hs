module Routes.Web (
  WebRoutes (..),
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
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
import Http.Requests.Auth (
  EmptyBody,
  ForgotPasswordInput,
  ForgotPasswordProps,
  LoginInput,
  LoginProps,
  RegisterInput,
  RegisterProps,
  ResetPasswordInput,
  ResetPasswordProps,
  VerifyEmailProps,
 )
import Http.Requests.StorePost (
  CreatePostInput,
  PostCreateProps,
  PostEditProps,
  PostsIndexProps,
  UpdatePostInput,
 )
import Laravel.Inertia (
  BrowserDelete,
  BrowserGetRedirect,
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
  { auth :: mode :- NamedRoutes AuthWebRoutes
  , posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  , htmlAuth :: mode :- "html" :> NamedRoutes HtmlAuthRoutes
  , htmlPosts :: mode :- "html" :> "posts" :> NamedRoutes HtmlPostsWebRoutes
  }
  deriving stock (Generic)

data AuthWebRoutes mode = AuthWebRoutes
  { loginPage :: mode :- "login" :> InertiaGet "Auth/Login" LoginProps
  , loginSubmit :: mode :- "login" :> BrowserPost LoginInput
  , registerPage :: mode :- "register" :> InertiaGet "Auth/Register" RegisterProps
  , registerSubmit :: mode :- "register" :> BrowserPost RegisterInput
  , logout :: mode :- "logout" :> BrowserPost EmptyBody
  , verifyNotice :: mode :- "verify-email" :> InertiaGet "Auth/VerifyEmail" VerifyEmailProps
  , verifyConsume :: mode :- "verify-email" :> Capture "token" Text :> BrowserGetRedirect
  , verifyResend :: mode :- "verify-email" :> "resend" :> BrowserPost EmptyBody
  , forgotPage :: mode :- "forgot-password" :> InertiaGet "Auth/ForgotPassword" ForgotPasswordProps
  , forgotSubmit :: mode :- "forgot-password" :> BrowserPost ForgotPasswordInput
  , resetPage ::
      mode
        :- "reset-password" :> Capture "token" Text :> InertiaGet "Auth/ResetPassword" ResetPasswordProps
  , resetSubmit :: mode :- "reset-password" :> BrowserPost ResetPasswordInput
  }
  deriving stock (Generic)

data HtmlAuthRoutes mode = HtmlAuthRoutes
  { loginPage :: mode :- "login" :> Get '[HTML] HtmlResponse
  , loginSubmit :: mode :- "login" :> Post '[HTML] HtmlResponse
  , registerPage :: mode :- "register" :> Get '[HTML] HtmlResponse
  , registerSubmit :: mode :- "register" :> Post '[HTML] HtmlResponse
  , logout :: mode :- "logout" :> Post '[HTML] HtmlResponse
  , verifyNotice :: mode :- "verify-email" :> Get '[HTML] HtmlResponse
  , verifyConsume :: mode :- "verify-email" :> Capture "token" Text :> Get '[HTML] HtmlResponse
  , verifyResend :: mode :- "verify-email" :> "resend" :> Post '[HTML] HtmlResponse
  , forgotPage :: mode :- "forgot-password" :> Get '[HTML] HtmlResponse
  , forgotSubmit :: mode :- "forgot-password" :> Post '[HTML] HtmlResponse
  , resetPage :: mode :- "reset-password" :> Capture "token" Text :> Get '[HTML] HtmlResponse
  , resetSubmit :: mode :- "reset-password" :> Post '[HTML] HtmlResponse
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
