module Routes.Web (
  WebRoutes (..),
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  PostsWebRoutes (..),
  HtmlPostsWebRoutes (..),
  webLinks,
  webRouteInventory,
  starterPageRegistry,
  _verifyWebRoutesAccess,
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
import Haskavel.Inertia (
  BrowserDelete,
  BrowserGetRedirect,
  BrowserMultipartPost,
  BrowserPost,
  BrowserPut,
  InertiaGet,
  PageRegistry,
  PageRegistryError,
  pageRegistryFromApi,
 )
import Haskavel.Routing (RouteMeta, StreamDownload, renderRelativeLink, routeInventory)
import Haskavel.Views (HTML, HtmlResponse)
import Http.Requests.Attachment (AttachmentId)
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
  { loginPage :: mode :- Access 'GuestOnlyAccess :> "login" :> InertiaGet "Auth/Login" LoginProps
  , loginSubmit :: mode :- Access 'GuestOnlyAccess :> "login" :> BrowserPost LoginInput
  , registerPage ::
      mode :- Access 'GuestOnlyAccess :> "register" :> InertiaGet "Auth/Register" RegisterProps
  , registerSubmit :: mode :- Access 'GuestOnlyAccess :> "register" :> BrowserPost RegisterInput
  , logout :: mode :- Access 'AuthenticatedAccess :> "logout" :> BrowserPost EmptyBody
  , verifyNotice ::
      mode
        :- Access 'AuthenticatedAccess
          :> "verify-email"
          :> InertiaGet "Auth/VerifyEmail" VerifyEmailProps
  , verifyConsume ::
      mode :- Access 'PublicAccess :> "verify-email" :> Capture "token" Text :> BrowserGetRedirect
  , verifyResend ::
      mode :- Access 'AuthenticatedAccess :> "verify-email" :> "resend" :> BrowserPost EmptyBody
  , forgotPage ::
      mode
        :- Access 'GuestOnlyAccess
          :> "forgot-password"
          :> InertiaGet "Auth/ForgotPassword" ForgotPasswordProps
  , forgotSubmit ::
      mode :- Access 'GuestOnlyAccess :> "forgot-password" :> BrowserPost ForgotPasswordInput
  , resetPage ::
      mode
        :- Access 'GuestOnlyAccess
          :> "reset-password"
          :> Capture "token" Text
          :> InertiaGet "Auth/ResetPassword" ResetPasswordProps
  , resetSubmit ::
      mode :- Access 'GuestOnlyAccess :> "reset-password" :> BrowserPost ResetPasswordInput
  }
  deriving stock (Generic)

data HtmlAuthRoutes mode = HtmlAuthRoutes
  { loginPage :: mode :- Access 'GuestOnlyAccess :> "login" :> Get '[HTML] HtmlResponse
  , loginSubmit :: mode :- Access 'GuestOnlyAccess :> "login" :> Post '[HTML] HtmlResponse
  , registerPage :: mode :- Access 'GuestOnlyAccess :> "register" :> Get '[HTML] HtmlResponse
  , registerSubmit :: mode :- Access 'GuestOnlyAccess :> "register" :> Post '[HTML] HtmlResponse
  , logout :: mode :- Access 'AuthenticatedAccess :> "logout" :> Post '[HTML] HtmlResponse
  , verifyNotice :: mode :- Access 'AuthenticatedAccess :> "verify-email" :> Get '[HTML] HtmlResponse
  , verifyConsume ::
      mode :- Access 'PublicAccess :> "verify-email" :> Capture "token" Text :> Get '[HTML] HtmlResponse
  , verifyResend ::
      mode :- Access 'AuthenticatedAccess :> "verify-email" :> "resend" :> Post '[HTML] HtmlResponse
  , forgotPage :: mode :- Access 'GuestOnlyAccess :> "forgot-password" :> Get '[HTML] HtmlResponse
  , forgotSubmit :: mode :- Access 'GuestOnlyAccess :> "forgot-password" :> Post '[HTML] HtmlResponse
  , resetPage ::
      mode
        :- Access 'GuestOnlyAccess :> "reset-password" :> Capture "token" Text :> Get '[HTML] HtmlResponse
  , resetSubmit :: mode :- Access 'GuestOnlyAccess :> "reset-password" :> Post '[HTML] HtmlResponse
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index ::
      mode
        :- Access 'AuthenticatedAccess
          :> QueryParam "search" Text
          :> QueryParam "page" Int
          :> InertiaGet "Posts/Index" PostsIndexProps
  , create :: mode :- Access 'VerifiedAccess :> "create" :> InertiaGet "Posts/Create" PostCreateProps
  , store :: mode :- Access 'VerifiedAccess :> BrowserPost CreatePostInput
  , edit ::
      mode
        :- Access 'VerifiedAccess
          :> Capture "post" PostId
          :> "edit"
          :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Access 'VerifiedAccess :> Capture "post" PostId :> BrowserPut UpdatePostInput
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
          :> Capture "post" PostId
          :> "publish"
          :> BrowserPost EmptyBody
  , destroy :: mode :- Access 'VerifiedAccess :> Capture "post" PostId :> BrowserDelete
  , attachmentsStore ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "attachments"
          :> BrowserMultipartPost
  , attachmentsDownload ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "attachments"
          :> Capture "attachment" AttachmentId
          :> "download"
          :> StreamDownload
  , attachmentsDestroy ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "attachments"
          :> Capture "attachment" AttachmentId
          :> BrowserDelete
  }
  deriving stock (Generic)

data HtmlPostsWebRoutes mode = HtmlPostsWebRoutes
  { index ::
      mode
        :- Access 'AuthenticatedAccess
          :> QueryParam "search" Text
          :> QueryParam "page" Int
          :> Get '[HTML] HtmlResponse
  , create :: mode :- Access 'VerifiedAccess :> "create" :> Get '[HTML] HtmlResponse
  , store :: mode :- Access 'VerifiedAccess :> Post '[HTML] HtmlResponse
  , edit ::
      mode :- Access 'VerifiedAccess :> Capture "post" PostId :> "edit" :> Get '[HTML] HtmlResponse
  , update :: mode :- Access 'VerifiedAccess :> Capture "post" PostId :> Post '[HTML] HtmlResponse
  , publish ::
      mode
        :- Access ('RoleAccess "editor")
          :> Capture "post" PostId
          :> "publish"
          :> Post '[HTML] HtmlResponse
  , attachmentsStore ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "attachments"
          :> Post '[HTML] HtmlResponse
  , attachmentsDestroy ::
      mode
        :- Access 'AuthenticatedAccess
          :> Capture "post" PostId
          :> "attachments"
          :> Capture "attachment" AttachmentId
          :> "delete"
          :> Post '[HTML] HtmlResponse
  }
  deriving stock (Generic)

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' renderRelativeLink

webRouteInventory :: [RouteMeta]
webRouteInventory = routeInventory (Proxy @(NamedRoutes WebRoutes))

starterPageRegistry :: Either PageRegistryError PageRegistry
starterPageRegistry = pageRegistryFromApi (Proxy @(NamedRoutes WebRoutes))

-- | Compile-time verification witness: fails compilation if any WebRoutes endpoint omits Access.
_verifyWebRoutesAccess :: ()
_verifyWebRoutesAccess = assertApiAccessDeclared (Proxy @(NamedRoutes WebRoutes))
