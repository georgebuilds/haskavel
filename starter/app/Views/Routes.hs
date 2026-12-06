module Views.Routes (
  StarterRoute (..),
  starterRoutePath,
  renderStarterRoute,
  renderAbsoluteStarterRoute,
) where

import Data.Text (Text)
import Domain.Posts (PostId)
import Haskavel.Views (renderAbsoluteRouteWithQuery, renderRouteWithQuery)
import Http.Requests.Attachment (AttachmentId)
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
 )
import Text.Hamlet (Render)

data StarterRoute
  = RouteLogin
  | RouteRegister
  | RouteForgotPassword
  | RouteResetPassword !Text
  | RouteVerifyEmail
  | RoutePostsIndex
  | RoutePostCreate
  | RoutePostStore
  | RoutePostEdit !PostId
  | RoutePostUpdate !PostId
  | RoutePostDestroy !PostId
  | RoutePostAttachmentsStore !PostId
  | RoutePostAttachmentDownload !PostId !AttachmentId
  | RoutePostAttachmentDestroy !PostId !AttachmentId
  | RouteHtmlLogin
  | RouteHtmlLoginSubmit
  | RouteHtmlRegister
  | RouteHtmlRegisterSubmit
  | RouteHtmlLogout
  | RouteHtmlVerifyNotice
  | RouteHtmlVerifyResend
  | RouteHtmlForgotPassword
  | RouteHtmlForgotPasswordSubmit
  | RouteHtmlResetPassword !Text
  | RouteHtmlResetPasswordSubmit
  | RouteHtmlPostsIndex
  | RouteHtmlPostCreate
  | RouteHtmlPostStore
  | RouteHtmlPostEdit !PostId
  | RouteHtmlPostUpdate !PostId
  | HtmlPostAttachmentsStoreR !PostId
  | HtmlPostAttachmentsDestroyR !PostId !AttachmentId
  deriving stock (Eq, Show)

starterRoutePath :: StarterRoute -> Text
starterRoutePath r =
  case r of
    RouteLogin -> webLinks.auth.loginPage
    RouteRegister -> webLinks.auth.registerPage
    RouteForgotPassword -> webLinks.auth.forgotPage
    RouteResetPassword tok -> webLinks.auth.resetPage tok
    RouteVerifyEmail -> webLinks.auth.verifyNotice
    RoutePostsIndex -> webLinks.posts.index Nothing Nothing
    RoutePostCreate -> webLinks.posts.create
    RoutePostStore -> webLinks.posts.store
    RoutePostEdit pid -> webLinks.posts.edit pid
    RoutePostUpdate pid -> webLinks.posts.update pid
    RoutePostDestroy pid -> webLinks.posts.destroy pid
    RoutePostAttachmentsStore pid -> webLinks.posts.attachmentsStore pid
    RoutePostAttachmentDownload pid attId -> webLinks.posts.attachmentsDownload pid attId
    RoutePostAttachmentDestroy pid attId -> webLinks.posts.attachmentsDestroy pid attId
    RouteHtmlLogin -> webLinks.htmlAuth.loginPage
    RouteHtmlLoginSubmit -> webLinks.htmlAuth.loginSubmit
    RouteHtmlRegister -> webLinks.htmlAuth.registerPage
    RouteHtmlRegisterSubmit -> webLinks.htmlAuth.registerSubmit
    RouteHtmlLogout -> webLinks.htmlAuth.logout
    RouteHtmlVerifyNotice -> webLinks.htmlAuth.verifyNotice
    RouteHtmlVerifyResend -> webLinks.htmlAuth.verifyResend
    RouteHtmlForgotPassword -> webLinks.htmlAuth.forgotPage
    RouteHtmlForgotPasswordSubmit -> webLinks.htmlAuth.forgotSubmit
    RouteHtmlResetPassword tok -> webLinks.htmlAuth.resetPage tok
    RouteHtmlResetPasswordSubmit -> webLinks.htmlAuth.resetSubmit
    RouteHtmlPostsIndex -> webLinks.htmlPosts.index Nothing Nothing
    RouteHtmlPostCreate -> webLinks.htmlPosts.create
    RouteHtmlPostStore -> webLinks.htmlPosts.store
    RouteHtmlPostEdit pid -> webLinks.htmlPosts.edit pid
    RouteHtmlPostUpdate pid -> webLinks.htmlPosts.update pid
    HtmlPostAttachmentsStoreR pid -> webLinks.htmlPosts.attachmentsStore pid
    HtmlPostAttachmentsDestroyR pid attId -> webLinks.htmlPosts.attachmentsDestroy pid attId

renderStarterRoute :: Render StarterRoute
renderStarterRoute = renderRouteWithQuery starterRoutePath

renderAbsoluteStarterRoute :: Text -> Render StarterRoute
renderAbsoluteStarterRoute baseOrigin = renderAbsoluteRouteWithQuery baseOrigin starterRoutePath
