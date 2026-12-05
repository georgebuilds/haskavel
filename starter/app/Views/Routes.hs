module Views.Routes (
  StarterRoute (..),
  starterRoutePath,
  renderStarterRoute,
  renderAbsoluteStarterRoute,
) where

import Data.Text (Text)
import Domain.Posts (PostId)
import Laravel.Views (renderAbsoluteRouteWithQuery, renderRouteWithQuery)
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

renderStarterRoute :: Render StarterRoute
renderStarterRoute = renderRouteWithQuery starterRoutePath

renderAbsoluteStarterRoute :: Text -> Render StarterRoute
renderAbsoluteStarterRoute baseOrigin = renderAbsoluteRouteWithQuery baseOrigin starterRoutePath
