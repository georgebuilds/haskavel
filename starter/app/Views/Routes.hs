module Views.Routes (
  StarterRoute (..),
  starterRoutePath,
  renderStarterRoute,
  renderAbsoluteStarterRoute,
) where

import Data.Text (Text)
import Domain.Posts (PostId)
import Laravel.Views (renderAbsoluteRouteWithQuery, renderRouteWithQuery)
import Routes.Web (HtmlPostsWebRoutes (..), PostsWebRoutes (..), WebRoutes (..), webLinks)
import Text.Hamlet (Render)

data StarterRoute
  = RoutePostsIndex
  | RoutePostCreate
  | RoutePostStore
  | RoutePostEdit !PostId
  | RoutePostUpdate !PostId
  | RoutePostDestroy !PostId
  | RouteHtmlPostsIndex
  | RouteHtmlPostCreate
  | RouteHtmlPostStore
  | RouteHtmlPostEdit !PostId
  | RouteHtmlPostUpdate !PostId
  deriving stock (Eq, Show)

starterRoutePath :: StarterRoute -> Text
starterRoutePath r =
  case r of
    RoutePostsIndex -> webLinks.posts.index Nothing Nothing
    RoutePostCreate -> webLinks.posts.create
    RoutePostStore -> webLinks.posts.store
    RoutePostEdit pid -> webLinks.posts.edit pid
    RoutePostUpdate pid -> webLinks.posts.update pid
    RoutePostDestroy pid -> webLinks.posts.destroy pid
    RouteHtmlPostsIndex -> webLinks.htmlPosts.index Nothing Nothing
    RouteHtmlPostCreate -> webLinks.htmlPosts.create
    RouteHtmlPostStore -> webLinks.htmlPosts.store
    RouteHtmlPostEdit pid -> webLinks.htmlPosts.edit pid
    RouteHtmlPostUpdate pid -> webLinks.htmlPosts.update pid

renderStarterRoute :: Render StarterRoute
renderStarterRoute = renderRouteWithQuery starterRoutePath

renderAbsoluteStarterRoute :: Text -> Render StarterRoute
renderAbsoluteStarterRoute baseOrigin = renderAbsoluteRouteWithQuery baseOrigin starterRoutePath
