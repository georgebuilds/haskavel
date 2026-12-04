module Routes.Web (
  webRoutesMeta,
) where

import Laravel.Routing (RouteMeta (..))

webRoutesMeta :: [RouteMeta]
webRoutesMeta =
  [ RouteMeta
      { routeMethod = "GET"
      , routePath = "/"
      , routeName = "web.home"
      }
  ]
