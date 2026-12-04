module Routes.Api (
  apiRoutesMeta,
) where

import Laravel.Routing (RouteMeta (..))

apiRoutesMeta :: [RouteMeta]
apiRoutesMeta =
  [ RouteMeta
      { routeMethod = "GET"
      , routePath = "/api/health"
      , routeName = "api.health"
      }
  ]
