module Laravel.Routing (
  MountedWai (..),
  RouteMeta (..),
) where

import Data.Text (Text)
import Laravel.Extension (MountedWai (..))

data RouteMeta = RouteMeta
  { routeMethod :: !Text
  , routePath :: !Text
  , routeName :: !Text
  }
  deriving stock (Eq, Show)
