module Framework.Web.RouteInventory
  ( RouteSurface (..)
  , RouteEntry (..)
  , renderRouteTable
  , renderRouteJson
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as T

data RouteSurface
  = BrowserSurface
  | ApiSurface
  deriving stock (Eq, Show)

instance ToJSON RouteSurface where
  toJSON BrowserSurface = "web"
  toJSON ApiSurface     = "api"

data RouteEntry = RouteEntry
  { routeName    :: Text
  , httpMethod   :: Text
  , pathPattern  :: Text
  , surface      :: RouteSurface
  , pageOrReturn :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON RouteEntry where
  toJSON r =
    object
      [ "name" .= r.routeName
      , "method" .= r.httpMethod
      , "path" .= r.pathPattern
      , "surface" .= r.surface
      , "target" .= r.pageOrReturn
      ]

renderRouteTable :: [RouteEntry] -> Text
renderRouteTable entries =
  let header = "METHOD  PATH                     NAME              SURFACE  TARGET"
      formatRow r =
        T.justifyLeft 8 ' ' r.httpMethod
          <> T.justifyLeft 25 ' ' r.pathPattern
          <> T.justifyLeft 18 ' ' r.routeName
          <> T.justifyLeft 9 ' ' (if r.surface == BrowserSurface then "web" else "api")
          <> r.pageOrReturn
   in T.unlines (header : map formatRow entries)

renderRouteJson :: [RouteEntry] -> LazyByteString
renderRouteJson = Aeson.encode
