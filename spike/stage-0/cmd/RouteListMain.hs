module Main (main) where

import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Text.IO qualified as TIO
import Framework.Web.RouteInventory (renderRouteJson, renderRouteTable)
import Routes.Api (apiRouteInventory)
import Routes.Web (webRouteInventory)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let allRoutes = webRouteInventory <> apiRouteInventory
  case args of
    ["--json"] -> LBS8.putStrLn (renderRouteJson allRoutes)
    _          -> TIO.putStr (renderRouteTable allRoutes)
