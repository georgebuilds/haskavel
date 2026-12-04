module Main (main) where

import Application (mkApplication, withAppResources)
import Config (AppConfig (..), loadConfigFromEnv)
import Network.Wai.Handler.Warp qualified as Warp

main :: IO ()
main = do
  cfg <- loadConfigFromEnv
  withAppResources cfg $ \resources -> do
    app <- mkApplication resources
    Warp.run cfg.httpPort app
