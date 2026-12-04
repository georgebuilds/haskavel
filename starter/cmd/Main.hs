module Main (main) where

import Application (starterApp)
import Network.Wai.Handler.Warp (run)

main :: IO ()
main = do
  app <- starterApp
  run 3000 app
