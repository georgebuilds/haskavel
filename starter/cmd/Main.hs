module Main (main) where

import Application (acquireStarterAppEnv, mkStarterWaiAppFromConfig, starterExtensions)
import Config (loadStarterConfigOrExit)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Core.Lifecycle (
  installShutdownHandlers,
  runServerWithGracefulShutdown,
  withResourceScope,
 )

main :: IO ()
main = do
  cfg <- loadStarterConfigOrExit starterExtensions
  withResourceScope $ \scope -> do
    env <- acquireStarterAppEnv scope cfg
    waiApp <- mkStarterWaiAppFromConfig env cfg
    installShutdownHandlers env.shutdown env.logger
    runServerWithGracefulShutdown env.config.server env.shutdown env.logger waiApp
