module Main (main) where

import Application (acquireStarterAppEnv, mkStarterWaiApp, starterExtensions)
import Config (loadStarterConfigOrExit)
import Laravel.Config (CoreConfig (..))
import Laravel.Core.App (AppEnv (..))
import Laravel.Core.Lifecycle (
  installShutdownHandlers,
  runServerWithGracefulShutdown,
  withResourceScope,
 )

main :: IO ()
main = do
  cfg <- loadStarterConfigOrExit starterExtensions
  withResourceScope $ \scope -> do
    env <- acquireStarterAppEnv scope cfg
    waiApp <- mkStarterWaiApp env
    installShutdownHandlers env.shutdown env.logger
    runServerWithGracefulShutdown env.config.server env.shutdown env.logger waiApp
