module Main (main) where

import Application (acquireStarterAppEnvOrExit, mkStarterWaiAppFromConfig, starterExtensions)
import Config (StarterConfig (..), loadStarterConfigOrExit)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Core.Lifecycle (
  installShutdownHandlersWithDrainGrace,
  runServerWithGracefulShutdown,
  withResourceScope,
 )

main :: IO ()
main = do
  cfg <- loadStarterConfigOrExit starterExtensions
  withResourceScope $ \scope -> do
    env <- acquireStarterAppEnvOrExit scope cfg
    waiApp <- mkStarterWaiAppFromConfig env cfg
    let drainGrace = fromIntegral cfg.shutdownReadinessGraceMs / 1000
    installShutdownHandlersWithDrainGrace drainGrace env.shutdown env.logger
    runServerWithGracefulShutdown env.config.server env.shutdown env.logger waiApp
