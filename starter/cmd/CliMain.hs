module Main (main) where

import Application (starterExtensionList)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Cli.Command (
  CommandScope (..),
  dispatchCliWithScope,
  emptyCommandRegistry,
  registerExtensionCommands,
 )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

main :: IO ()
main = do
  args <- map T.pack <$> getArgs
  case registerExtensionCommands starterExtensionList emptyCommandRegistry of
    Left err -> do
      TIO.hPutStrLn stderr ("Failed to build starter CLI command registry: " <> err)
      exitWith (ExitFailure 1)
    Right registry -> do
      rc <- dispatchCliWithScope ScopeExtension registry args
      exitWith rc
