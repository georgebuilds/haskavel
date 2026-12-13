-- Run at the repository root after building the CLI library.
import Control.Monad (unless)
import Data.List (isSuffixOf)
import Data.Set qualified as Set
import Data.Text.IO qualified as Text
import Haskavel.Cli.Skills (frameworkExposedModules, parseCabalExposedModules)
import System.Directory (listDirectory)
import System.FilePath ((</>))

main :: IO ()
main = do
  packageNames <- listDirectory "packages"
  manifests <- fmap concat $ traverse packageManifests packageNames
  actual <- Set.unions <$> traverse (fmap parseCabalExposedModules . Text.readFile) manifests
  unless (actual == frameworkExposedModules) $
    fail ("Framework module inventory differs: " <> show (actual Set.\\ frameworkExposedModules, frameworkExposedModules Set.\\ actual))
  where
    packageManifests name = do
      let path = "packages" </> name
      entries <- listDirectory path
      pure [path </> entry | entry <- entries, ".cabal" `isSuffixOf` entry]
