module Main (main) where

import Control.Monad (unless)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Framework.Contract.TypeScript
  ( manualOverrideFixtures
  , renderContractManifestJson
  , renderTypeScriptModule
  )
import Framework.Web.RouteInventory (renderRoutesTs)
import Http.Requests.StorePost (allContractDecls, inertiaPageContractNames)
import Routes.Api (apiRouteInventory)
import Routes.Web (webRouteInventory)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))

main :: IO ()
main = do
  args <- getArgs
  let outDir =
        case args of
          ["--write", d] -> d
          _              -> "resources" </> "js" </> "generated"
      decls = allContractDecls
      routes = webRouteInventory <> apiRouteInventory
  for_ (manualOverrideFixtures decls) $ \(name, relPath) -> do
    exists <- doesFileExist relPath
    unless exists $
      die ("Missing manual contract override fixture for " <> T.unpack name <> ": " <> relPath)
  createDirectoryIfMissing True outDir
  TIO.writeFile (outDir </> "types.ts") (renderTypeScriptModule inertiaPageContractNames decls)
  TIO.writeFile (outDir </> "routes.ts") (renderRoutesTs routes)
  LBS.writeFile (outDir </> "manifest.json") (renderContractManifestJson decls)
