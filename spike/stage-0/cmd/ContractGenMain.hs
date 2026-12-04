module Main (main) where

import Data.ByteString.Lazy qualified as LBS
import Data.Text.IO qualified as TIO
import Framework.Contract.TypeScript (renderContractManifestJson, renderTypeScriptModule)
import Http.Requests.StorePost (allPostContracts)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))

main :: IO ()
main = do
  args <- getArgs
  let tsSource = renderTypeScriptModule allPostContracts
      manifestBytes = renderContractManifestJson allPostContracts
  case args of
    ["--write", outDir] -> do
      createDirectoryIfMissing True outDir
      TIO.writeFile (outDir </> "types.ts") tsSource
      LBS.writeFile (outDir </> "manifest.json") manifestBytes
    _ -> TIO.putStr tsSource
