module Main (main) where

-- Square 0.1 baseline only: links fsnotify, process, unix, and warp so the
-- footprint benchmark compiles the real spike-dev dependency set. Square 0.2
-- replaces this with the supervised GHCi pipe runner and BootStore swap.

import Application (mkTestApplication)
import Config (AppConfig (..), loadConfigFromEnv)
import Control.Concurrent.STM (newTVarIO, readTVarIO)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Network.HTTP.Types (hContentType, status200)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Directory (doesDirectoryExist)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.FSNotify (withManager)
import System.Posix.Process (getProcessID)
import System.Process (readProcess)

main :: IO ()
main = do
  args <- getArgs
  cfg <- loadConfigFromEnv
  case args of
    ["--check"] -> do
      pid <- getProcessID
      now <- getCurrentTime
      hasAppDir <- doesDirectoryExist ("." </> "app")
      ghcVer <- readProcess "ghc" ["--numeric-version"] ""
      BS8.putStrLn . TE.encodeUtf8 $
        "spike-dev baseline ready (pid="
          <> T.pack (show pid)
          <> ", appDir="
          <> T.pack (show hasAppDir)
          <> ", ghc="
          <> T.strip (T.pack ghcVer)
          <> ", bootedAt="
          <> T.pack (show now)
          <> ")"
    _ -> do
      genVar <- newTVarIO (1 :: Int)
      innerApp <- mkTestApplication
      let gateApp :: Wai.Application
          gateApp req respond =
            case Wai.pathInfo req of
              ["__dev", "reload-status"] -> do
                gen <- readTVarIO genVar
                respond $
                  Wai.responseLBS
                    status200
                    [(hContentType, "application/json; charset=utf-8")]
                    (LBS.fromStrict (TE.encodeUtf8 ("{\"status\":\"ServingCurrent\",\"generation\":" <> T.pack (show gen) <> "}")))
              _ -> innerApp req respond
      withManager $ \_mgr -> Warp.run cfg.httpPort gateApp
