module StarterBootSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (isInfixOf)
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (AI_PASSIVE),
  SocketOption (ReuseAddr),
  SocketType (Stream),
  bind,
  close,
  connect,
  defaultHints,
  getAddrInfo,
  openSocket,
  setSocketOption,
  socketPort,
 )
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Signals (sigTERM, signalProcess)
import System.Process (
  CreateProcess (..),
  StdStream (..),
  createProcess,
  getPid,
  proc,
  readCreateProcessWithExitCode,
  terminateProcess,
  waitForProcess,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

locateStarterExe :: IO FilePath
locateStarterExe = do
  mExe <- findExecutable "application"
  case mExe of
    Just path -> pure path
    Nothing -> fail "Unable to locate 'application' executable on PATH (check build-tool-depends)"

findFreePort :: IO Int
findFreePort = do
  let hints = defaultHints {addrFlags = [AI_PASSIVE], addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  case addrs of
    [] -> fail "Unable to resolve 127.0.0.1"
    (addr : _) ->
      bracket (openSocket addr) close $ \sock -> do
        setSocketOption sock ReuseAddr 1
        bind sock (addrAddress addr)
        fromIntegral <$> socketPort sock

httpGetRaw :: Int -> ByteString -> IO (Either IOException ByteString)
httpGetRaw port path =
  try @IOException $ do
    let hints = defaultHints {addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
    case addrs of
      [] -> fail "Unable to resolve loopback address"
      (addr : _) ->
        bracket (openSocket addr) close $ \sock -> do
          connect sock (addrAddress addr)
          sendAll sock ("GET " <> path <> " HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n")
          readAll sock
  where
    readAll sock = go []
      where
        go acc = do
          chunk <- recv sock 4096
          if BS.null chunk
            then pure (BS.concat (reverse acc))
            else go (chunk : acc)

waitForHealthz :: Int -> Int -> IO ByteString
waitForHealthz _ 0 = fail "Timed out waiting for starter /healthz"
waitForHealthz port attempts = do
  res <- httpGetRaw port "/healthz"
  case res of
    Right body | "200 OK" `BS.isInfixOf` body -> pure body
    _ -> do
      threadDelay 40_000
      waitForHealthz port (attempts - 1)

spec :: Spec
spec = describe "StarterBoot (C-07, L-08 process)" $ do
  it "C-07: exits with code 2 and redacted stderr diagnostics on invalid production config" $ do
    exe <- locateStarterExe
    let leakCandidate = "short-prod-secret-do-not-print"
        cp =
          (proc exe [])
            { env =
                Just
                  [ ("APP_ENV", "production")
                  , ("APP_BASE_URL", "https://prod.example.com")
                  , ("SESSION_SECRET", leakCandidate)
                  ]
            }
    (exitCode, _out, errOut) <- readCreateProcessWithExitCode cp ""
    exitCode `shouldBe` ExitFailure 2
    errOut `shouldSatisfy` ("DATABASE_URL" `isInfixOf`)
    errOut `shouldSatisfy` ("SESSION_SECRET" `isInfixOf`)
    errOut `shouldSatisfy` ("UnsafeProductionDefault" `isInfixOf`)
    errOut `shouldSatisfy` (not . (leakCandidate `isInfixOf`))

  it
    "L-08 (process): live starter executable serves /healthz on ephemeral port and exits 0 on SIGTERM"
    $ withSystemTempDirectory "laravel-hs-starter-boot"
    $ \tmpDir -> do
      exe <- locateStarterExe
      port <- findFreePort
      let cp =
            (proc exe [])
              { cwd = Just tmpDir
              , std_out = CreatePipe
              , std_err = CreatePipe
              , env =
                  Just
                    [ ("APP_ENV", "development")
                    , ("HTTP_HOST", "127.0.0.1")
                    , ("PORT", show port)
                    , ("SHUTDOWN_TIMEOUT_SECONDS", "5")
                    , ("S3_ENDPOINT", "http://127.0.0.1:9000")
                    , ("S3_REGION", "us-east-1")
                    , ("S3_BUCKET", "laravel-hs-dev")
                    , ("S3_ACCESS_KEY_ID", "minioadmin")
                    , ("S3_SECRET_ACCESS_KEY", "minioadmin")
                    ]
              }
      bracket
        (createProcess cp)
        (\(_, _, _, ph) -> terminateProcess ph)
        $ \(_, _, _, ph) -> do
          body <- waitForHealthz port 100
          body `shouldSatisfy` ("\"status\":\"ok\"" `BS.isInfixOf`)
          mPid <- getPid ph
          case mPid of
            Nothing -> expectationFailure "Expected running starter child PID"
            Just pid -> do
              signalProcess sigTERM pid
              rc <- waitForProcess ph
              rc `shouldBe` ExitSuccess
