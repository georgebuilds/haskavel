module Haskavel.Cli.DevSupervisorSpec (spec) where

import Control.Concurrent.STM (newTVarIO)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy.Char8 qualified as BL8
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Text qualified as T
import Haskavel.Cli.Dev (
  ChangeKind (..),
  CompileErrorPolicy (..),
  DevOptions (..),
  SupervisorState (..),
  buildDevChildEnv,
  buildProxyWireRequest,
  classifyWatchedPath,
  defaultDevOptions,
  initialSupervisorState,
  injectStaleBanner,
  maxDevProxyBodyBytes,
  outerGateApp,
  parseDevOptions,
  parseGhcDiagnostic,
  parseHostPortFromUrl,
  parseRecompiledModules,
  readBoundedRequestBody,
  reloadHeaderValue,
  renderPausedErrorJson,
  renderPausedErrorPage,
  renderReloadStatusJson,
 )
import Haskavel.Core.Dev.BootStore (
  CompileDiagnostic (..),
  ReloadMode (..),
  ReloadStatus (..),
 )
import Network.HTTP.Types (methodGet, methodPost, status404, status413)
import Network.Wai qualified as Wai
import Network.Wai.Internal (ResponseReceived (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

sampleDiag :: CompileDiagnostic
sampleDiag =
  CompileDiagnostic
    { filePath = "app/Http/Controllers/Posts.hs"
    , lineNum = 42
    , colNum = 15
    , message = "Couldn't match expected type 'Int' with actual type 'Text'"
    }

spec :: Spec
spec = describe "Haskavel.Cli.Dev (Supervisor)" $ do
  describe "classifyWatchedPath" $ do
    let root = "/workspace/starter"

    it "classifies Haskell, Hamlet, .env, and .cabal changes accurately" $ do
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/Posts.hs"
        `shouldBe` Just ChangedHaskell
      classifyWatchedPath root "/workspace/starter/resources/views/posts/edit.hamlet"
        `shouldBe` Just ChangedHamlet
      classifyWatchedPath root "/workspace/starter/.env"
        `shouldBe` Just ChangedDotEnv
      classifyWatchedPath root "/workspace/starter/application.cabal"
        `shouldBe` Just ChangedCabal

    it "ignores frontend assets, build caches, git metadata, and editor temp files" $ do
      classifyWatchedPath root "/workspace/starter/resources/js/pages/Posts/Edit.vue"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/resources/css/app.css"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/dist-newstyle/build/Posts.hs"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/.git/index"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/Posts.hs.swp"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/Posts.hs~"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/Posts.hs.tmp"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/Posts.hs.bak"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/app/Http/Controllers/.Posts.hs"
        `shouldBe` Nothing

    it "SQ-11: ignores SQLite database files, WAL/SHM/journal sidecars, and .migrate.lock" $ do
      classifyWatchedPath root "/workspace/starter/database/database.sqlite"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/database/database.sqlite-wal"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/database/database.sqlite-shm"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/database/database.sqlite-journal"
        `shouldBe` Nothing
      classifyWatchedPath root "/workspace/starter/database/database.sqlite.migrate.lock"
        `shouldBe` Nothing

  describe "parseGhcDiagnostic" $ do
    it "extracts exact file, line, column, and multi-line message from GHC 9.10 errors" $ do
      let ghcOut =
            [ "[1 of 1] Compiling Http.Controllers.Posts ( app/Http/Controllers/Posts.hs, interpreted )"
            , ""
            , "app/Http/Controllers/Posts.hs:42:15-22: error: [GHC-83865]"
            , "    * Couldn't match expected type 'Int' with actual type 'Text'"
            , "    * In the expression: badExpr"
            , "Failed, 11 modules loaded."
            ]
      case parseGhcDiagnostic ghcOut of
        Nothing -> expectationFailure "Expected Just CompileDiagnostic"
        Just diag -> do
          diag.filePath `shouldBe` "app/Http/Controllers/Posts.hs"
          diag.lineNum `shouldBe` 42
          diag.colNum `shouldBe` 15
          diag.message `shouldSatisfy` T.isInfixOf "Couldn't match expected type"

    it "returns Nothing when output has no source location" $ do
      parseGhcDiagnostic ["Ok, 12 modules loaded."] `shouldBe` Nothing

  describe "parseRecompiledModules" $ do
    it "extracts recompiled module names in order from GHCi -v1 lines" $ do
      let linesIn =
            [ "[1 of 2] Compiling Domain.Posts     ( app/Domain/Posts.hs, interpreted )"
            , "[2 of 2] Compiling Http.Controllers.Posts ( app/Http/Controllers/Posts.hs, interpreted ) [Source file changed]"
            , "Ok, 12 modules loaded."
            ]
      parseRecompiledModules linesIn `shouldBe` ["Domain.Posts", "Http.Controllers.Posts"]

  describe "reloadHeaderValue" $ do
    it "formats X-Haskavel-Reload headers for every ReloadStatus" $ do
      reloadHeaderValue Booting `shouldBe` "booting; last-good-gen=0"
      reloadHeaderValue (BootFailed sampleDiag) `shouldBe` "boot-failed; last-good-gen=0"
      reloadHeaderValue ShuttingDown `shouldBe` "shutting-down"
      reloadHeaderValue (ServingCurrent 1 InitialBoot)
        `shouldBe` "serving-current; gen=1; mode=compatible"
      reloadHeaderValue (ServingCurrent 2 CompatibleSwap)
        `shouldBe` "serving-current; gen=2; mode=compatible"
      reloadHeaderValue (ServingCurrent 3 DrainedRebuild)
        `shouldBe` "serving-current; gen=3; mode=rebuilt"
      reloadHeaderValue (FailedPaused 2 sampleDiag) `shouldBe` "failed-paused; last-good-gen=2"
      reloadHeaderValue (FailedServingStale 2 sampleDiag) `shouldBe` "failed-serving-stale; stale-gen=2"
      reloadHeaderValue (Reloading 2) `shouldBe` "reloading; last-good-gen=2"
      reloadHeaderValue (DrainingAndRebuilding 2) `shouldBe` "draining-rebuilding; last-good-gen=2"

  describe "pause and serve-stale responses" $ do
    it "renders pause HTML and JSON diagnostics with exact file, line, and column" $ do
      let html = BL8.unpack (renderPausedErrorPage 2 sampleDiag)
      html `shouldSatisfy` ("app/Http/Controllers/Posts.hs:42:15" `isInfixOf`)
      html `shouldSatisfy` ("last good gen #2" `isInfixOf`)
      html `shouldSatisfy` ("Couldn't match expected type" `isInfixOf`)

      let jsonBytes = renderPausedErrorJson 2 sampleDiag
      case eitherDecode @Value jsonBytes of
        Left err -> expectationFailure ("Invalid JSON diagnostic: " <> err)
        Right (Object obj) -> do
          KM.lookup "filePath" obj `shouldBe` Just (String "app/Http/Controllers/Posts.hs")
          KM.lookup "lineNum" obj `shouldBe` Just (Number 42)
          KM.lookup "colNum" obj `shouldBe` Just (Number 15)
          KM.lookup "lastGoodGen" obj `shouldBe` Just (Number 2)
        Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

    it "injects haskavel-stale-banner after <body> or <body class=...> in serve-stale mode" $ do
      let doc1 = "<!doctype html><html><body><main>Hello</main></body></html>"
          out1 = BL8.unpack (injectStaleBanner doc1 sampleDiag)
      out1 `shouldSatisfy` ("<body><div id=\"haskavel-stale-banner\"" `isInfixOf`)
      out1 `shouldSatisfy` ("app/Http/Controllers/Posts.hs:42:15" `isInfixOf`)

      let doc2 = "<html><body class=\"app\"><div id=\"app\"></div></body></html>"
          out2 = BL8.unpack (injectStaleBanner doc2 sampleDiag)
      out2 `shouldSatisfy` ("<body class=\"app\"><div id=\"haskavel-stale-banner\"" `isInfixOf`)

    it "renders canonical reload-status JSON including viteReady" $ do
      let st =
            initialSupervisorState
              { reloadStatus = ServingCurrent 2 CompatibleSwap
              , lastGoodGen = 2
              , poolRevision = 1
              , lastReloadMode = CompatibleSwap
              , recompiledModules = ["Http.Controllers.Posts"]
              , lastDurationMs = 312.4
              , ghciPid = 12345
              }
      case eitherDecode @Value (renderReloadStatusJson st False) of
        Left err -> expectationFailure ("Invalid status JSON: " <> err)
        Right (Object obj) -> do
          KM.lookup "status" obj `shouldBe` Just (String "ServingCurrent")
          KM.lookup "generation" obj `shouldBe` Just (Number 2)
          KM.lookup "poolRevision" obj `shouldBe` Just (Number 1)
          KM.lookup "lastReloadMode" obj `shouldBe` Just (String "compatible")
          KM.lookup "viteReady" obj `shouldBe` Just (Bool False)
          KM.lookup "ghciPid" obj `shouldBe` Just (Number 12345)
        Right other -> expectationFailure ("Expected JSON object, got: " <> show other)

  describe "parseDevOptions" $ do
    it "parses valid dev flags and rejects invalid inputs" $ do
      parseDevOptions [] `shouldBe` Right defaultDevOptions
      parseDevOptions
        [ "--host"
        , "0.0.0.0"
        , "--port=3197"
        , "--vite-url"
        , "http://127.0.0.1:5174"
        , "--on-error"
        , "serve-stale"
        , "--no-vite"
        , "--drain-timeout-ms=2500"
        ]
        `shouldBe` Right
          DevOptions
            { devHost = "0.0.0.0"
            , devPort = Just 3197
            , devViteUrl = Just "http://127.0.0.1:5174"
            , devOnError = Just ServeStaleOnError
            , devNoVite = True
            , devDrainTimeoutMs = 2500
            , devHelp = False
            }
      parseDevOptions ["--on-error=pause"]
        `shouldBe` Right (defaultDevOptions {devOnError = Just PauseOnError})
      parseDevOptions ["--port", "99999"] `shouldSatisfy` isLeftVal
      parseDevOptions ["--on-error", "ignore"] `shouldSatisfy` isLeftVal
      parseDevOptions ["--unknown-flag"] `shouldSatisfy` isLeftVal

  describe "Vite URL parsing and child env helpers" $ do
    it "parses host and port from Vite URLs cleanly" $ do
      parseHostPortFromUrl "http://127.0.0.1:5173" `shouldBe` ("127.0.0.1", 5173)
      parseHostPortFromUrl "http://localhost:5179/" `shouldBe` ("localhost", 5179)
      parseHostPortFromUrl "https://dev.local" `shouldBe` ("dev.local", 443)
      parseHostPortFromUrl "http://[::1]:5174" `shouldBe` ("::1", 5174)

    it "injects VITE_DEV_SERVER_URL and APP_BASE_URL without duplicating keys" $ do
      let env =
            buildDevChildEnv
              [("PATH", "/usr/bin"), ("VITE_DEV_SERVER_URL", "http://old:1"), ("APP_BASE_URL", "http://old:2")]
              "http://127.0.0.1:5179"
              "127.0.0.1"
              3197
      lookup "VITE_DEV_SERVER_URL" env `shouldBe` Just "http://127.0.0.1:5179"
      lookup "APP_BASE_URL" env `shouldBe` Just "http://127.0.0.1:3197"
      lookup "PATH" env `shouldBe` Just "/usr/bin"
      length (filter ((== "VITE_DEV_SERVER_URL") . fst) env) `shouldBe` 1
      length (filter ((== "APP_BASE_URL") . fst) env) `shouldBe` 1

  describe "buildProxyWireRequest" $ do
    it "strips Transfer-Encoding and preserves incoming Host while emitting Content-Length" $ do
      let wire =
            buildProxyWireRequest
              41234
              "POST"
              "/posts"
              [ ("Host", "localhost:3000")
              , ("Transfer-Encoding", "chunked")
              , ("Connection", "keep-alive")
              , ("Expect", "100-continue")
              , ("X-Inertia", "true")
              ]
              "{\"title\":\"Hello\"}"
          wireStr = BS8.unpack wire
      wireStr `shouldSatisfy` ("Host: localhost:3000\r\n" `isInfixOf`)
      wireStr `shouldSatisfy` ("Content-Length: 17\r\n" `isInfixOf`)
      wireStr `shouldSatisfy` ("X-Inertia: true\r\n" `isInfixOf`)
      wireStr `shouldSatisfy` (not . ("Transfer-Encoding" `isInfixOf`))
      wireStr `shouldSatisfy` (not . ("Expect" `isInfixOf`))

    it "falls back to 127.0.0.1:<port> when Host header is absent" $ do
      let wire = buildProxyWireRequest 41234 "GET" "/__inner/stats" [] ""
      BS8.unpack wire `shouldSatisfy` ("Host: 127.0.0.1:41234\r\n" `isInfixOf`)

  describe "L-04 outerGateApp hardening" $ do
    it "blocks external requests to /__inner/gc and /__inner/stats with 404" $ do
      stateVar <-
        newTVarIO
          initialSupervisorState
            { reloadStatus = ServingCurrent 1 InitialBoot
            , lastGoodGen = 1
            , innerPort = 41234
            }
      inFlightVar <- newTVarIO (0 :: Int)
      viteReadyVar <- newTVarIO False
      let app = outerGateApp stateVar inFlightVar 1_000_000 viteReadyVar
          callReq req = do
            statusRef <- newIORef Nothing
            _ <- app req $ \resp -> do
              writeIORef statusRef (Just (Wai.responseStatus resp))
              pure ResponseReceived
            readIORef statusRef
      stGc <-
        callReq
          Wai.defaultRequest
            { Wai.requestMethod = methodPost
            , Wai.pathInfo = ["__inner", "gc"]
            , Wai.rawPathInfo = "/__inner/gc"
            }
      stStats <-
        callReq
          Wai.defaultRequest
            { Wai.requestMethod = methodGet
            , Wai.pathInfo = ["__inner", "stats"]
            , Wai.rawPathInfo = "/__inner/stats"
            }
      stGc `shouldBe` Just status404
      stStats `shouldBe` Just status404

    it "rejects oversized proxy bodies with 413 Payload Too Large" $ do
      stateVar <-
        newTVarIO
          initialSupervisorState
            { reloadStatus = ServingCurrent 1 InitialBoot
            , lastGoodGen = 1
            , innerPort = 41234
            }
      inFlightVar <- newTVarIO (0 :: Int)
      viteReadyVar <- newTVarIO False
      let app = outerGateApp stateVar inFlightVar 1_000_000 viteReadyVar
          oversizedReq =
            Wai.defaultRequest
              { Wai.requestMethod = methodPost
              , Wai.pathInfo = ["posts"]
              , Wai.rawPathInfo = "/posts"
              , Wai.requestBodyLength = Wai.KnownLength (fromIntegral (maxDevProxyBodyBytes + 1))
              }
      statusRef <- newIORef Nothing
      _ <- app oversizedReq $ \resp -> do
        writeIORef statusRef (Just (Wai.responseStatus resp))
        pure ResponseReceived
      readIORef statusRef >>= (`shouldBe` Just status413)

      -- Also verify streaming chunked body cap without KnownLength
      sentRef <- newIORef False
      let chunkedReq =
            Wai.setRequestBodyChunks
              ( do
                  sent <- readIORef sentRef
                  if sent
                    then pure BS.empty
                    else do
                      writeIORef sentRef True
                      pure (BS.replicate 32 0x61)
              )
              (Wai.defaultRequest {Wai.requestBodyLength = Wai.ChunkedBody})
      readBoundedRequestBody 16 chunkedReq >>= (`shouldBe` Left ())
  where
    isLeftVal (Left _) = True
    isLeftVal (Right _) = False
