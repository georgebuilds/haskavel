module Haskavel.LifecycleSpec (spec) where

import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (AsyncCancelled, async, cancel, wait, waitCatch, withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (
  ErrorCall (..),
  IOException,
  MaskingState (MaskedInterruptible, Unmasked),
  SomeException,
  bracket,
  bracket_,
  catch,
  finally,
  fromException,
  getMaskingState,
  mask_,
  try,
 )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import GHC.IO.Exception (IOErrorType (InvalidArgument), ioe_type)
import Haskavel.Config (ServerConfig (..))
import Haskavel.Core.Lifecycle (
  DrainResult (..),
  acquireInScope,
  currentInFlightCount,
  drainInFlight,
  installShutdownHandlers,
  installShutdownHandlersWithDrainGrace,
  isShuttingDown,
  mapConcurrentlyBounded,
  newBoundedRunner,
  newResourceScope,
  newShutdownHandle,
  raceWithDeadline,
  registerCleanup,
  releaseResourceScope,
  requestShutdown,
  runServerWithGracefulShutdown,
  spawnScopedTask,
  trackInFlightMiddleware,
  withBoundedPermit,
  withMaxRequestBody,
  withMaxRequestBodyPolicy,
  withRequestTimeout,
  withResourceScope,
 )
import Haskavel.Services (LogEntry (..), LogLevel (..), Logger (..), noopLogger)
import Network.HTTP.Types (
  hAccept,
  hContentLength,
  hContentType,
  status200,
  status413,
  status503,
  status504,
 )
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
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SResponse (..),
  defaultRequest,
  request,
  runSession,
  setPath,
 )
import System.Posix.Process (getProcessID)
import System.Posix.Signals (Handler (Default), installHandler, sigINT, sigTERM, signalProcess)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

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

waitForServerReady :: Int -> Int -> IO ()
waitForServerReady _ 0 = fail "Timed out waiting for ephemeral Warp server to listen"
waitForServerReady port attempts = do
  res <- httpGetRaw port "/healthz"
  case res of
    Right body | "200 OK" `BS.isInfixOf` body -> pure ()
    _ -> do
      threadDelay 25_000
      waitForServerReady port (attempts - 1)

spec :: Spec
spec = describe "Haskavel.Core.Lifecycle (L-01..L-08)" $ do
  it "L-01: runs ResourceScope cleanups in strict LIFO order and is idempotent" $ do
    logRef <- newIORef ([] :: [Text])
    let rec label = atomicModifyIORef' logRef (\xs -> (xs <> [label], ()))
    scope <- newResourceScope
    _ <- acquireInScope scope "A" (pure ()) (\() -> rec "A")
    _ <- acquireInScope scope "B" (pure ()) (\() -> rec "B")
    _ <- acquireInScope scope "C" (pure ()) (\() -> rec "C")
    releaseResourceScope scope
    releaseResourceScope scope
    readIORef logRef >>= (`shouldBe` ["C", "B", "A"])

  it "L-02: rolls back already-acquired resources in LIFO order when a later acquisition fails" $ do
    logRef <- newIORef ([] :: [Text])
    let rec label = atomicModifyIORef' logRef (\xs -> (xs <> [label], ()))
    res <-
      try @ErrorCall $
        withResourceScope $ \scope -> do
          _ <- acquireInScope scope "A" (pure ()) (\() -> rec "A")
          _ <- acquireInScope scope "B" (pure ()) (\() -> rec "B")
          _ <- acquireInScope scope "C" (error "startup failure in C" :: IO ()) (\() -> rec "C")
          pure ()
    case res of
      Right () -> expectationFailure "Expected startup failure exception to propagate"
      Left _ -> pure ()
    readIORef logRef >>= (`shouldBe` ["B", "A"])

  it "L-03: executes remaining cleanups if one finalizer throws and preserves async cancellation" $ do
    logRef <- newIORef ([] :: [Text])
    let rec label = atomicModifyIORef' logRef (\xs -> (xs <> [label], ()))
    res <-
      try @ErrorCall $
        withResourceScope $ \scope -> do
          registerCleanup scope "A" (rec "A")
          registerCleanup scope "B" (rec "B" >> error "finalizer B failed")
          registerCleanup scope "C" (rec "C")
    case res of
      Right () -> expectationFailure "Expected ErrorCall from finalizer B"
      Left _ -> pure ()
    readIORef logRef >>= (`shouldBe` ["C", "B", "A"])

    -- Async cancellation inside withResourceScope runs all cleanups and rethrows AsyncCancelled
    cancelLogRef <- newIORef ([] :: [Text])
    started <- newEmptyMVar :: IO (MVar ())
    worker <- async $
      withResourceScope $ \scope -> do
        registerCleanup scope "X" (atomicModifyIORef' cancelLogRef (\xs -> (xs <> ["X"], ())))
        registerCleanup scope "Y" (atomicModifyIORef' cancelLogRef (\xs -> (xs <> ["Y"], ())))
        putMVar started ()
        threadDelay 10_000_000
    takeMVar started
    cancel worker
    outcome <- waitCatch worker
    case outcome of
      Right () -> expectationFailure "Expected AsyncCancelled"
      Left err ->
        case fromException @AsyncCancelled err of
          Nothing -> expectationFailure ("Expected AsyncCancelled, got: " <> show err)
          Just _ -> pure ()
    readIORef cancelLogRef >>= (`shouldBe` ["Y", "X"])

  it
    "L-04: withRequestTimeout cancels hung handler, runs bracket cleanup, logs warning, returns 504 once"
    $ do
      logsVar <- newTVarIO ([] :: [LogEntry])
      let capLogger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
              }
      cleanedUpRef <- newIORef False
      respondCountRef <- newIORef (0 :: Int)
      let slowApp :: Wai.Application
          slowApp _req respond =
            bracket_
              (pure ())
              (writeIORef cleanedUpRef True)
              ( do
                  threadDelay 500_000
                  respond (Wai.responseLBS status200 [] "too-late")
              )
          wrapped :: Wai.Application
          wrapped = withRequestTimeout 0.05 capLogger slowApp
          countingMiddleware :: Wai.Middleware
          countingMiddleware app r respond =
            app r $ \resp -> do
              atomicModifyIORef' respondCountRef (\n -> (n + 1, ()))
              respond resp
          req =
            (setPath defaultRequest "/slow-endpoint")
              { Wai.requestHeaders = [(hAccept, "application/json")]
              }
      sresp <- runSession (request req) (countingMiddleware wrapped)
      simpleStatus sresp `shouldBe` status504
      readIORef cleanedUpRef >>= (`shouldBe` True)
      readIORef respondCountRef >>= (`shouldBe` 1)
      logs <- readTVarIO logsVar
      any (\e -> e.logLevel == LogWarn && e.logMessage == "http.request.timeout") logs `shouldBe` True

  it
    "L-05: withMaxRequestBody rejects Content-Length and chunked payloads with 413 before handler runs"
    $ do
      handlerRanRef <- newIORef False
      let downstream :: Wai.Application
          downstream req respond = do
            writeIORef handlerRanRef True
            body <- Wai.strictRequestBody req
            respond (Wai.responseLBS status200 [(hContentType, "application/octet-stream")] body)
          mw = withMaxRequestBody 16 downstream

      -- Case 1: Content-Length exceeding 16 bytes
      let bigFixedReq =
            defaultRequest
              { Wai.requestHeaders = [(hContentLength, "32")]
              , Wai.requestBodyLength = Wai.KnownLength 32
              }
      fixedResp <- runSession (request bigFixedReq) mw
      simpleStatus fixedResp `shouldBe` status413
      readIORef handlerRanRef >>= (`shouldBe` False)

      -- Case 1b: 2^64 Content-Length must not wrap around to 0; rejects with 413
      let overflowFixedReq =
            defaultRequest
              { Wai.requestHeaders = [(hContentLength, "18446744073709551616")]
              , Wai.requestBodyLength = Wai.ChunkedBody
              }
      overflowResp <- runSession (request overflowFixedReq) mw
      simpleStatus overflowResp `shouldBe` status413
      readIORef handlerRanRef >>= (`shouldBe` False)

      -- Case 2: Chunked body exceeding 16 bytes (without Content-Length)
      chunksRef <- newIORef (["1234567890", "abcdefghij"] :: [ByteString])
      let nextChunk =
            atomicModifyIORef' chunksRef $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          bigChunkedReq =
            Wai.setRequestBodyChunks nextChunk $
              defaultRequest {Wai.requestBodyLength = Wai.ChunkedBody}
      chunkedResp <- runSession (request bigChunkedReq) mw
      simpleStatus chunkedResp `shouldBe` status413
      readIORef handlerRanRef >>= (`shouldBe` False)

      -- Case 3: Valid chunked body within limit passes through intact
      okChunksRef <- newIORef (["hello ", "world"] :: [ByteString])
      let nextOkChunk =
            atomicModifyIORef' okChunksRef $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          okChunkedReq =
            Wai.setRequestBodyChunks nextOkChunk $
              defaultRequest {Wai.requestBodyLength = Wai.ChunkedBody}
      okResp <- runSession (request okChunkedReq) mw
      simpleStatus okResp `shouldBe` status200
      simpleBody okResp `shouldBe` "hello world"
      readIORef handlerRanRef >>= (`shouldBe` True)

  it
    "L-05b: withMaxRequestBodyPolicy enforces per-route limits streaming chunked bodies without buffering"
    $ do
      let downstream :: Wai.Application
          downstream req respond = do
            body <- Wai.strictRequestBody req
            respond (Wai.responseLBS status200 [(hContentType, "application/octet-stream")] body)
          selectLimit r =
            case Wai.pathInfo r of
              ["upload"] -> 24
              _ -> 8
          mw = withMaxRequestBodyPolicy selectLimit downstream

      -- Default route rejects 12-byte chunked body with 413
      refDefault <- newIORef (["123456", "789012"] :: [ByteString])
      let nextDefault =
            atomicModifyIORef' refDefault $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          reqDefault =
            Wai.setRequestBodyChunks nextDefault $
              (setPath defaultRequest "/other") {Wai.requestBodyLength = Wai.ChunkedBody}
      respDefault <- runSession (request reqDefault) mw
      simpleStatus respDefault `shouldBe` status413

      -- Upload route accepts 12-byte chunked body (<= 24)
      refOk <- newIORef (["123456", "789012"] :: [ByteString])
      let nextOk =
            atomicModifyIORef' refOk $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          reqOk =
            Wai.setRequestBodyChunks nextOk $
              (setPath defaultRequest "/upload") {Wai.requestBodyLength = Wai.ChunkedBody}
      respOk <- runSession (request reqOk) mw
      simpleStatus respOk `shouldBe` status200
      simpleBody respOk `shouldBe` "123456789012"

      -- Upload route rejects 30-byte chunked body (> 24) with 413
      refOver <- newIORef (["0123456789", "0123456789", "0123456789"] :: [ByteString])
      let nextOver =
            atomicModifyIORef' refOver $ \xs ->
              case xs of
                [] -> ([], BS.empty)
                (c : cs) -> (cs, c)
          reqOver =
            Wai.setRequestBodyChunks nextOver $
              (setPath defaultRequest "/upload") {Wai.requestBodyLength = Wai.ChunkedBody}
      respOver <- runSession (request reqOver) mw
      simpleStatus respOver `shouldBe` status413

  it
    "L-06: BoundedRunner caps peak concurrency, cancels siblings on failure, and restores all permits"
    $ do
      badLimitRes <- try @IOException (newBoundedRunner 0)
      case badLimitRes of
        Right _ -> expectationFailure "Expected InvalidArgument for limit <= 0"
        Left ioErr -> ioe_type ioErr `shouldBe` InvalidArgument

      runner <- newBoundedRunner 3
      activeRef <- newIORef (0 :: Int)
      peakRef <- newIORef (0 :: Int)
      let work n = do
            cur <- atomicModifyIORef' activeRef (\a -> let a' = a + 1 in (a', a'))
            atomicModifyIORef' peakRef (\p -> (max p cur, ()))
            threadDelay 15_000
            atomicModifyIORef' activeRef (\a -> (a - 1, ()))
            pure (n * 2)
      results <- mapConcurrentlyBounded runner work ([1 .. 24] :: [Int])
      results `shouldBe` map (* 2) [1 .. 24]
      peak <- readIORef peakRef
      peak `shouldSatisfy` (<= 3)
      peak `shouldSatisfy` (>= 1)

      -- Failure cancels sibling tasks and restores all 3 permits
      siblingCancelledRef <- newIORef False
      failRes <-
        try @SomeException $
          mapConcurrentlyBounded
            runner
            ( \idx ->
                if idx == (1 :: Int)
                  then threadDelay 20_000 >> error "boom in worker 1"
                  else
                    (threadDelay 2_000_000 >> pure ())
                      `catch` (\(_ :: AsyncCancelled) -> writeIORef siblingCancelledRef True)
            )
            [1, 2, 3]
      case failRes of
        Right _ -> expectationFailure "Expected failure from worker 1"
        Left _ -> pure ()
      readIORef siblingCancelledRef >>= (`shouldBe` True)

      -- Prove all 3 permits were restored by acquiring all 3 nested permits without deadlock
      restored <-
        raceWithDeadline 0.5 $
          withBoundedPermit runner $
            withBoundedPermit runner $
              withBoundedPermit runner (pure True)
      restored `shouldBe` Just True

      -- raceWithDeadline returns Nothing when action exceeds deadline
      timedOut <- raceWithDeadline 0.02 (threadDelay 500_000 >> pure ())
      timedOut `shouldBe` Nothing

  it
    "L-07: drainInFlight returns DrainedCleanly or DrainTimedOut promptly and rejects new requests with 503"
    $ do
      handle <- newShutdownHandle
      inFlightEntered <- newEmptyMVar :: IO (MVar ())
      releaseReq <- newEmptyMVar :: IO (MVar ())
      let blockingApp :: Wai.Application
          blockingApp _req respond = do
            putMVar inFlightEntered ()
            takeMVar releaseReq
            respond (Wai.responseLBS status200 [] "done")
          tracked = trackInFlightMiddleware handle blockingApp

      worker <- async (runSession (request defaultRequest) tracked)
      takeMVar inFlightEntered
      currentInFlightCount handle >>= (`shouldBe` 1)

      -- Request shutdown: new requests immediately get 503 Service Unavailable
      requestShutdown handle
      isShuttingDown handle >>= (`shouldBe` True)
      rejectedResp <- runSession (request defaultRequest) tracked
      simpleStatus rejectedResp `shouldBe` status503

      -- While request is still hung, short drain times out with DrainTimedOut 1
      drainInFlight 0.04 handle >>= (`shouldBe` DrainTimedOut 1)

      -- Release the in-flight request; drain completes cleanly
      putMVar releaseReq ()
      resp <- wait worker
      simpleStatus resp `shouldBe` status200
      drainInFlight 0.5 handle >>= (`shouldBe` DrainedCleanly)

  it "cancels an admitted request without retaining it in the drain count" $ do
    handle <- newShutdownHandle
    entered <- newEmptyMVar
    releaseReq <- newEmptyMVar :: IO (MVar ())
    let blockingApp _req respond = do
          getMaskingState >>= putMVar entered
          takeMVar releaseReq
          respond (Wai.responseLBS status200 [] "done")
    withAsync (runSession (request defaultRequest) (trackInFlightMiddleware handle blockingApp)) $ \worker -> do
      takeMVar entered >>= (`shouldBe` Unmasked)
      currentInFlightCount handle >>= (`shouldBe` 1)
      cancel worker
      drainInFlight 0.04 handle >>= (`shouldBe` DrainedCleanly)

  it "preserves the caller's masking state in accepted and rejected response callbacks" $ do
    handle <- newShutdownHandle
    let app _req respond = respond (Wai.responseLBS status200 [] "done")
        tracked = trackInFlightMiddleware handle app
        checkResponse withMask expectedMask expectedStatus = do
          let observeMask req respond =
                withMask $
                  tracked req $ \response -> do
                    getMaskingState >>= (`shouldBe` expectedMask)
                    respond response
          response <- runSession (request defaultRequest) observeMask
          simpleStatus response `shouldBe` expectedStatus
    checkResponse id Unmasked status200
    checkResponse mask_ MaskedInterruptible status200
    requestShutdown handle
    checkResponse id Unmasked status503
    checkResponse mask_ MaskedInterruptible status503

  it "L-08: live ephemeral Warp server drains in-flight request on SIGTERM and runs LIFO cleanups" $ do
    port <- findFreePort
    cleanupOrderRef <- newIORef ([] :: [Text])
    slowEntered <- newEmptyMVar :: IO (MVar ())
    let serverCfg =
          ServerConfig
            { host = "127.0.0.1"
            , port = port
            , requestTimeout = 5
            , maxRequestBodyBytes = 1048576
            , gracefulShutdownTimeout = 5
            , trustProxyHeaders = False
            , trustedProxyCidrs = []
            }
        testApp :: Wai.Application
        testApp req respond =
          case Wai.pathInfo req of
            ["healthz"] ->
              respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "ok")
            ["slow"] -> do
              putMVar slowEntered ()
              threadDelay 250_000
              respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "slow-finished")
            _ ->
              respond (Wai.responseLBS status200 [] "other")

    oldTerm <- installHandler sigTERM Default Nothing
    oldInt <- installHandler sigINT Default Nothing
    let restoreSignals = do
          _ <- installHandler sigTERM oldTerm Nothing
          _ <- installHandler sigINT oldInt Nothing
          pure ()
    ( do
        serverAsync <- async $
          withResourceScope $ \scope -> do
            registerCleanup
              scope
              "db-pool"
              (atomicModifyIORef' cleanupOrderRef (\xs -> (xs <> ["db-pool"], ())))
            registerCleanup
              scope
              "extension-cache"
              (atomicModifyIORef' cleanupOrderRef (\xs -> (xs <> ["extension-cache"], ())))
            handle <- newShutdownHandle
            installShutdownHandlers handle noopLogger
            runServerWithGracefulShutdown serverCfg handle noopLogger testApp

        waitForServerReady port 80
        slowClient <- async (httpGetRaw port "/slow")
        takeMVar slowEntered

        -- Deliver real OS SIGTERM to trigger graceful shutdown while /slow is in flight
        pid <- getProcessID
        signalProcess sigTERM pid

        -- Wait for in-flight request to finish with HTTP 200
        slowRes <- wait slowClient
        case slowRes of
          Left err -> expectationFailure ("Expected in-flight /slow to succeed, got: " <> show err)
          Right rawResp -> do
            rawResp `shouldSatisfy` ("200 OK" `BS.isInfixOf`)
            rawResp `shouldSatisfy` ("slow-finished" `BS.isInfixOf`)

        -- Wait for server to exit cleanly and run LIFO cleanups
        wait serverAsync
        readIORef cleanupOrderRef >>= (`shouldBe` ["extension-cache", "db-pool"])

        -- Verify listener is closed / rejects new connections
        postShutdown <- httpGetRaw port "/healthz"
        case postShutdown of
          Left _ -> pure ()
          Right body ->
            if "503" `BS.isInfixOf` body
              then pure ()
              else
                expectationFailure ("Expected connection closed or 503, got: " <> show (TE.decodeUtf8Lenient body))
      )
      `finally` restoreSignals

  it
    "L-08b: installShutdownHandlersWithDrainGrace flips /readyz to 503 while keeping /healthz 200 during grace window"
    $ do
      port <- findFreePort
      let serverCfg =
            ServerConfig
              { host = "127.0.0.1"
              , port = port
              , requestTimeout = 5
              , maxRequestBodyBytes = 1048576
              , gracefulShutdownTimeout = 5
              , trustProxyHeaders = False
              , trustedProxyCidrs = []
              }
      oldTerm <- installHandler sigTERM Default Nothing
      oldInt <- installHandler sigINT Default Nothing
      let restoreSignals = do
            _ <- installHandler sigTERM oldTerm Nothing
            _ <- installHandler sigINT oldInt Nothing
            pure ()
      ( do
          handle <- newShutdownHandle
          let probeApp :: Wai.Application
              probeApp req respond =
                case Wai.pathInfo req of
                  ["healthz"] ->
                    respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{\"status\":\"ok\"}")
                  ["readyz"] -> do
                    draining <- isShuttingDown handle
                    if draining
                      then
                        respond
                          (Wai.responseLBS status503 [(hContentType, "application/json")] "{\"status\":\"draining\"}")
                      else
                        respond
                          (Wai.responseLBS status200 [(hContentType, "application/json")] "{\"status\":\"ready\"}")
                  _ ->
                    respond (Wai.responseLBS status200 [] "ok")
          serverAsync <- async $ do
            installShutdownHandlersWithDrainGrace 0.4 handle noopLogger
            runServerWithGracefulShutdown serverCfg handle noopLogger probeApp

          waitForServerReady port 80
          rReadyBefore <- httpGetRaw port "/readyz"
          either (fail . show) (`shouldSatisfy` ("200 OK" `BS.isInfixOf`)) rReadyBefore

          pid <- getProcessID
          signalProcess sigTERM pid
          threadDelay 60_000

          -- During the 400ms grace window, /readyz returns 503 draining while /healthz remains 200
          rReadyDuring <- httpGetRaw port "/readyz"
          either (fail . show) (`shouldSatisfy` ("503" `BS.isInfixOf`)) rReadyDuring
          either (fail . show) (`shouldSatisfy` ("draining" `BS.isInfixOf`)) rReadyDuring

          rHealthDuring <- httpGetRaw port "/healthz"
          either (fail . show) (`shouldSatisfy` ("200 OK" `BS.isInfixOf`)) rHealthDuring

          rNormalDuring <- httpGetRaw port "/other"
          either (fail . show) (`shouldSatisfy` ("503" `BS.isInfixOf`)) rNormalDuring

          -- Duplicate SIGTERM during grace window does not crash or prevent clean exit
          signalProcess sigTERM pid
          wait serverAsync
        )
        `finally` restoreSignals

  it
    "spawnScopedTask completes cleanly for short-lived tasks and cancels new tasks once shutting down"
    $ do
      handle <- newShutdownHandle
      doneRef <- newIORef (0 :: Int)
      let spawnShort = do
            a <- spawnScopedTask handle (atomicModifyIORef' doneRef (\n -> (n + 1, ())))
            wait a
      mapM_ (const spawnShort) ([1 .. 50] :: [Int])
      readIORef doneRef >>= (`shouldBe` 50)
      requestShutdown handle
      lateTask <- spawnScopedTask handle (threadDelay 10_000_000)
      outcome <- waitCatch lateTask
      case outcome of
        Left ex ->
          case fromException @AsyncCancelled ex of
            Just _ -> pure ()
            Nothing -> expectationFailure ("Expected AsyncCancelled, got: " <> show ex)
        Right () -> expectationFailure "Expected lateTask to be cancelled when spawned after requestShutdown"
