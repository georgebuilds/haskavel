module Feature.InertiaSsrAndHistorySpec (spec) where

import Application (mkStarterWaiAppWithSsr)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Exception (SomeAsyncException, SomeException, bracket, fromException, throwIO, try)
import Control.Monad (forever)
import Data.Aeson (Value (..), eitherDecode, object)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Haskavel.Auth (Principal (..))
import Haskavel.Config (AppEnvMode (..), ConfigSource (..), ConfigSourceKind (..))
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Inertia (
  SsrCircuitBreakerConfig (..),
  SsrError (..),
  SsrPage (..),
  hXInertia,
  maxSsrResponseBytes,
 )
import Haskavel.Services (Clock (..), systemClock)
import Haskavel.Test (actingAsPrincipal, mkTestAppEnv)
import Haskavel.Web.Session (
  defaultSessionConfig,
  newInMemorySessionStore,
  putFlashClearHistory,
  resolveOrInitSession,
  revokeHandleSession,
  sessionSetCookieHeadersFromHandle,
 )
import Http.Controllers.Posts (defaultStarterViewRuntime)
import InertiaSsrClient (
  InertiaSsrConfig (..),
  SsrTarget (..),
  defaultInertiaSsrConfig,
  newHttpSsrRenderer,
  parseInertiaSsrConfigForMode,
  parseSsrTarget,
 )
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodGet,
  methodHead,
  methodPost,
  status200,
  status303,
 )
import Network.Socket (
  AddrInfo (..),
  Family (AF_INET, AF_UNIX),
  PortNumber,
  SockAddr (SockAddrUnix),
  SocketOption (ReuseAddr),
  SocketType (Stream),
  accept,
  bind,
  close,
  defaultHints,
  defaultProtocol,
  getAddrInfo,
  listen,
  setSocketOption,
  socket,
  socketPort,
 )
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Numeric (showHex)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

sendReq :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendReq app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = body
          }
    )
    app

-- | Starts a lightweight loopback HTTP/1.1 mock SSR server on 127.0.0.1:0.
withMockSsrServer ::
  (ByteString -> IO ByteString) ->
  (PortNumber -> IORef Int -> IO a) ->
  IO a
withMockSsrServer responder action = do
  callsRef <- newIORef (0 :: Int)
  let hints = defaultHints {addrSocketType = Stream}
  addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  addr <- case addrs of
    (a : _) -> pure a
    [] -> fail "Unable to resolve 127.0.0.1"
  bracket (socket AF_INET Stream defaultProtocol) close $ \listenSock -> do
    setSocketOption listenSock ReuseAddr 1
    bind listenSock (addrAddress addr)
    listen listenSock 16
    port <- socketPort listenSock
    let acceptLoop = forever $ do
          (clientSock, _) <- accept listenSock
          res <-
            try @SomeException $
              bracket (pure clientSock) close $ \s -> do
                reqChunk <- recv s 16384
                modifyIORef' callsRef (+ 1)
                respBytes <- responder reqChunk
                sendAll s respBytes
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
            _ -> pure ()
    withAsync acceptLoop $ \_ ->
      action port callsRef

http200Json :: ByteString -> ByteString
http200Json body =
  "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: "
    <> BS8.pack (show (BS.length body))
    <> "\r\nConnection: close\r\n\r\n"
    <> body

extractCookiesMap :: [Header] -> Map.Map Text Text
extractCookiesMap hdrs =
  Map.fromList
    [ (T.strip k, T.strip (T.drop 1 v))
    | (hName, hVal) <- hdrs
    , hName == "Set-Cookie"
    , let pair = fst (T.breakOn ";" (TE.decodeUtf8Lenient hVal))
          (k, v) = T.breakOn "=" pair
    , not (T.null v)
    ]

formatCookieHeader :: Map.Map Text Text -> ByteString
formatCookieHeader m =
  TE.encodeUtf8 . T.intercalate "; " $
    [k <> "=" <> v | (k, v) <- Map.toList m, not (T.null v)]

mergeCookieJars :: Map.Map Text Text -> [Header] -> Map.Map Text Text
mergeCookieJars prev hdrs =
  let incoming = extractCookiesMap hdrs
      expiredKeys =
        [ T.strip (fst (T.breakOn "=" (fst (T.breakOn ";" txt))))
        | (hName, hVal) <- hdrs
        , hName == "Set-Cookie"
        , let txt = TE.decodeUtf8Lenient hVal
        , "Max-Age=0" `T.isInfixOf` txt
        ]
      withoutExpired = foldr Map.delete prev expiredKeys
      activeIncoming = Map.filter (not . T.null) incoming
   in Map.union activeIncoming withoutExpired

spec :: Spec
spec = do
  describe "Feature.InertiaSsrAndHistorySpec SSR client hardening and circuit breaker" $ do
    it
      "rejects non-loopback SSR endpoints in Production unless opted in and bounds timeout below requestTimeout"
      $ do
        let mkSrc m = ConfigSource (\k -> (SourceProcessEnv,) <$> Map.lookup k m)
            remoteProdMap =
              Map.fromList
                [ ("INERTIA_SSR_ENABLED", "true")
                , ("INERTIA_SSR_URL", "http://ssr.remote.internal:13714/render")
                , ("INERTIA_SSR_TIMEOUT_MS", "500")
                ]
            remoteProdSrc = mkSrc remoteProdMap
        case parseInertiaSsrConfigForMode Production 30 remoteProdSrc of
          Left errs ->
            any (\e -> "INERTIA_SSR_URL" `T.isInfixOf` T.pack (show e)) errs `shouldBe` True
          Right cfg -> expectationFailure ("Expected Production remote SSR rejection, got " <> show cfg)

        let optedInProdSrc = mkSrc (Map.insert "INERTIA_SSR_ALLOW_REMOTE" "true" remoteProdMap)
        case parseInertiaSsrConfigForMode Production 30 optedInProdSrc of
          Right cfg -> cfg.ssrAllowRemoteInProduction `shouldBe` True
          Left errs -> expectationFailure ("Expected opted-in remote SSR to succeed, got " <> show errs)

        let badTimeoutSrc =
              mkSrc $
                Map.fromList
                  [ ("INERTIA_SSR_ENABLED", "true")
                  , ("INERTIA_SSR_URL", "http://127.0.0.1:13714/render")
                  , ("INERTIA_SSR_TIMEOUT_MS", "30000")
                  ]
        case parseInertiaSsrConfigForMode Production 30 badTimeoutSrc of
          Left errs ->
            any (\e -> "INERTIA_SSR_TIMEOUT_MS" `T.isInfixOf` T.pack (show e)) errs `shouldBe` True
          Right cfg -> expectationFailure ("Expected timeout ceiling rejection, got " <> show cfg)

    it "injects SSR head and body on initial HTML GET while skipping SSR on X-Inertia JSON and HEAD" $ do
      (env, _fakes) <- mkTestAppEnv
      let ssrPayload =
            "{\"head\":[\"<meta name=\\\"ssr-proof\\\" content=\\\"live\\\">\"],\"body\":\"<div id=\\\"app\\\"><main>Rendered by SSR</main></div>\"}"
      withMockSsrServer (\_ -> pure (http200Json ssrPayload)) $ \port callsRef -> do
        let ssrCfg =
              defaultInertiaSsrConfig
                { ssrEnabled = True
                , ssrEndpoint = "http://127.0.0.1:" <> T.pack (show port) <> "/render"
                , ssrTimeoutMs = 2000
                }
        renderer <- newHttpSsrRenderer env.clock ssrCfg
        app <- mkStarterWaiAppWithSsr env defaultStarterViewRuntime (Just renderer)

        -- X-Inertia JSON visit must NOT invoke SSR daemon
        rJson <- sendReq app methodGet "/login" [(hXInertia, "true")] ""
        simpleStatus rJson `shouldBe` status200
        readIORef callsRef >>= (`shouldBe` 0)

        -- HEAD request must NOT invoke SSR daemon
        rHead <- sendReq app methodHead "/login" [] ""
        simpleStatus rHead `shouldBe` status200
        readIORef callsRef >>= (`shouldBe` 0)

        -- Initial HTML GET invokes SSR once and injects head + body while keeping data-page script
        rHtml <- sendReq app methodGet "/login" [] ""
        simpleStatus rHtml `shouldBe` status200
        readIORef callsRef >>= (`shouldBe` 1)
        let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rHtml))
        htmlTxt `shouldSatisfy` T.isInfixOf "<meta name=\"ssr-proof\" content=\"live\"></head>"
        htmlTxt `shouldSatisfy` T.isInfixOf "<div id=\"app\"><main>Rendered by SSR</main></div>"
        htmlTxt `shouldSatisfy` T.isInfixOf "<script type=\"application/json\" data-page=\"app\">"

    it
      "fails open cleanly on non-JSON, oversized (> 2 MiB), timeout, unreachable, and open circuit breaker"
      $ do
        (env, _fakes) <- mkTestAppEnv
        modeRef <- newIORef ("non-json" :: Text)
        nowNsRef <- newIORef (1_000_000_000 :: Word64)
        let fakeClk = systemClock {monotonicNsec = readIORef nowNsRef}
            responder _ = do
              m <- readIORef modeRef
              case m of
                "non-json" -> pure "HTTP/1.1 200 OK\r\nContent-Length: 11\r\nConnection: close\r\n\r\n<html>bad!>"
                "oversized" ->
                  let huge = BS.replicate (maxSsrResponseBytes + 16) 0x20
                   in pure (http200Json huge)
                "timeout" -> do
                  threadDelay 400_000
                  pure (http200Json "{\"head\":[],\"body\":\"<div id=\\\"app\\\">late</div>\"}")
                _ -> pure (http200Json "{\"head\":[],\"body\":\"<div id=\\\"app\\\">ok</div>\"}")

        withMockSsrServer responder $ \port callsRef -> do
          let ssrCfg =
                defaultInertiaSsrConfig
                  { ssrEnabled = True
                  , ssrEndpoint = "http://127.0.0.1:" <> T.pack (show port) <> "/render"
                  , ssrTimeoutMs = 100
                  , ssrBreakerConfig =
                      SsrCircuitBreakerConfig
                        { ssrFailureThreshold = 3
                        , ssrCooldownMs = 60_000
                        }
                  }
          renderer <- newHttpSsrRenderer fakeClk ssrCfg
          app <- mkStarterWaiAppWithSsr env defaultStarterViewRuntime (Just renderer)

          -- Failure 1: non-JSON -> fail open 200 CSR HTML
          writeIORef modeRef "non-json"
          r1 <- sendReq app methodGet "/login" [] ""
          simpleStatus r1 `shouldBe` status200
          TE.decodeUtf8Lenient (LBS.toStrict (simpleBody r1))
            `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"

          -- Failure 2: oversized (> 2 MiB) -> fail open 200 CSR HTML
          writeIORef modeRef "oversized"
          r2 <- sendReq app methodGet "/login" [] ""
          simpleStatus r2 `shouldBe` status200
          TE.decodeUtf8Lenient (LBS.toStrict (simpleBody r2))
            `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"

          -- Failure 3: timeout -> fail open 200 CSR HTML and trips circuit breaker open
          writeIORef modeRef "timeout"
          r3 <- sendReq app methodGet "/login" [] ""
          simpleStatus r3 `shouldBe` status200
          TE.decodeUtf8Lenient (LBS.toStrict (simpleBody r3))
            `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"
          callsAtTrip <- readIORef callsRef
          callsAtTrip `shouldBe` 3

          -- While circuit is open, subsequent HTML GETs make ZERO calls to SSR daemon
          writeIORef modeRef "ok"
          r4 <- sendReq app methodGet "/login" [] ""
          simpleStatus r4 `shouldBe` status200
          TE.decodeUtf8Lenient (LBS.toStrict (simpleBody r4))
            `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"
          readIORef callsRef >>= (`shouldBe` callsAtTrip)

          -- Unreachable port also fails open cleanly to 200 CSR HTML
          let unreachableCfg =
                defaultInertiaSsrConfig
                  { ssrEnabled = True
                  , ssrEndpoint = "http://127.0.0.1:1/render"
                  , ssrTimeoutMs = 200
                  }
          unreachRenderer <- newHttpSsrRenderer systemClock unreachableCfg
          unreachApp <- mkStarterWaiAppWithSsr env defaultStarterViewRuntime (Just unreachRenderer)
          rUnreach <- sendReq unreachApp methodGet "/login" [] ""
          simpleStatus rUnreach `shouldBe` status200
          TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rUnreach))
            `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"

  describe "Feature.InertiaSsrAndHistorySpec starter logout clearHistory flow" $ do
    it
      "POST /logout expires haskavel_session (AU-07) and emits clearHistory: true once on redirected GET /login"
      $ do
        (baseEnv, _fakes) <- mkTestAppEnv
        let testPrincipal =
              Principal
                { principalId = "acct-42"
                , principalAccountId = Just 42
                , principalEmail = Just "editor@example.test"
                , principalDisplayName = Just "Editor"
                , principalRoles = ["editor"]
                , principalEmailVerified = True
                , principalSessionId = Nothing
                }
        (authedEnv, authCookie, xsrf) <- actingAsPrincipal testPrincipal baseEnv
        app <- mkStarterWaiAppWithSsr authedEnv defaultStarterViewRuntime Nothing

        -- Step 1: POST /logout revokes session (Max-Age=0) AND sets one-shot clear-history signal
        rLogout <-
          sendReq
            app
            methodPost
            "/logout"
            [ (hCookie, authCookie)
            , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrf)
            , (hContentType, "application/json")
            ]
            "{}"
        simpleStatus rLogout `shouldBe` status303
        lookup hLocation (simpleHeaders rLogout) `shouldBe` Just "/login"
        let logoutSetCookies = [TE.decodeUtf8Lenient v | (k, v) <- simpleHeaders rLogout, k == "Set-Cookie"]
        any (\c -> "haskavel_session=" `T.isPrefixOf` c && "Max-Age=0" `T.isInfixOf` c) logoutSetCookies
          `shouldBe` True
        let jar2 = mergeCookieJars Map.empty (simpleHeaders rLogout)

        -- Step 2: HEAD /login before GET /login does NOT consume clearHistory
        rHead <-
          sendReq
            app
            methodHead
            "/login"
            [ (hCookie, formatCookieHeader jar2)
            , (hXInertia, "true")
            ]
            ""
        simpleStatus rHead `shouldBe` status200
        LBS.null (simpleBody rHead) `shouldBe` True

        -- Step 3: Redirected GET /login emits clearHistory: true once and expires haskavel_clear_history
        rLogin1 <-
          sendReq
            app
            methodGet
            "/login"
            [ (hCookie, formatCookieHeader jar2)
            , (hXInertia, "true")
            ]
            ""
        simpleStatus rLogin1 `shouldBe` status200
        case eitherDecode @Value (simpleBody rLogin1) of
          Right (Object obj) -> do
            KM.lookup "component" obj `shouldBe` Just (String "Auth/Login")
            KM.lookup "clearHistory" obj `shouldBe` Just (Bool True)
          other -> expectationFailure ("Expected Auth/Login JSON envelope, got " <> show other)

        -- Step 4: Next GET /login emits clearHistory: false
        let jar3 = mergeCookieJars jar2 (simpleHeaders rLogin1)
        rLogin2 <-
          sendReq
            app
            methodGet
            "/login"
            [ (hCookie, formatCookieHeader jar3)
            , (hXInertia, "true")
            ]
            ""
        simpleStatus rLogin2 `shouldBe` status200
        case eitherDecode @Value (simpleBody rLogin2) of
          Right (Object obj) ->
            KM.lookup "clearHistory" obj `shouldBe` Just (Bool False)
          other -> expectationFailure ("Expected Auth/Login JSON envelope, got " <> show other)

    it "promotes pendingClearHistory to cookie when clearHistory is called before revokeHandleSession" $ do
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      let sec = mkSecret "0123456789abcdef0123456789abcdef01234567"
      (sh, _) <- resolveOrInitSession store sec defaultSessionConfig Nothing defaultRequest
      putFlashClearHistory sh
      revokeHandleSession sh
      hdrs <- sessionSetCookieHeadersFromHandle False sh
      let cookies = [TE.decodeUtf8Lenient v | (k, v) <- hdrs, k == "Set-Cookie"]
      any ("haskavel_clear_history=1" `T.isPrefixOf`) cookies `shouldBe` True
      any (\c -> "haskavel_session=" `T.isPrefixOf` c && "Max-Age=0" `T.isInfixOf` c) cookies
        `shouldBe` True

  describe
    "Feature.InertiaSsrAndHistorySpec chunked, integer-overflow, Unix socket, and URL parser hardening"
    $ do
      it "validates parseSsrTarget across IPv6, unix sockets, userinfo, control chars, and port bounds" $ do
        parseSsrTarget "http://[::1]:13714/render" `shouldBe` Right (SsrHttpEndpoint "::1" 13714 "/render")
        parseSsrTarget "HTTP://127.0.0.1:8080/ssr"
          `shouldBe` Right (SsrHttpEndpoint "127.0.0.1" 8080 "/ssr")
        parseSsrTarget "unix:///tmp/ssr.sock|/custom"
          `shouldBe` Right (SsrUnixSocket "/tmp/ssr.sock" "/custom")
        case parseSsrTarget "http://127.0.0.1:80@attacker.example/render" of
          Left _ -> pure ()
          Right ok -> expectationFailure ("Expected userinfo rejection, got " <> show ok)
        case parseSsrTarget "http://127.0.0.1:70000/render" of
          Left _ -> pure ()
          Right ok -> expectationFailure ("Expected out-of-range port rejection, got " <> show ok)
        case parseSsrTarget "http://127.0.0.1:13714/render\r\nX-Injected: 1" of
          Left _ -> pure ()
          Right ok -> expectationFailure ("Expected control-char rejection, got " <> show ok)

      it
        "decodes valid chunked SSR responses and rejects overflowing hex chunk sizes and overflowing Content-Length"
        $ do
          modeRef <- newIORef ("valid-chunked" :: Text)
          let responder _ = do
                m <- readIORef modeRef
                case m of
                  "valid-chunked" ->
                    let part1 = "{\"head\":[\"<title>Chunked</title>\"]," :: ByteString
                        part2 = "\"body\":\"<div id=\\\"app\\\">chunk-ok</div>\"}" :: ByteString
                        chunkFrame b = BS8.pack (showHex (BS.length b) "") <> "\r\n" <> b <> "\r\n"
                     in pure $
                          "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n"
                            <> chunkFrame part1
                            <> chunkFrame part2
                            <> "0\r\n\r\n"
                  "overflow-chunk" ->
                    pure
                      "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\nffffffff00000000\r\nhello\r\n0\r\n\r\n"
                  "bad-chunk-term" ->
                    pure
                      "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n5\r\nhelloXX0\r\n\r\n"
                  _ ->
                    pure
                      "HTTP/1.1 200 OK\r\nContent-Length: 18446744073709551616\r\nConnection: close\r\n\r\n{}"

          withMockSsrServer responder $ \port _ -> do
            let ssrCfg =
                  defaultInertiaSsrConfig
                    { ssrEnabled = True
                    , ssrEndpoint = "http://127.0.0.1:" <> T.pack (show port) <> "/render"
                    , ssrTimeoutMs = 2000
                    , ssrBreakerConfig = SsrCircuitBreakerConfig {ssrFailureThreshold = 10, ssrCooldownMs = 1000}
                    }
            renderer <- newHttpSsrRenderer systemClock ssrCfg

            writeIORef modeRef "valid-chunked"
            renderer (object [])
              >>= (`shouldBe` Right (SsrPage ["<title>Chunked</title>"] "<div id=\"app\">chunk-ok</div>"))

            writeIORef modeRef "overflow-chunk"
            resOverflowChunk <- renderer (object [])
            case resOverflowChunk of
              Left (SsrPayloadTooLarge _ _) -> pure ()
              other -> expectationFailure ("Expected SsrPayloadTooLarge for overflowing hex chunk, got " <> show other)

            writeIORef modeRef "bad-chunk-term"
            resBadTerm <- renderer (object [])
            case resBadTerm of
              Left (SsrInvalidResponse _) -> pure ()
              other ->
                expectationFailure
                  ("Expected SsrInvalidResponse for malformed chunk terminator, got " <> show other)

            writeIORef modeRef "overflow-cl"
            resOverflowCl <- renderer (object [])
            case resOverflowCl of
              Left (SsrPayloadTooLarge _ _) -> pure ()
              other ->
                expectationFailure
                  ("Expected SsrPayloadTooLarge for overflowing Content-Length, got " <> show other)

      it "communicates with a local unix:// SSR daemon socket" $
        withSystemTempDirectory "haskavel-ssr-unix" $ \tmpDir -> do
          let sockPath = tmpDir </> "ssr.sock"
              ssrPayload =
                "{\"head\":[\"<meta name=\\\"unix\\\" content=\\\"1\\\">\"],\"body\":\"<div id=\\\"app\\\">unix-ok</div>\"}"
          bracket (socket AF_UNIX Stream defaultProtocol) close $ \listenSock -> do
            bind listenSock (SockAddrUnix sockPath)
            listen listenSock 4
            let acceptOnce = do
                  (clientSock, _) <- accept listenSock
                  bracket (pure clientSock) close $ \s -> do
                    _ <- recv s 16384
                    sendAll s (http200Json ssrPayload)
            withAsync acceptOnce $ \_ -> do
              let ssrCfg =
                    defaultInertiaSsrConfig
                      { ssrEnabled = True
                      , ssrEndpoint = "unix://" <> T.pack sockPath
                      , ssrTimeoutMs = 2000
                      }
              renderer <- newHttpSsrRenderer systemClock ssrCfg
              renderer (object [])
                >>= (`shouldBe` Right (SsrPage ["<meta name=\"unix\" content=\"1\">"] "<div id=\"app\">unix-ok</div>"))
