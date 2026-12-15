module Haskavel.SecuritySpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Data.Aeson (object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Config (AppEnvMode (..), CoreConfig (..), ServerConfig (..), defaultCoreConfig)
import Haskavel.Config.Secret (isMemorySqliteTarget, mkDatabaseUrl, mkSecret)
import Haskavel.Services (LogEntry (..), LogLevel (..), Logger (..), systemClock)
import Haskavel.Web.Security (
  BodyLimitOverride (..),
  BrowserSecurityConfig (..),
  CsrfRejectionReason (..),
  IpAddr (..),
  ParsedCidr (..),
  ProxyResolution (..),
  SecretAuditConfig (..),
  SecretLeakFinding (..),
  SecurityHeadersConfig (..),
  assertNoSecretLeak,
  defaultBrowserSecurityConfig,
  defaultSecretAuditConfig,
  defaultSecurityHeadersConfig,
  effectiveSecureCookies,
  extractMultipartCsrfToken,
  extractUrlEncodedCsrfToken,
  ipMatchesCidr,
  isRequestSessionAuthenticated,
  parseCidr,
  parseTrustedProxyCidrs,
  resolveProxyContext,
  sockAddrToIpAddr,
  verifyBrowserCsrfMiddleware,
  verifySameOriginHeaders,
  withRouteBodyLimits,
  withSecurityHeaders,
 )
import Haskavel.Web.Session (
  SessionRecord (..),
  SessionStore (..),
  defaultSessionConfig,
  newInMemorySessionStore,
  resolveSessionLazy,
  rotateHandleSession,
  sanitizeSafeRelativeUrl,
  sessionCookieName,
  sessionSetCookieHeaders,
  signSessionToken,
  withRequestSessionMemoization,
 )
import Network.HTTP.Types (
  hContentLength,
  hContentType,
  hCookie,
  hHost,
  hOrigin,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status413,
  statusCode,
 )
import Network.Socket (
  SockAddr (..),
  tupleToHostAddress,
  tupleToHostAddress6,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

mkIpv4 :: (Int, Int, Int, Int) -> SockAddr
mkIpv4 (a, b, c, d) =
  SockAddrInet
    12345
    (tupleToHostAddress (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))

mkIpv6 :: (Int, Int, Int, Int, Int, Int, Int, Int) -> SockAddr
mkIpv6 (a, b, c, d, e, f, g, h) =
  SockAddrInet6
    12345
    0
    ( tupleToHostAddress6
        ( fromIntegral a
        , fromIntegral b
        , fromIntegral c
        , fromIntegral d
        , fromIntegral e
        , fromIntegral f
        , fromIntegral g
        , fromIntegral h
        )
    )
    0

spec :: Spec
spec = describe "Haskavel.Web.Security (S-02..S-08, R-01)" $ do
  it "S-02: ignores spoofed X-Forwarded-For and X-Forwarded-Proto from untrusted direct peers" $ do
    cidrs <- either (fail . T.unpack) pure (parseTrustedProxyCidrs ["10.0.0.0/8", "::1/128"])
    let spoofedReq =
          defaultRequest
            { Wai.remoteHost = mkIpv4 (203, 0, 113, 50)
            , Wai.requestHeaders =
                [ ("X-Forwarded-For", "127.0.0.1")
                , ("X-Forwarded-Proto", "https")
                ]
            }
        res = resolveProxyContext True cidrs spoofedReq
    res.resolvedClientIp `shouldBe` "203.0.113.50"
    res.resolvedIsHttps `shouldBe` False
    res.peerWasTrustedProxy `shouldBe` False

    -- Also ignored when trustProxyHeaders == False even if peer is inside CIDR
    let disabledReq = spoofedReq {Wai.remoteHost = mkIpv4 (10, 1, 2, 3)}
        resDisabled = resolveProxyContext False cidrs disabledReq
    resDisabled.resolvedClientIp `shouldBe` "10.1.2.3"
    resDisabled.resolvedIsHttps `shouldBe` False
    resDisabled.peerWasTrustedProxy `shouldBe` False

  it
    "S-03: resolves rightmost untrusted client IP and HTTPS across IPv4, IPv6, and IPv4-mapped IPv6 proxies"
    $ do
      cidrs <- either (fail . T.unpack) pure (parseTrustedProxyCidrs ["10.0.0.0/8", "::1/128"])
      let proxiedV4 =
            defaultRequest
              { Wai.remoteHost = mkIpv4 (10, 1, 2, 3)
              , Wai.requestHeaders =
                  [ ("X-Forwarded-For", "198.51.100.1, 198.51.100.9, 10.2.3.4")
                  , ("X-Forwarded-Proto", "https")
                  ]
              }
          resV4 = resolveProxyContext True cidrs proxiedV4
      resV4.resolvedClientIp `shouldBe` "198.51.100.9"
      resV4.resolvedIsHttps `shouldBe` True
      resV4.peerWasTrustedProxy `shouldBe` True

      -- IPv6 ::1 trusted proxy
      let proxiedV6 =
            defaultRequest
              { Wai.remoteHost = mkIpv6 (0, 0, 0, 0, 0, 0, 0, 1)
              , Wai.requestHeaders =
                  [ ("X-Forwarded-For", "198.51.100.42")
                  , ("X-Forwarded-Proto", "https")
                  ]
              }
          resV6 = resolveProxyContext True cidrs proxiedV6
      resV6.resolvedClientIp `shouldBe` "198.51.100.42"
      resV6.resolvedIsHttps `shouldBe` True
      resV6.peerWasTrustedProxy `shouldBe` True

      -- Dual-stack IPv4-mapped IPv6 ::ffff:10.1.2.3 normalizes to IpV4 10.1.2.3 and matches 10.0.0.0/8
      let mappedAddr = mkIpv6 (0, 0, 0, 0, 0, 0xFFFF, 0x0A01, 0x0203)
      case sockAddrToIpAddr mappedAddr of
        Just ip@(IpV4 _) -> any (ipMatchesCidr ip) cidrs `shouldBe` True
        other -> expectationFailure ("Expected normalized IpV4, got: " <> show other)
      let resMapped = resolveProxyContext True cidrs (proxiedV4 {Wai.remoteHost = mappedAddr})
      resMapped.resolvedClientIp `shouldBe` "198.51.100.9"
      resMapped.resolvedIsHttps `shouldBe` True
      resMapped.peerWasTrustedProxy `shouldBe` True

      -- Malformed CIDRs rejected cleanly
      parseCidr "10.0.0.1" `shouldSatisfy` either (const True) (const False)
      parseCidr "10.0.0.1/33" `shouldSatisfy` either (const True) (const False)
      parseCidr "::1/129" `shouldSatisfy` either (const True) (const False)
      case parseCidr "10.0.0.0/8" of
        Right (CidrV4 _ 8) -> pure ()
        other -> expectationFailure ("Expected CidrV4 /8, got: " <> show other)

  it
    "S-04: applies secure cookie defaults in Production or trusted HTTPS with HttpOnly and SameSite=Lax"
    $ do
      effectiveSecureCookies Development False `shouldBe` False
      effectiveSecureCookies Development True `shouldBe` True
      effectiveSecureCookies Test False `shouldBe` False
      effectiveSecureCookies Test True `shouldBe` True
      effectiveSecureCookies Production False `shouldBe` True
      effectiveSecureCookies Production True `shouldBe` True

      store <- newInMemorySessionStore systemClock defaultSessionConfig
      (sid, rec) <- store.createSession (Just 1) (Just "127.0.0.1") Nothing
      let secKey = mkSecret "security-spec-cookie-secret-key-at-least-32-bytes"
          prodHdrs = sessionSetCookieHeaders (effectiveSecureCookies Production False) secKey sid rec.csrfToken
          httpsHdrs = sessionSetCookieHeaders (effectiveSecureCookies Development True) secKey sid rec.csrfToken
          checkCookieAttrs hdrs = do
            case [v | (_, v) <- hdrs, "haskavel_session=" `BS.isPrefixOf` v] of
              [sessV] -> do
                sessV `shouldSatisfy` BS.isInfixOf "Secure"
                sessV `shouldSatisfy` BS.isInfixOf "HttpOnly"
                sessV `shouldSatisfy` BS.isInfixOf "SameSite=Lax"
                sessV `shouldSatisfy` BS.isInfixOf "Path=/"
              other -> expectationFailure ("Expected 1 haskavel_session Set-Cookie, got: " <> show other)
            case [v | (_, v) <- hdrs, "XSRF-TOKEN=" `BS.isPrefixOf` v] of
              [xsrfV] -> do
                xsrfV `shouldSatisfy` BS.isInfixOf "Secure"
                xsrfV `shouldSatisfy` (not . BS.isInfixOf "HttpOnly")
                xsrfV `shouldSatisfy` BS.isInfixOf "SameSite=Lax"
                xsrfV `shouldSatisfy` BS.isInfixOf "Path=/"
              other -> expectationFailure ("Expected 1 XSRF-TOKEN Set-Cookie, got: " <> show other)
      checkCookieAttrs prodHdrs
      checkCookieAttrs httpsHdrs

  it
    "S-05 & S-06: rejects cross-site origins and missing/bad CSRF tokens (419), and replays URL-encoded and multipart bodies intact"
    $ do
      logsVar <- newTVarIO ([] :: [LogEntry])
      let logger =
            Logger
              { minLogLevel = LogDebug
              , writeLog = \e -> atomically (modifyTVar' logsVar (<> [e]))
              }
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      (sid, rec) <- store.createSession (Just 1) (Just "127.0.0.1") Nothing
      let cfg =
            defaultCoreConfig
              { appEnv = Test
              , appBaseUrl = "http://127.0.0.1:3000"
              , sessionSecret = mkSecret "csrf-middleware-test-secret-with-plenty-of-bytes-123"
              }
          signedCookie = sessionCookieName <> "=" <> signSessionToken cfg.sessionSecret sid
          secCfg = defaultBrowserSecurityConfig cfg [] store logger (const (pure True))
      seenBodyRef <- newIORef ("" :: ByteString)
      let innerApp :: Wai.Application
          innerApp req respond = do
            b <- LBS.toStrict <$> Wai.strictRequestBody req
            writeIORef seenBodyRef b
            respond (Wai.responseLBS status200 [(hContentType, "text/plain")] (LBS.fromStrict b))
          protected = verifyBrowserCsrfMiddleware secCfg innerApp
          send m path hdrs body =
            runSession
              ( srequest
                  SRequest
                    { simpleRequest =
                        (setPath defaultRequest path)
                          { Wai.requestMethod = m
                          , Wai.requestHeaders = hdrs
                          }
                    , simpleRequestBody = body
                    }
              )
              protected

      -- Pure origin & token extraction checks
      let proxyHttp = ProxyResolution "127.0.0.1" False False
      verifySameOriginHeaders
        "http://127.0.0.1:3000"
        proxyHttp
        (defaultRequest {Wai.requestHeaders = [("Sec-Fetch-Site", "cross-site")]})
        `shouldBe` Left (CrossSiteFetchMetadata "cross-site")
      verifySameOriginHeaders
        "http://127.0.0.1:3000"
        proxyHttp
        (defaultRequest {Wai.requestHeaders = [(hOrigin, "null")]})
        `shouldBe` Left (OriginMismatch "null")
      verifySameOriginHeaders
        "http://127.0.0.1:3000"
        proxyHttp
        (defaultRequest {Wai.requestHeaders = [(hOrigin, "https://evil.example")]})
        `shouldBe` Left (OriginMismatch "https://evil.example")
      verifySameOriginHeaders
        "http://127.0.0.1:3000"
        proxyHttp
        ( defaultRequest
            { Wai.requestHeaders = [(hOrigin, "http://127.0.0.1:3000"), (hHost, "127.0.0.1:3000")]
            }
        )
        `shouldBe` Right ()

      extractUrlEncodedCsrfToken "_token=abc123&title=Hello" `shouldBe` Just "abc123"
      let boundary = "----TestBoundary7MA4YWxkTrZu0gW"
          multipartBytes =
            "--"
              <> boundary
              <> "\r\nContent-Disposition: form-data; name=\"_token\"\r\n\r\n"
              <> TE.encodeUtf8 rec.csrfToken
              <> "\r\n--"
              <> boundary
              <> "\r\nContent-Disposition: form-data; name=\"file\"; filename=\"demo.bin\"\r\n\r\n"
              <> BS.replicate 80_000 0x41
              <> "\r\n--"
              <> boundary
              <> "--\r\n"
      extractMultipartCsrfToken boundary (BS.take 1024 multipartBytes) `shouldBe` Just rec.csrfToken

      -- Cross-site Origin rejected with 419 even when CSRF token matches
      writeIORef seenBodyRef ""
      rEvilOrigin <-
        send
          methodPut
          "/posts/1"
          [ (hCookie, signedCookie)
          , ("X-XSRF-TOKEN", TE.encodeUtf8 rec.csrfToken)
          , (hOrigin, "https://evil.example")
          , (hContentType, "application/json")
          ]
          "{\"title\":\"bad\"}"
      statusCode (simpleStatus rEvilOrigin) `shouldBe` 419
      readIORef seenBodyRef >>= (`shouldBe` "")

      -- Sec-Fetch-Site: cross-site rejected with 419 even when CSRF token matches
      rCrossSite <-
        send
          methodPost
          "/posts"
          [ (hCookie, signedCookie)
          , ("X-XSRF-TOKEN", TE.encodeUtf8 rec.csrfToken)
          , ("Sec-Fetch-Site", "cross-site")
          ]
          ""
      statusCode (simpleStatus rCrossSite) `shouldBe` 419

      -- Multipart upload with tampered _token rejected with 419 before handler runs
      let badMultipart =
            "--"
              <> boundary
              <> "\r\nContent-Disposition: form-data; name=\"_token\"\r\n\r\ntampered\r\n--"
              <> boundary
              <> "--\r\n"
      rBadMp <-
        send
          methodPost
          "/posts/1/attachments"
          [(hCookie, signedCookie), (hContentType, "multipart/form-data; boundary=" <> boundary)]
          (LBS.fromStrict badMultipart)
      statusCode (simpleStatus rBadMp) `shouldBe` 419
      readIORef seenBodyRef >>= (`shouldBe` "")

      -- Warn logs recorded http.security.csrf_rejected without logging raw token
      logs <- readTVarIO logsVar
      any (\e -> e.logLevel == LogWarn && e.logMessage == "http.security.csrf_rejected") logs
        `shouldBe` True
      all (\e -> not (rec.csrfToken `T.isInfixOf` T.pack (show e.logFields))) logs `shouldBe` True

      -- Valid URL-encoded _token passes and replays full body byte-for-byte
      let urlBody = "_token=" <> TE.encodeUtf8 rec.csrfToken <> "&title=Hello+World"
      rUrlOk <-
        send
          methodPost
          "/html/posts"
          [ (hCookie, signedCookie)
          , (hOrigin, "http://127.0.0.1:3000")
          , (hContentType, "application/x-www-form-urlencoded")
          ]
          (LBS.fromStrict urlBody)
      simpleStatus rUrlOk `shouldBe` status200
      readIORef seenBodyRef >>= (`shouldBe` urlBody)

      -- Valid multipart _token (> 64 KiB payload) passes and replays entire stream byte-for-byte
      rMpOk <-
        send
          methodPost
          "/posts/1/attachments"
          [ (hCookie, signedCookie)
          , (hOrigin, "http://127.0.0.1:3000")
          , (hContentType, "multipart/form-data; boundary=" <> boundary)
          ]
          (LBS.fromStrict multipartBytes)
      simpleStatus rMpOk `shouldBe` status200
      readIORef seenBodyRef >>= (`shouldBe` multipartBytes)

  it
    "S-07: attaches default security headers and Cache-Control: no-store, private on authenticated HTML/Inertia responses"
    $ do
      let htmlApp _ respond =
            respond (Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")] "<p>ok</p>")
          inertiaApp _ respond =
            respond
              ( Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8"), ("X-Inertia", "true")]
                  "{}"
              )
          assetApp _ respond =
            respond
              ( Wai.responseLBS
                  status200
                  [ (hContentType, "application/javascript; charset=utf-8")
                  , ("Cache-Control", "public, max-age=31536000, immutable")
                  ]
                  "console.log(1);"
              )
          runWith authed app =
            runSession
              ( srequest
                  SRequest
                    { simpleRequest = (setPath defaultRequest "/") {Wai.requestMethod = methodGet}
                    , simpleRequestBody = ""
                    }
              )
              (withSecurityHeaders defaultSecurityHeadersConfig (const (pure authed)) app)

      rAuthedHtml <- runWith True htmlApp
      lookup "X-Content-Type-Options" (simpleHeaders rAuthedHtml) `shouldBe` Just "nosniff"
      lookup "X-Frame-Options" (simpleHeaders rAuthedHtml) `shouldBe` Just "DENY"
      lookup "Referrer-Policy" (simpleHeaders rAuthedHtml)
        `shouldBe` Just "strict-origin-when-cross-origin"
      lookup "Cache-Control" (simpleHeaders rAuthedHtml) `shouldBe` Just "no-store, private"

      rAuthedInertia <- runWith True inertiaApp
      lookup "Cache-Control" (simpleHeaders rAuthedInertia) `shouldBe` Just "no-store, private"

      rAnonHtml <- runWith False htmlApp
      lookup "X-Content-Type-Options" (simpleHeaders rAnonHtml) `shouldBe` Just "nosniff"
      lookup "Cache-Control" (simpleHeaders rAnonHtml) `shouldBe` Nothing

      -- Static JS assets keep immutable cache even if request is authenticated
      rAsset <- runWith True assetApp
      lookup "Cache-Control" (simpleHeaders rAsset)
        `shouldBe` Just "public, max-age=31536000, immutable"

  it "S-08: enforces 1 MiB default body limit (413) and explicit 10 MiB upload route override" $ do
    let uploadOverride =
          BodyLimitOverride
            { bloMethod = methodPost
            , bloPathMatcher = \segs ->
                case segs of
                  ["posts", _, "attachments"] -> True
                  _ -> False
            , bloMaxBytes = 10 * 1024 * 1024
            , bloLabel = "posts.attachments.upload"
            }
        echoLenApp req respond = do
          b <- Wai.strictRequestBody req
          respond
            (Wai.responseLBS status200 [] (LBS.fromStrict (TE.encodeUtf8 (T.pack (show (LBS.length b))))))
        app = withRouteBodyLimits (1024 * 1024) [uploadOverride] echoLenApp
        sendWithLen method path len =
          runSession
            ( srequest
                SRequest
                  { simpleRequest =
                      (setPath defaultRequest path)
                        { Wai.requestMethod = method
                        , Wai.requestHeaders = [(hContentLength, TE.encodeUtf8 (T.pack (show len)))]
                        , Wai.requestBodyLength = Wai.KnownLength (fromIntegral len)
                        }
                  , simpleRequestBody = LBS.replicate (fromIntegral len) 0x61
                  }
            )
            app
        sendChunked method path len =
          runSession
            ( srequest
                SRequest
                  { simpleRequest =
                      (setPath defaultRequest path)
                        { Wai.requestMethod = method
                        , Wai.requestBodyLength = Wai.ChunkedBody
                        }
                  , simpleRequestBody = LBS.replicate (fromIntegral len) 0x62
                  }
            )
            app

    -- 1.5 MiB on default route PUT /posts/1 -> 413 (both Content-Length and chunked)
    rDefaultLen <- sendWithLen methodPut "/posts/1" (1_572_864 :: Int)
    simpleStatus rDefaultLen `shouldBe` status413
    rDefaultChunked <- sendChunked methodPut "/posts/1" (1_572_864 :: Int)
    simpleStatus rDefaultChunked `shouldBe` status413

    -- 2 MiB on upload route POST /posts/1/attachments -> 200
    rUploadOk <- sendWithLen methodPost "/posts/1/attachments" (2_097_152 :: Int)
    simpleStatus rUploadOk `shouldBe` status200

    -- 11 MiB on upload route POST /posts/1/attachments -> 413
    rUploadTooBig <- sendWithLen methodPost "/posts/1/attachments" (11_534_336 :: Int)
    simpleStatus rUploadTooBig `shouldBe` status413

  it
    "R-01: assertNoSecretLeak detects forbidden keys and nested canary values without echoing secrets, while allowing csrfToken"
    $ do
      let rawSec = "super-secret-session-signing-key-canary-9876543210"
          rawDbPw = "DbCanaryPassword99!"
          cfg =
            defaultCoreConfig
              { sessionSecret = mkSecret (TE.encodeUtf8 rawSec)
              , databaseUrl =
                  mkDatabaseUrl
                    (TE.encodeUtf8 ("postgresql://app:" <> rawDbPw <> "@127.0.0.1:5432/prod"))
              }
          auditCfg =
            (defaultSecretAuditConfig cfg)
              { canarySecretValues =
                  (defaultSecretAuditConfig cfg).canarySecretValues <> ["$argon2id$v=19$canary-hash"]
              }

          cleanPayload =
            object
              [ "component" .= ("Posts/Index" :: Text)
              , "props"
                  .= object
                    [ "csrfToken" .= ("safe-public-csrf-token" :: Text)
                    , "title" .= ("Hello World" :: Text)
                    ]
              ]
      assertNoSecretLeak auditCfg cleanPayload `shouldBe` Right ()

      let leakyPayload =
            object
              [ "props"
                  .= object
                    [ "csrfToken" .= ("safe-public-csrf-token" :: Text)
                    , "passwordHash" .= ("hidden" :: Text)
                    , "nested"
                        .= [ object
                               [ "debugNote" .= ("leaked " <> rawDbPw)
                               , "extra" .= ("contains " <> rawSec)
                               , "hashDump" .= ("$argon2id$v=19$canary-hash" :: Text)
                               ]
                           ]
                    ]
              ]
      case assertNoSecretLeak auditCfg leakyPayload of
        Right () -> expectationFailure "Expected assertNoSecretLeak to flag forbidden key and canaries"
        Left findings -> do
          any
            (\f -> case f of ForbiddenKeyLeak p k -> p == "props.passwordHash" && k == "passwordHash"; _ -> False)
            findings
            `shouldBe` True
          length [f | f@SecretValueLeak {} <- findings] `shouldSatisfy` (>= 3)
          -- Findings must NEVER echo raw secret strings
          let rendered = T.pack (show findings)
          rendered `shouldSatisfy` (not . T.isInfixOf rawSec)
          rendered `shouldSatisfy` (not . T.isInfixOf rawDbPw)
          rendered `shouldSatisfy` (not . T.isInfixOf "$argon2id$v=19$canary-hash")

  it
    "withSecurityHeaders skips isAuthed on explicitly cached non-HTML responses and emits no-store on authenticated unannotated JSON/HTML/Inertia"
    $ do
      callCountRef <- newIORef (0 :: Int)
      let countingIsAuthed _ = do
            n <- readIORef callCountRef
            writeIORef callCountRef (n + 1)
            pure True
          innerApp req respond =
            case Wai.pathInfo req of
              ["asset"] ->
                respond
                  ( Wai.responseLBS
                      status200
                      [ (hContentType, "application/javascript")
                      , ("Cache-Control", "public, max-age=31536000, immutable")
                      ]
                      "console.log(1)"
                  )
              ["public-api"] ->
                respond
                  ( Wai.responseLBS
                      status200
                      [ (hContentType, "application/json")
                      , ("Cache-Control", "public, max-age=60")
                      ]
                      "{\"public\":true}"
                  )
              ["api"] ->
                respond (Wai.responseLBS status200 [(hContentType, "application/json")] "{}")
              ["html"] ->
                respond (Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")] "<p>ok</p>")
              _ ->
                respond (Wai.responseLBS status200 [("X-Inertia", "true"), (hContentType, "application/json")] "{}")
          app = withSecurityHeaders defaultSecurityHeadersConfig countingIsAuthed innerApp
          anonApp = withSecurityHeaders defaultSecurityHeadersConfig (const (pure False)) innerApp
          sendPath targetApp p =
            runSession
              (srequest SRequest {simpleRequest = setPath defaultRequest p, simpleRequestBody = ""})
              targetApp

      rAsset <- sendPath app "/asset"
      lookup "Cache-Control" (simpleHeaders rAsset)
        `shouldBe` Just "public, max-age=31536000, immutable"
      rPublicApi <- sendPath app "/public-api"
      lookup "Cache-Control" (simpleHeaders rPublicApi)
        `shouldBe` Just "public, max-age=60"
      readIORef callCountRef >>= (`shouldBe` 0)

      rApi <- sendPath app "/api"
      lookup "Cache-Control" (simpleHeaders rApi) `shouldBe` Just "no-store, private"
      readIORef callCountRef >>= (`shouldBe` 1)

      rAnonApi <- sendPath anonApp "/api"
      lookup "Cache-Control" (simpleHeaders rAnonApi) `shouldBe` Nothing

      rHtml <- sendPath app "/html"
      lookup "Cache-Control" (simpleHeaders rHtml) `shouldBe` Just "no-store, private"
      readIORef callCountRef >>= (`shouldBe` 2)

      rInertia <- sendPath app "/inertia"
      lookup "Cache-Control" (simpleHeaders rInertia) `shouldBe` Just "no-store, private"
      readIORef callCountRef >>= (`shouldBe` 3)

  it
    "verifyBrowserCsrfMiddleware invokes csrfErrorResponseHook and forwards verified _token header downstream"
    $ do
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      let secKey = mkSecret "csrf-hook-spec-secret-key-at-least-32-bytes-long!"
          cfg = defaultCoreConfig {sessionSecret = secKey}
          noopLog = Logger {minLogLevel = LogError, writeLog = \_ -> pure ()}
      (sid, rec) <- store.createSession Nothing Nothing Nothing
      let cookieHdr = sessionCookieName <> "=" <> signSessionToken secKey sid
          customHook _ =
            pure
              ( Just
                  ( Wai.responseLBS
                      (Wai.responseStatus (Wai.responseLBS (toEnum 419) [] ""))
                      [("X-Custom-419", "yes")]
                      "custom"
                  )
              )
          secCfg =
            (defaultBrowserSecurityConfig cfg [] store noopLog (const (pure False)))
              { csrfErrorResponseHook = Just customHook
              }
          echoCsrfHdrApp req respond =
            let tok = maybe "" id (lookup "X-CSRF-Token" (Wai.requestHeaders req))
             in respond (Wai.responseLBS status200 [] (LBS.fromStrict tok))
          app = verifyBrowserCsrfMiddleware secCfg echoCsrfHdrApp

      -- Invalid token triggers custom 419 hook
      rBad <-
        runSession
          ( srequest
              SRequest
                { simpleRequest =
                    (setPath defaultRequest "/posts")
                      { Wai.requestMethod = methodPost
                      , Wai.requestHeaders = [(hCookie, cookieHdr), (hOrigin, "http://127.0.0.1:3000")]
                      }
                , simpleRequestBody = ""
                }
          )
          app
      lookup "X-Custom-419" (simpleHeaders rBad) `shouldBe` Just "yes"

      -- Valid URL-encoded _token propagates X-CSRF-Token downstream for Inertia/form handlers
      rGood <-
        runSession
          ( srequest
              SRequest
                { simpleRequest =
                    (setPath defaultRequest "/posts")
                      { Wai.requestMethod = methodPost
                      , Wai.requestHeaders =
                          [ (hCookie, cookieHdr)
                          , (hOrigin, "http://127.0.0.1:3000")
                          , (hContentType, "application/x-www-form-urlencoded")
                          ]
                      }
                , simpleRequestBody = LBS.fromStrict ("_token=" <> TE.encodeUtf8 rec.csrfToken)
                }
          )
          app
      simpleStatus rGood `shouldBe` status200
      simpleBody rGood `shouldBe` LBS.fromStrict (TE.encodeUtf8 rec.csrfToken)

  it
    "L-06: matches multipart _token only on exact Content-Disposition name boundaries and bounds form buffering"
    $ do
      let boundary = "----SpecBoundary123"
          multipartBody =
            BS.concat
              [ "------SpecBoundary123\r\n"
              , "Content-Disposition: form-data; name=_token_extra\r\n\r\n"
              , "wrong-prefix-token\r\n"
              , "------SpecBoundary123\r\n"
              , "Content-Disposition: form-data; name=\"_token\"\r\n\r\n"
              , "real-csrf-token\r\n"
              , "------SpecBoundary123--\r\n"
              ]
      extractMultipartCsrfToken boundary multipartBody `shouldBe` Just "real-csrf-token"

      let prefixOnlyBody =
            BS.concat
              [ "------SpecBoundary123\r\n"
              , "Content-Disposition: form-data; name=_token_extra\r\n\r\n"
              , "wrong-prefix-token\r\n"
              , "------SpecBoundary123--\r\n"
              ]
      extractMultipartCsrfToken boundary prefixOnlyBody `shouldBe` Nothing

      -- Standalone verifyBrowserCsrfMiddleware rejects oversized URL-encoded body with 413
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      let secKey = mkSecret "csrf-bodycap-spec-secret-key-at-least-32-bytes-long!"
          cfg =
            defaultCoreConfig
              { sessionSecret = secKey
              , server = defaultCoreConfig.server {maxRequestBodyBytes = 32}
              }
          noopLog = Logger {minLogLevel = LogError, writeLog = \_ -> pure ()}
      (sid, _rec) <- store.createSession Nothing Nothing Nothing
      let cookieHdr = sessionCookieName <> "=" <> signSessionToken secKey sid
          secCfg = defaultBrowserSecurityConfig cfg [] store noopLog (const (pure False))
          app = verifyBrowserCsrfMiddleware secCfg (\_ respond -> respond (Wai.responseLBS status200 [] "ok"))
      rBig <-
        runSession
          ( srequest
              SRequest
                { simpleRequest =
                    (setPath defaultRequest "/posts")
                      { Wai.requestMethod = methodPost
                      , Wai.requestHeaders =
                          [ (hCookie, cookieHdr)
                          , (hOrigin, "http://127.0.0.1:3000")
                          , (hContentType, "application/x-www-form-urlencoded")
                          ]
                      }
                , simpleRequestBody = LBS.fromStrict ("_token=" <> BS.replicate 64 0x61)
                }
          )
          app
      simpleStatus rBig `shouldBe` toEnum 413

  it
    "L-01: memoizes session lookup across middleware layers and adds HSTS and post-login Cache-Control"
    $ do
      baseStore <- newInMemorySessionStore systemClock defaultSessionConfig
      loadCountRef <- newIORef (0 :: Int)
      let countingStore =
            baseStore
              { loadSession = \sid -> do
                  n <- readIORef loadCountRef
                  writeIORef loadCountRef (n + 1)
                  baseStore.loadSession sid
              }
          secKey = mkSecret "memo-session-spec-secret-key-at-least-32-bytes-long!"
          cfg = defaultCoreConfig {sessionSecret = secKey}
          noopLog = Logger {minLogLevel = LogError, writeLog = \_ -> pure ()}
      (sid, rec) <- countingStore.createSession (Just 42) Nothing Nothing
      let cookieHdr = sessionCookieName <> "=" <> signSessionToken secKey sid
          secCfg =
            ( defaultBrowserSecurityConfig
                cfg
                []
                countingStore
                noopLog
                (isRequestSessionAuthenticated cfg countingStore)
            )
              { securityHeaders =
                  defaultSecurityHeadersConfig
                    { strictTransportSecurity = Just "max-age=31536000; includeSubDomains"
                    }
              }
          handlerApp req respond = do
            (sh, _) <- resolveSessionLazy countingStore secKey defaultSessionConfig Nothing req
            _ <- pure sh
            respond (Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")] "<p>ok</p>")
          stack =
            withRequestSessionMemoization
              . withSecurityHeaders secCfg.securityHeaders secCfg.isRequestAuthed
              . verifyBrowserCsrfMiddleware secCfg
              $ handlerApp
      resp <-
        runSession
          ( srequest
              SRequest
                { simpleRequest =
                    (setPath defaultRequest "/posts")
                      { Wai.requestMethod = methodPost
                      , Wai.requestHeaders =
                          [ (hCookie, cookieHdr)
                          , (hOrigin, "http://127.0.0.1:3000")
                          , ("X-CSRF-Token", TE.encodeUtf8 rec.csrfToken)
                          ]
                      }
                , simpleRequestBody = ""
                }
          )
          stack
      simpleStatus resp `shouldBe` status200
      lookup "Strict-Transport-Security" (simpleHeaders resp)
        `shouldBe` Just "max-age=31536000; includeSubDomains"
      lookup "Cache-Control" (simpleHeaders resp) `shouldBe` Just "no-store, private"
      -- CSRF + resolveSessionLazy + isRequestSessionAuthenticated share 1 store.loadSession call
      readIORef loadCountRef >>= (`shouldBe` 1)

      -- Direct login redirect (Set-Cookie + rotateHandleSession) receives Cache-Control: no-store, private
      let loginHandler req respond = do
            (sh, _) <- resolveSessionLazy countingStore secKey defaultSessionConfig Nothing req
            _ <- rotateHandleSession sh (Just 99)
            respond
              ( Wai.responseLBS
                  (toEnum 303)
                  [("Set-Cookie", sessionCookieName <> "=new-token; Path=/; HttpOnly")]
                  ""
              )
          loginStack =
            withRequestSessionMemoization
              . withSecurityHeaders defaultSecurityHeadersConfig (isRequestSessionAuthenticated cfg countingStore)
              $ loginHandler
      loginResp <-
        runSession
          (srequest SRequest {simpleRequest = setPath defaultRequest "/login", simpleRequestBody = ""})
          loginStack
      lookup "Cache-Control" (simpleHeaders loginResp) `shouldBe` Just "no-store, private"

  it
    "hardens relative redirects, duplicate forwarded headers, guest Set-Cookie caching, SQLite URI memory detection, CSRF body overrides, and DB password canaries"
    $ do
      -- Relative redirect sanitization rejects tabs, C0/DEL control chars, and backslashes
      sanitizeSafeRelativeUrl "/\t/evil.test" `shouldBe` Nothing
      sanitizeSafeRelativeUrl "/\t\\evil.test" `shouldBe` Nothing
      sanitizeSafeRelativeUrl "/foo\\bar" `shouldBe` Nothing
      sanitizeSafeRelativeUrl "/ok\x7f/path" `shouldBe` Nothing
      sanitizeSafeRelativeUrl "/posts?page=2" `shouldBe` Just "/posts?page=2"

      -- Duplicate X-Forwarded-For / X-Forwarded-Proto combine headers and fail closed on unparseable hops
      cidrs <- either (fail . show) pure (parseTrustedProxyCidrs ["10.0.0.0/8"])
      let dupReq =
            defaultRequest
              { Wai.remoteHost = mkIpv4 (10, 0, 0, 5)
              , Wai.requestHeaders =
                  [ ("X-Forwarded-For", "198.51.100.99")
                  , ("X-Forwarded-For", "203.0.113.7")
                  , ("X-Forwarded-Proto", "https")
                  , ("X-Forwarded-Proto", "http")
                  ]
              }
          dupRes = resolveProxyContext True cidrs dupReq
      dupRes.resolvedClientIp `shouldBe` "203.0.113.7"
      dupRes.resolvedIsHttps `shouldBe` False

      let badHopReq =
            defaultRequest
              { Wai.remoteHost = mkIpv4 (10, 0, 0, 5)
              , Wai.requestHeaders = [("X-Forwarded-For", "198.51.100.99, unknown")]
              }
      (resolveProxyContext True cidrs badHopReq).resolvedClientIp `shouldBe` "10.0.0.5"

      -- Guest responses setting a session cookie always receive Cache-Control: no-store, private
      let guestCookieApp _ respond =
            respond
              ( Wai.responseLBS
                  status200
                  [ (hContentType, "text/html; charset=utf-8")
                  , ("Set-Cookie", sessionCookieName <> "=guest-tok; Path=/; HttpOnly")
                  ]
                  "<form></form>"
              )
      guestResp <-
        runSession
          (srequest SRequest {simpleRequest = setPath defaultRequest "/login", simpleRequestBody = ""})
          (withSecurityHeaders defaultSecurityHeadersConfig (const (pure False)) guestCookieApp)
      lookup "Cache-Control" (simpleHeaders guestResp) `shouldBe` Just "no-store, private"

      -- SQLite URI in-memory forms are detected consistently
      isMemorySqliteTarget "file::memory:?cache=shared" `shouldBe` True
      isMemorySqliteTarget "file::memory:" `shouldBe` True
      isMemorySqliteTarget ":memory:?cache=shared" `shouldBe` True
      isMemorySqliteTarget "database/dev.sqlite" `shouldBe` False

      -- Database password canary extraction handles @ in URI passwords, URI query passwords, and quoted libpq passwords
      let atCfg = defaultCoreConfig {databaseUrl = mkDatabaseUrl "postgresql://app:p@ssw0rd@db.internal:5432/app"}
          qCfg =
            defaultCoreConfig
              { databaseUrl = mkDatabaseUrl "postgresql://app@db.internal:5432/app?password=query-secret-pw"
              }
          libpqCfg =
            defaultCoreConfig
              { databaseUrl = mkDatabaseUrl "host=db.internal password = 'my spaced\\'pw' dbname=app"
              }
      assertNoSecretLeak (defaultSecretAuditConfig atCfg) (object ["msg" .= ("leaked p@ssw0rd" :: Text)])
        `shouldSatisfy` either (const True) (const False)
      assertNoSecretLeak
        (defaultSecretAuditConfig qCfg)
        (object ["msg" .= ("leaked query-secret-pw" :: Text)])
        `shouldSatisfy` either (const True) (const False)
      assertNoSecretLeak
        (defaultSecretAuditConfig libpqCfg)
        (object ["msg" .= ("leaked my spaced'pw" :: Text)])
        `shouldSatisfy` either (const True) (const False)

      -- verifyBrowserCsrfMiddleware honors bodyLimitOverrides for URL-encoded form CSRF replay
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      let secKey = mkSecret "0123456789abcdef0123456789abcdef"
          baseCfg =
            defaultCoreConfig
              { sessionSecret = secKey
              , server = defaultCoreConfig.server {maxRequestBodyBytes = 64}
              }
          override =
            BodyLimitOverride
              { bloMethod = methodPost
              , bloPathMatcher = (== ["big-form"])
              , bloMaxBytes = 4096
              , bloLabel = "big-form"
              }
          csrfCfg =
            ( defaultBrowserSecurityConfig
                baseCfg
                []
                store
                (Logger LogInfo (const (pure ())))
                (const (pure False))
            )
              { bodyLimitOverrides = [override]
              }
      (sid, rec) <- store.createSession Nothing Nothing Nothing
      let signedCookie = sessionCookieName <> "=" <> signSessionToken secKey sid
          bigBody = "_token=" <> TE.encodeUtf8 rec.csrfToken <> "&payload=" <> BS.replicate 200 97
          okApp _ respond = respond (Wai.responseLBS status200 [] "ok")
      rOverride <-
        runSession
          ( srequest
              SRequest
                { simpleRequest =
                    (setPath defaultRequest "/big-form")
                      { Wai.requestMethod = methodPost
                      , Wai.requestHeaders =
                          [ (hCookie, signedCookie)
                          , (hOrigin, "http://127.0.0.1:3000")
                          , (hContentType, "application/x-www-form-urlencoded")
                          ]
                      }
                , simpleRequestBody = LBS.fromStrict bigBody
                }
          )
          (verifyBrowserCsrfMiddleware csrfCfg okApp)
      simpleStatus rOverride `shouldBe` status200
