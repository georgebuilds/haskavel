module Haskavel.Web.StaticSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Haskavel.Web.Static (
  EtagMode (..),
  RangeParseResult (..),
  RangeSpec (..),
  ResolvedRange (..),
  StaticConfig (..),
  StaticServer,
  cacheRuleExtension,
  cacheRulePrefix,
  contentRangeHeader,
  defaultStaticConfig,
  etagMatchesIfNoneMatch,
  etagMatchesIfRange,
  makeStrongEtag,
  makeWeakEtag,
  mkStaticServer,
  parseSingleRange,
  resolveByteRange,
  staticHandler,
  staticMiddleware,
  staticMiddlewareWithFallthrough,
  tryServeStatic,
  unsatisfiableContentRange,
 )
import Network.HTTP.Types (
  RequestHeaders,
  hCacheControl,
  hContentLength,
  hContentRange,
  hContentType,
  hETag,
  hIfNoneMatch,
  hIfRange,
  hRange,
  methodGet,
  methodHead,
  methodPost,
  status200,
  status206,
  status304,
  status404,
  status405,
  status416,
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
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import System.IO.Error (isDoesNotExistError, isEOFError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy, shouldThrow)

serverFor :: StaticConfig -> IO StaticServer
serverFor cfg = do
  result <- mkStaticServer cfg
  either (fail . show) pure result

staticConfig :: FilePath -> StaticConfig
staticConfig root =
  (defaultStaticConfig (root </> "public"))
    { staticUrlPrefix = ["static"]
    }

send :: Wai.Application -> BS.ByteString -> BS.ByteString -> RequestHeaders -> IO SResponse
send app method path headers =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = headers
                }
          , simpleRequestBody = ""
          }
    )
    app

fallbackApp :: Wai.Application
fallbackApp _ respond = respond (Wai.responseLBS status200 [] "fallback")

setupPublic :: FilePath -> IO ()
setupPublic root = do
  createDirectoryIfMissing True (root </> "public" </> "assets")
  writeFile (root </> "public" </> "index.html") "<h1>Hello</h1>"
  writeFile (root </> "public" </> "hello.txt") "hello world"
  BS.writeFile (root </> "public" </> "empty.txt") BS.empty
  writeFile (root </> "public" </> "data.json") "{\"ok\":true}"
  writeFile (root </> "public" </> "assets" </> "app.js") "console.log('ok');"
  writeFile (root </> "public" </> ".hidden") "hidden"
  writeFile (root </> "public" </> "manifest.json") "{}"
  BS.writeFile (root </> "public" </> "large.bin") (BS.concat (replicate 5000 "0123456789"))
  writeFile (root </> "secret.txt") "outside"

spec :: Spec
spec = describe "Haskavel.Web.Static (ST-01..ST-20)" $ do
  it "serves files, resolves MIME types, and honours HEAD content length" $
    withSystemTempDirectory "haskavel-static" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      index <- send app methodGet "/static/index.html" []
      simpleStatus index `shouldBe` status200
      lookup hContentType (simpleHeaders index) `shouldBe` Just "text/html; charset=utf-8"
      simpleBody index `shouldBe` "<h1>Hello</h1>"
      headResponse <- send app methodHead "/static/index.html" []
      simpleStatus headResponse `shouldBe` status200
      simpleBody headResponse `shouldBe` ""
      lookup hContentLength (simpleHeaders headResponse) `shouldBe` Just "14"

  it "serves the URL root when no prefix is configured" $
    withSystemTempDirectory "haskavel-static-root" $ \root -> do
      createDirectoryIfMissing True root
      writeFile (root </> "root.txt") "root"
      server <- serverFor (defaultStaticConfig root)
      response <- send (staticHandler server) methodGet "/root.txt" []
      simpleStatus response `shouldBe` status200
      simpleBody response `shouldBe` "root"

  it "returns 404 for missing files and handlers, and falls through in middleware" $
    withSystemTempDirectory "haskavel-static-miss" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      missing <- send (staticHandler server) methodGet "/static/missing.txt" []
      simpleStatus missing `shouldBe` status404
      fallthrough <- send (staticMiddleware server fallbackApp) methodGet "/static/missing.txt" []
      simpleStatus fallthrough `shouldBe` status200
      simpleBody fallthrough `shouldBe` "fallback"
      outside <- send (staticMiddleware server fallbackApp) methodGet "/elsewhere" []
      simpleStatus outside `shouldBe` status200
      simpleBody outside `shouldBe` "fallback"

  it "returns 304 for matching If-None-Match validators and supports wildcards" $
    withSystemTempDirectory "haskavel-static-etag" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      base <- send app methodGet "/static/index.html" []
      let etag = lookup hETag (simpleHeaders base)
      etag `shouldSatisfy` maybe False (not . BS.null)
      case etag of
        Nothing -> fail "expected ETag"
        Just tag -> do
          same <- send app methodGet "/static/index.html" [(hIfNoneMatch, tag)]
          simpleStatus same `shouldBe` status304
          simpleBody same `shouldBe` ""
          strongForm <- send app methodGet "/static/index.html" [(hIfNoneMatch, BS.drop 2 tag)]
          simpleStatus strongForm `shouldBe` status304
          wildcard <- send app methodGet "/static/index.html" [(hIfNoneMatch, "*")]
          simpleStatus wildcard `shouldBe` status304

  it "serves bounded, open-ended, and suffix byte ranges with 206 and Content-Range" $
    withSystemTempDirectory "haskavel-static-range" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      bounded <- send app methodGet "/static/hello.txt" [(hRange, "bytes=0-4")]
      simpleStatus bounded `shouldBe` status206
      simpleBody bounded `shouldBe` "hello"
      lookup hContentRange (simpleHeaders bounded) `shouldBe` Just "bytes 0-4/11"
      lookup hContentLength (simpleHeaders bounded) `shouldBe` Just "5"
      openEnded <- send app methodGet "/static/hello.txt" [(hRange, "bytes=6-")]
      simpleBody openEnded `shouldBe` "world"
      suffix <- send app methodGet "/static/hello.txt" [(hRange, "bytes=-5")]
      simpleBody suffix `shouldBe` "world"
      clamped <- send app methodGet "/static/hello.txt" [(hRange, "bytes=0-999")]
      simpleStatus clamped `shouldBe` status206
      lookup hContentRange (simpleHeaders clamped) `shouldBe` Just "bytes 0-10/11"
      simpleBody clamped `shouldBe` "hello world"

  it "rejects malformed or unsatisfiable ranges with 416" $
    withSystemTempDirectory "haskavel-static-416" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      outOfBounds <- send app methodGet "/static/hello.txt" [(hRange, "bytes=99-")]
      simpleStatus outOfBounds `shouldBe` status416
      lookup hContentRange (simpleHeaders outOfBounds) `shouldBe` Just "bytes */11"
      inverted <- send app methodGet "/static/hello.txt" [(hRange, "bytes=5-2")]
      simpleStatus inverted `shouldBe` status416
      malformed <- send app methodGet "/static/hello.txt" [(hRange, "bytes=abc")]
      simpleStatus malformed `shouldBe` status416
      empty <- send app methodGet "/static/empty.txt" [(hRange, "bytes=0-1")]
      simpleStatus empty `shouldBe` status416
      lookup hContentRange (simpleHeaders empty) `shouldBe` Just "bytes */0"

  it "falls back to 200 for multi-range and unknown range units" $
    withSystemTempDirectory "haskavel-static-multirange" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      multi <- send app methodGet "/static/hello.txt" [(hRange, "bytes=0-1,3-4")]
      simpleStatus multi `shouldBe` status200
      simpleBody multi `shouldBe` "hello world"
      unit <- send app methodGet "/static/hello.txt" [(hRange, "items=0-1")]
      simpleStatus unit `shouldBe` status200

  it "honours If-Range strong validators and ignores weak ones" $
    withSystemTempDirectory "haskavel-static-ifrange" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      base <- send app methodGet "/static/hello.txt" []
      let etag = lookup hETag (simpleHeaders base)
      case etag of
        Nothing -> fail "expected ETag"
        Just tag -> do
          matching <- send app methodGet "/static/hello.txt" [(hRange, "bytes=0-4"), (hIfRange, tag)]
          simpleStatus matching `shouldBe` status200
          strongCfg <- pure (staticConfig root) {staticEtagMode = EtagStrong}
          strongServer <- serverFor strongCfg
          strongBase <- send (staticHandler strongServer) methodGet "/static/hello.txt" []
          let strongTag = lookup hETag (simpleHeaders strongBase)
          case strongTag of
            Nothing -> fail "expected strong ETag"
            Just strong -> do
              ranged <-
                send
                  (staticHandler strongServer)
                  methodGet
                  "/static/hello.txt"
                  [(hRange, "bytes=0-4"), (hIfRange, strong)]
              simpleStatus ranged `shouldBe` status206
              simpleBody ranged `shouldBe` "hello"

  it "supports MIME overrides, cache rules, and configurable cache defaults" $
    withSystemTempDirectory "haskavel-static-mime" $ \root -> do
      setupPublic root
      let cfg =
            (staticConfig root)
              { staticMimeOverrides = [("txt", "application/x-custom")]
              , staticCacheRules =
                  [ cacheRulePrefix "assets/" "public, max-age=31536000, immutable"
                  , cacheRuleExtension "json" "no-store"
                  ]
              }
      server <- serverFor cfg
      let app = staticHandler server
      txt <- send app methodGet "/static/hello.txt" []
      lookup hContentType (simpleHeaders txt) `shouldBe` Just "application/x-custom"
      asset <- send app methodGet "/static/assets/app.js" []
      lookup hCacheControl (simpleHeaders asset) `shouldBe` Just "public, max-age=31536000, immutable"
      json <- send app methodGet "/static/data.json" []
      lookup hCacheControl (simpleHeaders json) `shouldBe` Just "no-store"
      index <- send app methodGet "/static/index.html" []
      lookup hCacheControl (simpleHeaders index) `shouldBe` Just "public, max-age=0, must-revalidate"

  it "rejects raw, encoded, and backslash path traversal attempts" $
    withSystemTempDirectory "haskavel-static-traversal" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let app = staticHandler server
      let attacks =
            [ "/static/../secret.txt"
            , "/static/%2e%2e/secret.txt"
            , "/static/%2E%2E/secret.txt"
            , "/static/..%2Fsecret.txt"
            , "/static/%2fsecret.txt"
            , "/static/..\\secret.txt"
            , "/static/%00.txt"
            , "/static/.hidden"
            ]
      mapM_
        ( \path -> do
            response <- send app methodGet path []
            simpleStatus response `shouldBe` status404
        )
        attacks

  it "rejects symlinks and special files" $
    withSystemTempDirectory "haskavel-static-symlink" $ \root -> do
      setupPublic root
      createSymbolicLink (root </> "secret.txt") (root </> "public" </> "assets" </> "escape.txt")
      server <- serverFor (staticConfig root)
      response <- send (staticHandler server) methodGet "/static/assets/escape.txt" []
      simpleStatus response `shouldBe` status404

  it "denies dotfiles only when configured and supports denyPath predicates" $
    withSystemTempDirectory "haskavel-static-deny" $ \root -> do
      setupPublic root
      let cfg =
            (staticConfig root)
              { staticDenyDotfiles = False
              , staticDenyPath = (== "manifest.json")
              }
      server <- serverFor cfg
      let app = staticHandler server
      hidden <- send app methodGet "/static/.hidden" []
      simpleStatus hidden `shouldBe` status200
      manifest <- send app methodGet "/static/manifest.json" []
      simpleStatus manifest `shouldBe` status404

  it "returns 405 for unsupported methods and respects fallthrough mode" $
    withSystemTempDirectory "haskavel-static-method" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      handlerResponse <- send (staticHandler server) methodPost "/static/hello.txt" []
      simpleStatus handlerResponse `shouldBe` status405
      lookup "Allow" (simpleHeaders handlerResponse) `shouldBe` Just "GET, HEAD"
      fallthroughResponse <- send (staticMiddleware server fallbackApp) methodPost "/static/hello.txt" []
      simpleStatus fallthroughResponse `shouldBe` status200
      strictResponse <-
        send (staticMiddlewareWithFallthrough False server fallbackApp) methodPost "/static/hello.txt" []
      simpleStatus strictResponse `shouldBe` status405
      strictMiss <-
        send (staticMiddlewareWithFallthrough False server fallbackApp) methodGet "/static/missing.txt" []
      simpleStatus strictMiss `shouldBe` status404

  it "supports ETag modes, empty files, and chunked streaming" $
    withSystemTempDirectory "haskavel-static-modes" $ \root -> do
      setupPublic root
      strongServer <- serverFor (staticConfig root) {staticEtagMode = EtagStrong}
      strong <- send (staticHandler strongServer) methodGet "/static/hello.txt" []
      lookup hETag (simpleHeaders strong)
        `shouldSatisfy` maybe False (\tag -> "\"" `BS.isPrefixOf` tag && not ("W/" `BS.isPrefixOf` tag))
      disabledServer <- serverFor (staticConfig root) {staticEtagMode = EtagDisabled}
      disabled <- send (staticHandler disabledServer) methodGet "/static/hello.txt" []
      lookup hETag (simpleHeaders disabled) `shouldBe` Nothing
      chunkedServer <- serverFor (staticConfig root) {staticChunkSize = 3}
      chunked <- send (staticHandler chunkedServer) methodGet "/static/large.bin" []
      simpleBody chunked `shouldBe` LBS.fromStrict (BS.concat (replicate 5000 "0123456789"))
      empty <- send (staticHandler strongServer) methodGet "/static/empty.txt" []
      simpleStatus empty `shouldBe` status200
      simpleBody empty `shouldBe` ""
      lookup hContentLength (simpleHeaders empty) `shouldBe` Just "0"

  it "returns 404 for a missing root" $
    withSystemTempDirectory "haskavel-static-root-missing" $ \root -> do
      server <- serverFor (staticConfig root)
      response <- send (staticHandler server) methodGet "/static/index.html" []
      simpleStatus response `shouldBe` status404

  it "exposes pure range and ETag helpers" $ do
    parseSingleRange "bytes=0-4" `shouldBe` RangeAccepted (RangeBounded 0 4)
    parseSingleRange "bytes=5-" `shouldBe` RangeAccepted (RangeFrom 5)
    parseSingleRange "bytes=-5" `shouldBe` RangeAccepted (RangeSuffix 5)
    parseSingleRange "bytes=0-1,3-4" `shouldBe` RangeIgnored
    parseSingleRange "items=0-1" `shouldBe` RangeIgnored
    parseSingleRange "bytes=5-2" `shouldBe` RangeUnsatisfiable
    resolveByteRange 11 (RangeBounded 0 99)
      `shouldBe` Just (ResolvedRange 0 10 11)
    resolveByteRange 11 (RangeSuffix 99)
      `shouldBe` Just (ResolvedRange 0 10 11)
    contentRangeHeader (ResolvedRange 2 4 11) `shouldBe` "bytes 2-4/11"
    unsatisfiableContentRange 11 `shouldBe` "bytes */11"
    makeWeakEtag 11 123 7 `shouldBe` "W/\"b-7b-7\""
    makeStrongEtag "ABCD" `shouldBe` "\"abcd\""
    etagMatchesIfNoneMatch "W/\"a\"" "\"a\"" `shouldBe` True
    etagMatchesIfNoneMatch "*" "\"a\"" `shouldBe` True
    etagMatchesIfNoneMatch "\"b\"" "\"a\"" `shouldBe` False
    etagMatchesIfRange "\"a\"" "\"a\"" `shouldBe` True
    etagMatchesIfRange "W/\"a\"" "\"a\"" `shouldBe` False

  it "propagates IOException and fails on unexpected early EOF during streaming" $
    withSystemTempDirectory "haskavel-static-stream-err" $ \root -> do
      setupPublic root
      server <- serverFor (staticConfig root)
      let target = root </> "public" </> "hello.txt"
          drainResponse resp =
            let (_, _, withBody) = Wai.responseToStream resp
             in withBody (\body -> body (\_ -> pure ()) (pure ()))

      -- File removed between stat and stream open propagates IOException
      let reqFull = (setPath defaultRequest "/static/hello.txt") {Wai.requestMethod = methodGet}
      mRespMissing <- tryServeStatic server reqFull
      respMissing <- maybe (fail "expected 200 response") pure mRespMissing
      removeFile target
      drainResponse respMissing `shouldThrow` isDoesNotExistError

      -- File truncated after stat on full 200 stream throws EOF IOException
      writeFile target "hello world"
      mRespTruncFull <- tryServeStatic server reqFull
      respTruncFull <- maybe (fail "expected 200 response") pure mRespTruncFull
      BS.writeFile target "hi"
      drainResponse respTruncFull `shouldThrow` isEOFError

      -- File truncated after stat on 206 range stream throws EOF IOException
      writeFile target "hello world"
      let reqRange =
            (setPath defaultRequest "/static/hello.txt")
              { Wai.requestMethod = methodGet
              , Wai.requestHeaders = [(hRange, "bytes=0-4")]
              }
      mRespTruncRange <- tryServeStatic server reqRange
      respTruncRange <- maybe (fail "expected 206 response") pure mRespTruncRange
      BS.writeFile target "he"
      drainResponse respTruncRange `shouldThrow` isEOFError
