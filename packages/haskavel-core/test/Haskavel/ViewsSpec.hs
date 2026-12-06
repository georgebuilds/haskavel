module Haskavel.ViewsSpec (spec) where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Extension (MountedWai (..))
import Haskavel.Routing (mountSubApp)
import Haskavel.Views (
  FlashBanner (..),
  HtmlResponse (..),
  ViteConfig (..),
  ViteManifest (..),
  ViteManifestError (..),
  ViteMode (..),
  assetVersionFromManifest,
  csrfHiddenInput,
  defaultDevViteConfig,
  defaultProdViteConfig,
  emptyFlashBanner,
  flashBannerFromBag,
  hHxRedirect,
  htmxOrRedirectResponse,
  loadViteManifest,
  methodOverrideInput,
  renderAbsoluteRouteWithQuery,
  renderFieldErrorHtml,
  renderFlashAlertsHtml,
  renderHtmxOrLayout,
  renderRouteWithQuery,
  renderViteTags,
  resolveViteRuntime,
  viteStaticAssetsMount,
 )
import Haskavel.Web.Session (FlashBag (..), emptyFlashBag)
import Network.HTTP.Types (
  hContentType,
  hLocation,
  methodGet,
  methodHead,
  methodPost,
  status200,
  status303,
  status404,
  status405,
  status422,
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
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createSymbolicLink)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H

data SampleRoute
  = RoutePosts
  | RoutePostEdit !Int
  deriving stock (Eq, Show)

samplePath :: SampleRoute -> Text
samplePath RoutePosts = "/posts"
samplePath (RoutePostEdit n) = "/posts/" <> T.pack (show n) <> "/edit"

renderText :: H.Html -> Text
renderText = TE.decodeUtf8Lenient . LBS.toStrict . renderHtml

sendStaticReq :: Wai.Application -> ByteString -> ByteString -> IO SResponse
sendStaticReq app method path =
  runSession
    ( srequest
        SRequest
          { simpleRequest = (setPath defaultRequest path) {Wai.requestMethod = method}
          , simpleRequestBody = ""
          }
    )
    app

spec :: Spec
spec = describe "Haskavel.Views and Haskavel.Views.Vite (VT-01..VT-06)" $ do
  it "renders generic Shakespeare routes with RFC 3986 query escaping and absolute origins" $ do
    let renderRel = renderRouteWithQuery samplePath
        renderAbs = renderAbsoluteRouteWithQuery "https://app.example.test/" samplePath
    renderRel RoutePosts [] `shouldBe` "/posts"
    renderRel (RoutePostEdit 42) [("search", "a&b=\"1\"<tag>")]
      `shouldBe` "/posts/42/edit?search=a%26b%3D%221%22%3Ctag%3E"
    renderAbs (RoutePostEdit 42) [("preview", "1")]
      `shouldBe` "https://app.example.test/posts/42/edit?preview=1"

  it "escapes XSS payloads in flash alerts, field errors, and hidden form inputs" $ do
    let banner =
          flashBannerFromBag
            emptyFlashBag
              { flashSuccess = Just "<b>injected</b>"
              , flashNotice = Just "Notice <script>x</script>"
              , flashError = Just "Err \"quote\""
              }
        alertsTxt = renderText (renderFlashAlertsHtml banner)
    alertsTxt `shouldSatisfy` T.isInfixOf "&lt;b&gt;injected&lt;/b&gt;"
    alertsTxt `shouldSatisfy` (not . T.isInfixOf "<b>injected</b>")
    alertsTxt `shouldSatisfy` T.isInfixOf "&lt;script&gt;x&lt;/script&gt;"

    let fieldErrTxt = renderText (renderFieldErrorHtml "field-title-error" (Just "<b>bad</b>"))
    fieldErrTxt `shouldSatisfy` T.isInfixOf "&lt;b&gt;bad&lt;/b&gt;"
    fieldErrTxt `shouldSatisfy` (not . T.isInfixOf "<b>bad</b>")

    let hiddenTxt = renderText (csrfHiddenInput "tok\"1" <> methodOverrideInput "PUT")
    hiddenTxt `shouldSatisfy` T.isInfixOf "name=\"_token\""
    hiddenTxt `shouldSatisfy` T.isInfixOf "value=\"tok&quot;1\""
    hiddenTxt `shouldSatisfy` T.isInfixOf "name=\"_method\""
    hiddenTxt `shouldSatisfy` T.isInfixOf "value=\"PUT\""

    emptyFlashBanner `shouldBe` FlashBanner Nothing Nothing Nothing

  it "selects full layout vs bare HTMX fragment and 303 vs HX-Redirect cleanly" $ do
    let fullDoc = H.docTypeHtml (H.body (H.p (toHtml ("Full" :: Text))))
        bareFrag = H.form (H.p (toHtml ("Frag" :: Text)))
        rFull = renderHtmxOrLayout False status200 [] fullDoc bareFrag
        rHtmx = renderHtmxOrLayout True status422 [] fullDoc bareFrag
    rFull.htmlStatus `shouldBe` status200
    TE.decodeUtf8Lenient (LBS.toStrict rFull.htmlBody) `shouldSatisfy` T.isInfixOf "<!DOCTYPE HTML>"
    rHtmx.htmlStatus `shouldBe` status422
    TE.decodeUtf8Lenient (LBS.toStrict rHtmx.htmlBody) `shouldSatisfy` (not . T.isInfixOf "<!DOCTYPE")

    let plainRedir = htmxOrRedirectResponse False [] "/html/posts"
        htmxRedir = htmxOrRedirectResponse True [] "/html/posts"
    plainRedir.htmlStatus `shouldBe` status303
    lookup hLocation plainRedir.htmlHeaders `shouldBe` Just "/html/posts"
    htmxRedir.htmlStatus `shouldBe` status200
    lookup hHxRedirect htmxRedir.htmlHeaders `shouldBe` Just "/html/posts"

  it "VT-01: ViteDev renders /@vite/client and entry module tags without loading a manifest" $ do
    let cfg = defaultDevViteConfig
    mRes <- resolveViteRuntime cfg
    mRes `shouldBe` Right Nothing
    let tags = renderText (renderViteTags cfg Nothing)
    tags
      `shouldSatisfy` T.isInfixOf
        "<script type=\"module\" src=\"http://127.0.0.1:5173/@vite/client\"></script>"
    tags
      `shouldSatisfy` T.isInfixOf
        "<script type=\"module\" src=\"http://127.0.0.1:5173/resources/js/app.ts\"></script>"

  it
    "VT-02 & VT-04: ViteProd emits deduplicated CSS, modulepreload, JS tags and deterministic SHA-256 version"
    $ withSystemTempDirectory "haskavel-vite-prod"
    $ \tmpDir -> do
      let manifestPath = tmpDir </> "manifest.json"
          manifestJson1 =
            unlines
              [ "{"
              , "  \"resources/js/app.ts\": {"
              , "    \"file\": \"assets/app-1111.js\","
              , "    \"css\": [\"assets/app-1111.css\"],"
              , "    \"imports\": [\"_shared-aaaa.js\"],"
              , "    \"isEntry\": true"
              , "  },"
              , "  \"_shared-aaaa.js\": {"
              , "    \"file\": \"assets/shared-aaaa.js\","
              , "    \"css\": [\"assets/app-1111.css\", \"assets/shared-aaaa.css\"],"
              , "    \"imports\": []"
              , "  }"
              , "}"
              ]
          manifestJson2 =
            unlines
              [ "{"
              , "  \"resources/js/app.ts\": {"
              , "    \"file\": \"assets/app-2222.js\","
              , "    \"css\": [\"assets/app-2222.css\"],"
              , "    \"imports\": [],"
              , "    \"isEntry\": true"
              , "  }"
              , "}"
              ]
      writeFile manifestPath manifestJson1
      let cfg = defaultProdViteConfig {viteMode = ViteProd manifestPath, viteBuildDir = tmpDir}
      res1 <- resolveViteRuntime cfg
      case res1 of
        Left err -> expectationFailure ("Expected valid manifest, got: " <> show err)
        Right Nothing -> expectationFailure "Expected Just ViteManifest in ViteProd mode"
        Right (Just m1) -> do
          let tags = renderText (renderViteTags cfg (Just m1))
          T.count "/build/assets/app-1111.css" tags `shouldBe` 1
          tags `shouldSatisfy` T.isInfixOf "<link rel=\"stylesheet\" href=\"/build/assets/shared-aaaa.css\">"
          tags
            `shouldSatisfy` T.isInfixOf "<link rel=\"modulepreload\" href=\"/build/assets/shared-aaaa.js\">"
          tags
            `shouldSatisfy` T.isInfixOf "<script type=\"module\" src=\"/build/assets/app-1111.js\"></script>"
          let v1 = assetVersionFromManifest m1
          v1 `shouldSatisfy` T.isPrefixOf "vite-"
          T.length v1 `shouldBe` 21

          writeFile manifestPath manifestJson2
          res2 <- loadViteManifest manifestPath "resources/js/app.ts"
          case res2 of
            Left err -> expectationFailure ("Expected valid second manifest, got: " <> show err)
            Right m2 -> do
              let v2 = assetVersionFromManifest m2
              v2 `shouldNotBe` v1
              Map.member "resources/js/app.ts" m2.manifestEntries `shouldBe` True

  it
    "VT-03: returns explicit Left ViteManifestError when manifest is missing, malformed, or lacks entry"
    $ withSystemTempDirectory "haskavel-vite-err"
    $ \tmpDir -> do
      let missingPath = tmpDir </> "nope.json"
      loadViteManifest missingPath "resources/js/app.ts"
        >>= (`shouldBe` Left (ViteManifestMissing missingPath))

      let badJsonPath = tmpDir </> "bad.json"
      writeFile badJsonPath "{not-json"
      badRes <- loadViteManifest badJsonPath "resources/js/app.ts"
      case badRes of
        Left (ViteManifestInvalidJson p _) -> p `shouldBe` badJsonPath
        other -> expectationFailure ("Expected ViteManifestInvalidJson, got: " <> show other)

      let noEntryPath = tmpDir </> "empty.json"
      writeFile noEntryPath "{}"
      loadViteManifest noEntryPath "resources/js/app.ts"
        >>= (`shouldBe` Left (ViteManifestMissingEntry noEntryPath "resources/js/app.ts"))

  it
    "VT-05 & VT-06: serves /build/assets with immutable caching and blocks traversal, manifest.json, and symlinks"
    $ withSystemTempDirectory "haskavel-vite-static"
    $ \tmpDir -> do
      let buildDir = tmpDir </> "public" </> "build"
          assetsDir = buildDir </> "assets"
          secretFile = tmpDir </> "secret.txt"
      createDirectoryIfMissing True assetsDir
      writeFile (assetsDir </> "app-abc123.js") "console.log('ok');\n"
      writeFile (assetsDir </> "app-abc123.css") "body { color: #111; }\n"
      writeFile
        (buildDir </> "manifest.json")
        "{\"resources/js/app.ts\":{\"file\":\"assets/app-abc123.js\"}}"
      writeFile secretFile "TOP_SECRET_OUTSIDE_BUILD"
      createSymbolicLink secretFile (assetsDir </> "escape.js")

      let mount = viteStaticAssetsMount buildDir
          fallbackApp _ respond = respond (Wai.responseLBS status404 [] "fallback")
          app = mountSubApp [mount] fallbackApp

      mount.mountPrefix `shouldBe` ["build"]

      rJs <- sendStaticReq app methodGet "/build/assets/app-abc123.js"
      simpleStatus rJs `shouldBe` status200
      lookup hContentType (simpleHeaders rJs) `shouldBe` Just "application/javascript; charset=utf-8"
      lookup "Cache-Control" (simpleHeaders rJs) `shouldBe` Just "public, max-age=31536000, immutable"
      simpleBody rJs `shouldBe` "console.log('ok');\n"

      rHead <- sendStaticReq app methodHead "/build/assets/app-abc123.css"
      simpleStatus rHead `shouldBe` status200
      lookup hContentType (simpleHeaders rHead) `shouldBe` Just "text/css; charset=utf-8"
      simpleBody rHead `shouldBe` ""

      rPost <- sendStaticReq app methodPost "/build/assets/app-abc123.js"
      simpleStatus rPost `shouldBe` status405

      rManifest <- sendStaticReq app methodGet "/build/manifest.json"
      simpleStatus rManifest `shouldBe` status404

      rTrav <- sendStaticReq app methodGet "/build/../secret.txt"
      simpleStatus rTrav `shouldBe` status404

      rTravEnc <- sendStaticReq app methodGet "/build/%2e%2e/secret.txt"
      simpleStatus rTravEnc `shouldBe` status404

      rSym <- sendStaticReq app methodGet "/build/assets/escape.js"
      simpleStatus rSym `shouldBe` status404
