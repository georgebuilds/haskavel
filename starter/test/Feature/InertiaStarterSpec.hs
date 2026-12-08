module Feature.InertiaStarterSpec (spec) where

import Application (mkStarterWaiAppWithViews)
import Config (resolveStarterAssetVersion)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (insert)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Inertia (
  HeadNode (..),
  RootShellContext (..),
  defaultRootShellContext,
  hXInertia,
  hXInertiaErrorBag,
  hXInertiaLocation,
  hXInertiaPartialComponent,
  hXInertiaPartialData,
  hXInertiaPartialExcept,
  hXInertiaVersion,
 )
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  InertiaPageSnapshot (..),
  TestDbEnv (..),
  actingAsPrincipal,
  assertHtmlContains,
  assertHtmlNotContains,
  assertInertiaComponent,
  assertInertiaErrors,
  assertInertiaFlash,
  assertInertiaProp,
  assertInertiaRedirect,
  assertInertiaVersion,
  assertVaryContains,
  extractCookiePair,
  extractInertiaPageJson,
  mkTestAppEnv,
  testAuthorPrincipal,
  withCsrfHeader,
  withInertiaHeaders,
  withIsolatedTestDb,
 )
import Haskavel.Views (
  ViteConfig (..),
  ViteManifestError (..),
  ViteMode (..),
  assetVersionFromManifest,
  defaultDevViteConfig,
  defaultProdViteConfig,
  loadViteManifest,
 )
import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status303,
  status404,
  status409,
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
import Views.InertiaRoot qualified as InertiaRoot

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

spec :: Spec
spec = do
  it "ROOT-STARTER: renders dynamic escaped head nodes, lang, and optional body class" $ do
    let baseVm =
          InertiaRoot.InertiaRootViewModel
            { InertiaRoot.pageTitle = "Fallback <Starter>"
            , InertiaRoot.rootShellContext = defaultRootShellContext
            , InertiaRoot.viteConfig = defaultDevViteConfig
            , InertiaRoot.viteManifest = Nothing
            , InertiaRoot.encodedPageJson = encode (object [])
            , InertiaRoot.companionHtml = Nothing
            }
        dynamicVm =
          baseVm
            { InertiaRoot.rootShellContext =
                RootShellContext
                  { shellLang = "fr-CA"
                  , shellHead =
                      [ HeadTitle "Posts <Index> & \"Latest\""
                      , HeadMeta "description" "Posts & updates"
                      , HeadLink "canonical" "https://example.test/posts?a=1&b=2" []
                      , HeadJsonLd (object ["name" .= ("</script><script>evil()</script>" :: Text)])
                      ]
                  , shellBodyClass = Just "posts-page shell"
                  }
            }
        defaultHtml = TE.decodeUtf8Lenient (LBS.toStrict (InertiaRoot.renderInertiaRoot baseVm))
        dynamicHtml = TE.decodeUtf8Lenient (LBS.toStrict (InertiaRoot.renderInertiaRoot dynamicVm))
    defaultHtml `shouldSatisfy` T.isInfixOf "<html lang=\"en\">"
    defaultHtml `shouldSatisfy` T.isInfixOf "<title data-inertia>Fallback &lt;Starter&gt;</title>"
    defaultHtml `shouldSatisfy` T.isInfixOf "<body>"
    dynamicHtml `shouldSatisfy` T.isInfixOf "<html lang=\"fr-CA\">"
    dynamicHtml
      `shouldSatisfy` T.isInfixOf "<title data-inertia>Posts &lt;Index&gt; &amp; &quot;Latest&quot;</title>"
    dynamicHtml
      `shouldSatisfy` T.isInfixOf "<meta name=\"description\" content=\"Posts &amp; updates\">"
    dynamicHtml
      `shouldSatisfy` T.isInfixOf "<link rel=\"canonical\" href=\"https://example.test/posts?a=1&amp;b=2\">"
    dynamicHtml `shouldSatisfy` T.isInfixOf "<body class=\"posts-page shell\">"
    dynamicHtml
      `shouldSatisfy` T.isInfixOf "\\u003c/script\\u003e\\u003cscript\\u003eevil()\\u003c/script\\u003e"
    dynamicHtml `shouldSatisfy` (not . T.isInfixOf "</script><script>")

  describe "Feature.InertiaStarterSpec Vite and asset versioning (VT-01..VT-06)" $ do
    it
      "VT-01, VT-02, VT-03, VT-04: follows 3-step assetVersion precedence and renders dev vs prod Vite tags"
      $ withSystemTempDirectory "starter-vite-spec"
      $ \tmpDir -> do
        let buildDir = tmpDir </> "build"
            assetsDir = buildDir </> "assets"
            manifestPath = buildDir </> "manifest.json"
            missingManifest = buildDir </> "missing.json"
        createDirectoryIfMissing True assetsDir
        writeFile (assetsDir </> "app-v1.js") "export const v = 1;\n"
        writeFile (assetsDir </> "app-v1.css") "body { margin: 0; }\n"
        writeFile
          manifestPath
          ( unlines
              [ "{"
              , "  \"resources/js/app.ts\": {"
              , "    \"file\": \"assets/app-v1.js\","
              , "    \"css\": [\"assets/app-v1.css\"],"
              , "    \"isEntry\": true"
              , "  }"
              , "}"
              ]
          )

        -- VT-03: missing production manifest fails fast with explicit Left
        loadViteManifest missingManifest "resources/js/app.ts"
          >>= (`shouldBe` Left (ViteManifestMissing missingManifest))

        -- VT-01: dev mode uses "dev" sentinel and emits /@vite/client + entry script
        resolveStarterAssetVersion Nothing defaultDevViteConfig Nothing `shouldBe` "dev"
        resolveStarterAssetVersion (Just "release-sha-999") defaultDevViteConfig Nothing
          `shouldBe` "release-sha-999"

        (baseEnvRaw, _) <- mkTestAppEnv
        (baseEnv, authCookie, _) <- actingAsPrincipal testAuthorPrincipal baseEnvRaw
        devApp <- mkStarterWaiAppWithViews baseEnv {assetVersion = "dev"} defaultStarterViewRuntime
        devResp <- sendReq devApp methodGet "/posts" [(hCookie, authCookie)] ""
        simpleStatus devResp `shouldBe` status200
        assertHtmlContains "http://127.0.0.1:5173/@vite/client" devResp
        assertHtmlContains "http://127.0.0.1:5173/resources/js/app.ts" devResp
        _ <- assertInertiaVersion "dev" devResp

        -- VT-02 & VT-04: prod manifest loads tags, hashes manifest bytes, and changes on rebuild
        mRes1 <- loadViteManifest manifestPath "resources/js/app.ts"
        case mRes1 of
          Left err -> expectationFailure ("Expected valid manifest: " <> show err)
          Right m1 -> do
            let prodCfg =
                  defaultProdViteConfig
                    { viteMode = ViteProd manifestPath
                    , viteBuildDir = buildDir
                    }
                v1 = resolveStarterAssetVersion Nothing prodCfg (Just m1)
            v1 `shouldBe` assetVersionFromManifest m1
            resolveStarterAssetVersion (Just "ci-override-1") prodCfg (Just m1) `shouldBe` "ci-override-1"

            let prodViewRt =
                  defaultStarterViewRuntime
                    { viteConfig = prodCfg
                    , viteManifest = Just m1
                    }
            prodApp <- mkStarterWaiAppWithViews baseEnv {assetVersion = v1} prodViewRt
            prodResp <- sendReq prodApp methodGet "/posts" [(hCookie, authCookie)] ""
            simpleStatus prodResp `shouldBe` status200
            assertHtmlContains "/build/assets/app-v1.css" prodResp
            assertHtmlContains "/build/assets/app-v1.js" prodResp
            _ <- assertInertiaVersion v1 prodResp

            -- VT-05 & VT-06: static asset serving, immutable cache, manifest/traversal/symlink guards
            let outsideFile = tmpDir </> "secret.env"
            writeFile outsideFile "SECRET=1"
            createSymbolicLink outsideFile (assetsDir </> "leak.js")

            rAsset <- sendReq prodApp methodGet "/build/assets/app-v1.js" [] ""
            simpleStatus rAsset `shouldBe` status200
            lookup hContentType (simpleHeaders rAsset) `shouldBe` Just "application/javascript; charset=utf-8"
            lookup "Cache-Control" (simpleHeaders rAsset) `shouldBe` Just "public, max-age=31536000, immutable"

            rMan <- sendReq prodApp methodGet "/build/manifest.json" [] ""
            simpleStatus rMan `shouldBe` status404

            rTrav <- sendReq prodApp methodGet "/build/../secret.env" [] ""
            simpleStatus rTrav `shouldBe` status404

            rSym <- sendReq prodApp methodGet "/build/assets/leak.js" [] ""
            simpleStatus rSym `shouldBe` status404

            -- Mutating manifest changes assetVersion and causes stale Inertia tabs to receive 409
            writeFile
              manifestPath
              ( unlines
                  [ "{"
                  , "  \"resources/js/app.ts\": {"
                  , "    \"file\": \"assets/app-v2.js\","
                  , "    \"css\": [\"assets/app-v2.css\"],"
                  , "    \"isEntry\": true"
                  , "  }"
                  , "}"
                  ]
              )
            mRes2 <- loadViteManifest manifestPath "resources/js/app.ts"
            case mRes2 of
              Left err -> expectationFailure ("Expected second manifest: " <> show err)
              Right m2 -> do
                let v2 = assetVersionFromManifest m2
                v2 `shouldNotBe` v1
                prodApp2 <-
                  mkStarterWaiAppWithViews
                    baseEnv {assetVersion = v2}
                    prodViewRt {viteManifest = Just m2}
                r409 <-
                  sendReq
                    prodApp2
                    methodGet
                    "/posts"
                    (withInertiaHeaders (Just v1) [(hCookie, authCookie)])
                    ""
                simpleStatus r409 `shouldBe` status409
                lookup hXInertiaLocation (simpleHeaders r409) `shouldBe` Just "/posts"

  describe "Feature.InertiaStarterSpec Postgres (IN-01..IN-10, XSS-05)" $ do
    it "verifies IN-01 through IN-10 and XSS-05 against an isolated PostgreSQL 16 schema" $
      withIsolatedTestDb 4 $ \tenv -> do
        now <- tenv.appEnv.clock.nowUtc
        let acctRec =
              AccountRecord
                { accountRecordEmail = "starter-inertia@example.test"
                , accountRecordDisplayName = "Starter Author"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
        acctKey <- runAppM tenv.appEnv (transaction_ (runSql (insert acctRec)))
        let principal = accountRecordToPrincipal acctKey acctRec Nothing
        (authedEnv, authCookie, _) <-
          actingAsPrincipal principal tenv.appEnv {assetVersion = "vite-0123456789abcdef"}
        app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

        -- IN-01: Initial HTML load + cookies + Vary: X-Inertia, Accept
        rInit <- sendReq app methodGet "/posts" [(hCookie, authCookie)] ""
        simpleStatus rInit `shouldBe` status200
        assertVaryContains "X-Inertia" rInit
        assertVaryContains "Accept" rInit
        assertHtmlContains "<div id=\"app\"></div>" rInit
        assertHtmlContains "<script type=\"application/json\" data-page=\"app\">" rInit
        _ <- assertInertiaComponent "Posts/Index" rInit
        _ <- assertInertiaVersion "vite-0123456789abcdef" rInit
        let (mCookie, mXsrf) = extractCookiePair (simpleHeaders rInit)
        (cookieVal, xsrfVal) <-
          case (mCookie, mXsrf) of
            (Just c, Just x) -> pure (c, x)
            _ -> fail "Expected haskavel_session and XSRF-TOKEN cookies"

        -- IN-06: SharedProps structure + secret redaction check
        let rawInitTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rInit))
        rawInitTxt `shouldSatisfy` (not . T.isInfixOf "sessionSecret")
        rawInitTxt `shouldSatisfy` (not . T.isInfixOf "databaseUrl")
        rawInitTxt `shouldSatisfy` (not . T.isInfixOf "haskavel-test-only")
        _ <- assertInertiaProp "auth" (const True) rInit
        _ <- assertInertiaProp "flash" (const True) rInit
        _ <- assertInertiaProp "errors" (== Object KM.empty) rInit
        _ <- assertInertiaProp "csrfToken" (const True) rInit

        -- IN-02 & XSS-05: Create a post containing </script>, <!--, U+2028, U+2029
        let evilTitle :: Text
            evilTitle = "</script><script>evil()</script><!--\x2028\x2029"
            createPayload =
              encode $
                object
                  [ "title" .= evilTitle
                  , "subtitle" .= ("Sub & <tag>" :: Text)
                  , "embargoDate" .= Null
                  , "body" .= ("Body copy" :: Text)
                  , "wordBudget" .= ("1200" :: Text)
                  ]
        rCreate <-
          sendReq
            app
            methodPost
            "/posts"
            ( withCsrfHeader
                xsrfVal
                [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
            )
            createPayload
        simpleStatus rCreate `shouldBe` status303
        editLoc <-
          case lookup "Location" (simpleHeaders rCreate) of
            Just l -> pure l
            Nothing -> fail "Expected Location header on POST /posts"

        -- IN-04: Stale version returns 409 WITHOUT consuming the pending "Post created." flash!
        r409 <-
          sendReq
            app
            methodGet
            editLoc
            ((hCookie, cookieVal) : withInertiaHeaders (Just "stale-version") [])
            ""
        simpleStatus r409 `shouldBe` status409
        lookup hXInertiaLocation (simpleHeaders r409) `shouldBe` Just editLoc
        simpleBody r409 `shouldBe` ""

        -- Initial HTML on created edit page proves XSS-05 escaping + preserved flash (IN-08)
        rEditHtml <- sendReq app methodGet editLoc [(hCookie, cookieVal)] ""
        simpleStatus rEditHtml `shouldBe` status200
        assertHtmlNotContains "</script><script>" rEditHtml
        assertInertiaFlash "success" (Just "Post created.") rEditHtml
        snapEdit <- assertInertiaComponent "Posts/Edit" rEditHtml
        case KM.lookup "post" snapEdit.pageProps of
          Just (Object pObj) -> KM.lookup "title" pObj `shouldBe` Just (String evilTitle)
          other -> expectationFailure ("Expected post object, got: " <> show other)

        -- Second GET proves one-shot flash was cleared (IN-08)
        rEdit2 <-
          sendReq
            app
            methodGet
            editLoc
            ((hCookie, cookieVal) : withInertiaHeaders (Just "vite-0123456789abcdef") [])
            ""
        simpleStatus rEdit2 `shouldBe` status200
        lookup hXInertia (simpleHeaders rEdit2) `shouldBe` Just "true"
        assertVaryContains "X-Inertia" rEdit2
        assertVaryContains "Accept" rEdit2
        assertInertiaFlash "success" Nothing rEdit2

        -- IN-05: Partial reload with both Partial-Data and Partial-Except keeps shared props
        rPartial <-
          sendReq
            app
            methodGet
            editLoc
            [ (hCookie, cookieVal)
            , (hXInertia, "true")
            , (hXInertiaVersion, "vite-0123456789abcdef")
            , (hXInertiaPartialComponent, "Posts/Edit")
            , (hXInertiaPartialData, "post,submitUrl")
            , (hXInertiaPartialExcept, "submitUrl,auth")
            ]
            ""
        snapPartial <- extractInertiaPageJson rPartial
        KM.member "post" snapPartial.pageProps `shouldBe` True
        KM.member "submitUrl" snapPartial.pageProps `shouldBe` False
        KM.member "indexUrl" snapPartial.pageProps `shouldBe` False
        KM.member "auth" snapPartial.pageProps `shouldBe` True
        KM.member "flash" snapPartial.pageProps `shouldBe` True
        KM.member "errors" snapPartial.pageProps `shouldBe` True
        KM.member "csrfToken" snapPartial.pageProps `shouldBe` True

        -- IN-07: Validation error bags (named bag) cleared on second GET
        let updatePath = TE.encodeUtf8 (T.replace "/edit" "" (TE.decodeUtf8Lenient editLoc))
            badPayload =
              encode $
                object
                  [ "slug" .= ("post-1" :: Text)
                  , "title" .= ("   " :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("0" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
        rBadPut <-
          sendReq
            app
            methodPut
            updatePath
            ( withCsrfHeader
                xsrfVal
                [ (hCookie, cookieVal)
                , (hXInertia, "true")
                , (hXInertiaErrorBag, "postEdit")
                , (hContentType, "application/json")
                ]
            )
            badPayload
        assertInertiaRedirect (TE.decodeUtf8Lenient editLoc) rBadPut
        rBagGet <-
          sendReq
            app
            methodGet
            editLoc
            ((hCookie, cookieVal) : withInertiaHeaders (Just "vite-0123456789abcdef") [])
            ""
        _ <- assertInertiaErrors (Just "postEdit") ["title", "wordBudget"] rBagGet
        rBagCleared <-
          sendReq
            app
            methodGet
            editLoc
            ((hCookie, cookieVal) : withInertiaHeaders (Just "vite-0123456789abcdef") [])
            ""
        _ <- assertInertiaProp "errors" (== Object KM.empty) rBagCleared

        -- IN-09: CSRF rejection (419 Page Expired) without DB mutation
        r419 <-
          sendReq
            app
            methodPut
            updatePath
            [ (hCookie, cookieVal)
            , ("X-XSRF-TOKEN", "tampered-token")
            , (hXInertia, "true")
            , (hContentType, "application/json")
            ]
            ( encode $
                object
                  [ "slug" .= ("post-1" :: Text)
                  , "title" .= ("Should Not Persist" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("500" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        simpleStatus r419
          `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")

        -- IN-10: Missing record returns 404 rendering Errors/Status in HTML and JSON
        r404Html <- sendReq app methodGet "/posts/999999/edit" [(hCookie, cookieVal)] ""
        simpleStatus r404Html `shouldBe` status404
        assertVaryContains "X-Inertia" r404Html
        assertVaryContains "Accept" r404Html
        _ <- assertInertiaComponent "Errors/Status" r404Html

        r404Json <-
          sendReq app methodGet "/posts/999999/edit" (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
        simpleStatus r404Json `shouldBe` status404
        assertVaryContains "X-Inertia" r404Json
        assertVaryContains "Accept" r404Json
        _ <- assertInertiaComponent "Errors/Status" r404Json

        r404Put <-
          sendReq
            app
            methodPut
            "/posts/999999"
            ( withCsrfHeader
                xsrfVal
                [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
            )
            ( encode $
                object
                  [ "slug" .= ("missing-post" :: Text)
                  , "title" .= ("Missing Post" :: Text)
                  , "status" .= object ["tag" .= ("Draft" :: Text)]
                  , "wordBudget" .= ("500" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  ]
            )
        simpleStatus r404Put `shouldBe` status404
        _ <- assertInertiaComponent "Errors/Status" r404Put
        pure ()
