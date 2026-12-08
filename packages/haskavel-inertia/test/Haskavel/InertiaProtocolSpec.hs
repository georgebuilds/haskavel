{-# LANGUAGE TypeOperators #-}

module Haskavel.InertiaProtocolSpec (spec) where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), eitherDecode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Generics (Generic)
import Haskavel.Auth (Principal (..), anonymousPrincipal)
import Haskavel.Config (AppEnvMode (..))
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Contract (
  Deferred (..),
  HasContract (..),
  Merge (..),
  Once (..),
  contractDeclsOf,
  contractToValue,
  decodeContract,
  deferredField,
  mergeField,
  objectContract,
  onceField,
  reqField,
  textContract,
 )
import Haskavel.Contract.TypeScript (renderTypeScriptModule)
import Haskavel.Inertia (
  BrowserPost,
  HeadNode (..),
  InertiaGet,
  InertiaGetLazy,
  InertiaRuntime (..),
  InertiaShellRuntime (..),
  PageMetadata (..),
  PageWith (..),
  RootShellContext (..),
  RootShellOverrides (..),
  SharedAuth (..),
  SharedFlash (..),
  SharedProps (..),
  SharedUser (..),
  SsrCircuitBreakerConfig (..),
  SsrError (..),
  SsrPage (..),
  checkAssetVersionConflict,
  defaultInertiaShellRuntime,
  emptyRootShellOverrides,
  escapeJsonForScriptTag,
  filterPartialProps,
  hVary,
  hXInertia,
  hXInertiaErrorBag,
  hXInertiaLocation,
  hXInertiaPartialComponent,
  hXInertiaPartialData,
  hXInertiaPartialExcept,
  hXInertiaVersion,
  injectSsrIntoHtml,
  isLoopbackSsrEndpoint,
  maxSsrResponseBytes,
  mergeSharedProps,
  newSsrCircuitBreaker,
  page,
  pageWith,
  parseSsrPageBytes,
  redirectSeeOther,
  renderHeadNodesText,
  renderInertiaDocument,
  renderInertiaDocumentWithContext,
  renderInertiaError,
  resolveRootShellContext,
  sharedAuthFromPrincipal,
  varyInertiaAcceptValue,
  withBodyClass,
  withClearHistory,
  withHeadFromProps,
  withHeadM,
  withLangFromProps,
  withSsrCircuitBreaker,
  withTitleFromProps,
 )
import Haskavel.Services (Clock (..), noopLogger, systemClock)
import Haskavel.Web.Security (SecretAuditConfig (..))
import Haskavel.Web.Session (
  defaultSessionConfig,
  newInMemorySessionStore,
  putFlashErrors,
  putFlashNotice,
  putFlashSuccess,
  resolveOrInitSession,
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
  status404,
  status409,
  status422,
  status500,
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
import Servant.API (NamedRoutes, (:-), (:>))
import Servant.Server (Context (..), Handler, ServerError (..), err404, err409, serveWithContext)
import Servant.Server.Generic (AsServerT)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

data DemoProps = DemoProps
  { title :: !Text
  , summary :: !Text
  , secondary :: !Text
  }
  deriving stock (Eq, Show)

instance HasContract DemoProps where
  contract =
    objectContract "DemoProps" $
      DemoProps
        <$> reqField "title" (.title) textContract
        <*> reqField "summary" (.summary) textContract
        <*> reqField "secondary" (.secondary) textContract

newtype DemoForm = DemoForm {formTitle :: Text}
  deriving stock (Eq, Show)

instance HasContract DemoForm where
  contract =
    objectContract "DemoForm" $
      DemoForm <$> reqField "title" (.formTitle) textContract

data DemoRoutes mode = DemoRoutes
  { showDemo :: mode :- "demo" :> InertiaGet "Demo/Show" DemoProps
  , saveDemo :: mode :- "demo" :> BrowserPost DemoForm
  , missingDemo :: mode :- "missing" :> InertiaGet "Demo/Show" DemoProps
  , conflictDemo :: mode :- "conflict" :> InertiaGet "Demo/Show" DemoProps
  }
  deriving stock (Generic)

data ShellRoutes mode = ShellRoutes
  { shellDemo :: mode :- "shell" :> InertiaGetLazy "Demo/Shell" DemoProps
  , cleanShellDemo :: mode :- "clean-shell" :> InertiaGetLazy "Demo/Shell" DemoProps
  }
  deriving stock (Generic)

data ShellCounters = ShellCounters
  { shellDefaultHeadCalls :: !(IORef Int)
  , shellDefaultLangCalls :: !(IORef Int)
  , shellDefaultBodyClassCalls :: !(IORef Int)
  , shellOverrideCalls :: !(IORef Int)
  }

newShellCounters :: IO ShellCounters
newShellCounters =
  ShellCounters
    <$> newIORef 0
    <*> newIORef 0
    <*> newIORef 0
    <*> newIORef 0

assertShellCountersZero :: ShellCounters -> IO ()
assertShellCountersZero counters = do
  readIORef counters.shellDefaultHeadCalls >>= (`shouldBe` 0)
  readIORef counters.shellDefaultLangCalls >>= (`shouldBe` 0)
  readIORef counters.shellDefaultBodyClassCalls >>= (`shouldBe` 0)
  readIORef counters.shellOverrideCalls >>= (`shouldBe` 0)

sendWai :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendWai app method path hdrs body =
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

mkDemoApp :: IO Wai.Application
mkDemoApp = mkDemoAppWithMode Development

mkDemoAppWithMode :: AppEnvMode -> IO Wai.Application
mkDemoAppWithMode envMode = do
  store <- newInMemorySessionStore systemClock defaultSessionConfig
  let secretKey = mkSecret "inertia-protocol-spec-secret-key-at-least-32-bytes"
      principalVal =
        Just
          Principal
            { principalId = "user-7"
            , principalAccountId = Just 7
            , principalEmail = Just "editor@example.test"
            , principalDisplayName = Just "Demo Editor"
            , principalRoles = ["editor"]
            , principalEmailVerified = True
            , principalSessionId = Nothing
            }
  pure $ \req respond -> do
    (sh, csrf) <- resolveOrInitSession store secretKey defaultSessionConfig Nothing req
    let rt =
          InertiaRuntime
            { appEnvMode = envMode
            , assetVersion = "vite-0123456789abcdef"
            , sessionHandle = sh
            , csrfToken = csrf
            , principal = principalVal
            , extraSharedProps = const (pure (KM.singleton "appTag" (String "demo")))
            , secureCookies = False
            , secretAudit = Nothing
            , htmlCompanionShell = const (pure Nothing)
            , renderRootShell = renderInertiaDocument
            , ssrRender = Nothing
            }
        server :: DemoRoutes (AsServerT Handler)
        server =
          DemoRoutes
            { showDemo =
                pure $
                  page
                    DemoProps
                      { title = "Hello"
                      , summary = "Summary"
                      , secondary = "Secondary"
                      }
            , saveDemo = \form ->
                if T.null (T.strip form.formTitle)
                  then do
                    liftIO (putFlashErrors sh (Map.singleton "title" "Title is required."))
                    redirectSeeOther "/demo"
                  else do
                    liftIO (putFlashSuccess sh "Saved!")
                    liftIO (putFlashNotice sh "Synced.")
                    redirectSeeOther "/demo"
            , missingDemo =
                throwError err404 {errBody = "{\"error\":\"Item not found\"}"}
            , conflictDemo =
                throwError err409 {errBody = "{\"error\":\"Already published.\"}"}
            }
        ctx = rt :. EmptyContext
    serveWithContext (Proxy @(NamedRoutes DemoRoutes)) ctx server req respond

decodeObj :: LazyByteString -> IO (KM.KeyMap Value)
decodeObj raw =
  case eitherDecode @Value raw of
    Right (Object o) -> pure o
    other -> fail ("Expected JSON object, got: " <> show other)

shellDemoProps :: DemoProps
shellDemoProps =
  DemoProps
    { title = "Page <title> & \"quoted\""
    , summary = "Page <description> & \"quoted\""
    , secondary = "fr-CA"
    }

instrumentedShellRuntime :: ShellCounters -> InertiaShellRuntime
instrumentedShellRuntime counters =
  InertiaShellRuntime
    { defaultHead = \_ -> do
        modifyIORef' counters.shellDefaultHeadCalls (+ 1)
        pure
          [ HeadTitle "Default <title>"
          , HeadMeta "description" "Default description"
          , HeadMeta "robots" "index,follow"
          , HeadLink "canonical" "https://example.test/default" []
          ]
    , defaultLang = \req -> do
        modifyIORef' counters.shellDefaultLangCalls (+ 1)
        pure
          ( maybe
              "fr-FR"
              TE.decodeUtf8Lenient
              (lookup "X-Demo-Lang" (Wai.requestHeaders req))
          )
    , defaultBodyClass = \_ -> do
        modifyIORef' counters.shellDefaultBodyClassCalls (+ 1)
        pure (Just "default-body")
    , renderRootShellWithContext = renderInertiaDocumentWithContext
    }

mkShellApp :: ShellCounters -> Maybe InertiaShellRuntime -> IO Wai.Application
mkShellApp counters mShellRuntime = do
  store <- newInMemorySessionStore systemClock defaultSessionConfig
  let secretKey = mkSecret "inertia-shell-spec-secret-key-at-least-32-bytes"
  pure $ \req respond -> do
    (sh, csrf) <- resolveOrInitSession store secretKey defaultSessionConfig Nothing req
    let rt =
          InertiaRuntime
            { appEnvMode = Development
            , assetVersion = "shell-v1"
            , sessionHandle = sh
            , csrfToken = csrf
            , principal = Nothing
            , extraSharedProps = const (pure KM.empty)
            , secureCookies = False
            , secretAudit = Nothing
            , htmlCompanionShell = const (pure Nothing)
            , renderRootShell = \pageVal mCompanion ->
                "<!--legacy-shell-->" <> renderInertiaDocument pageVal mCompanion
            , ssrRender = Nothing
            }
        server :: ShellRoutes (AsServerT Handler)
        server =
          ShellRoutes
            { shellDemo =
                withBodyClass "page-body"
                  $ withLangFromProps (.secondary)
                  $ withTitleFromProps (.title)
                  $ withHeadM
                    ( do
                        liftIO (modifyIORef' counters.shellOverrideCalls (+ 1))
                        pure
                          [ HeadJsonLd
                              ( object
                                  [ "@context" .= ("https://schema.org" :: Text)
                                  , "name" .= ("</script><script>evil()</script>" :: Text)
                                  ]
                              )
                          , HeadLink
                              "alternate"
                              "https://example.test/fr?a=1&b=2"
                              [("hreflang", "fr-CA"), ("onclick", "evil()"), ("data-kind", "locale")]
                          , HeadLink "unsafe" "java\nscript:alert(1)" []
                          ]
                    )
                  $ withHeadFromProps
                    ( \propsVal ->
                        [ HeadMeta "description" propsVal.summary
                        , HeadMetaProperty "og:title" propsVal.title
                        , HeadMetaHttpEquiv "content-language" propsVal.secondary
                        , HeadLink "canonical" "https://example.test/page?a=1&b=2" []
                        ]
                    )
                  $ pageWith (pure shellDemoProps)
            , cleanShellDemo = pageWith (pure shellDemoProps)
            }
    case mShellRuntime of
      Nothing ->
        serveWithContext
          (Proxy @(NamedRoutes ShellRoutes))
          (rt :. EmptyContext)
          server
          req
          respond
      Just shellRuntime ->
        serveWithContext
          (Proxy @(NamedRoutes ShellRoutes))
          (rt :. shellRuntime :. EmptyContext)
          server
          req
          respond

spec :: Spec
spec = describe "Haskavel.InertiaProtocolSpec (IN-01..IN-10)" $ do
  it "ROOT-01: resolves right-biased typed head overrides with normalized lang and body class" $ do
    let overrides =
          emptyRootShellOverrides
            { overrideLang = Just " \n fr-CA \t"
            , overrideHead =
                [ HeadTitle "Page <title>"
                , HeadMeta "description" "Page & description"
                ]
            , overrideBodyClass = Just " page \n shell\t"
            }
        resolved =
          resolveRootShellContext
            "en"
            [HeadTitle "Default", HeadMeta "description" "Default", HeadMeta "robots" "index"]
            (Just "default-body")
            overrides
    resolved.shellLang `shouldBe` "fr-CA"
    resolved.shellBodyClass `shouldBe` Just "page shell"
    resolved.shellHead
      `shouldBe` [ HeadMeta "robots" "index"
                 , HeadTitle "Page <title>"
                 , HeadMeta "description" "Page & description"
                 ]
    let cleared =
          resolveRootShellContext
            "en"
            []
            (Just "default-body")
            emptyRootShellOverrides {overrideBodyClass = Just " \n\t"}
    cleared.shellBodyClass `shouldBe` Nothing
    cleared.shellLang `shouldBe` "en"

  it "ROOT-02: escapes every typed head variant and blocks raw HTML and unsafe link injection" $ do
    let rendered =
          renderHeadNodesText
            [ HeadTitle "Page <title> & \"quoted\""
            , HeadMeta "description" "5 < 6 & \"quoted\""
            , HeadMetaProperty "og:title" "Tom & Sue"
            , HeadMetaHttpEquiv "content-language" "fr-CA"
            , HeadLink "canonical" "https://example.test/?a=1&b=2" []
            , HeadLink
                "alternate"
                "https://example.test/fr"
                [("hreflang", "fr-CA"), ("onclick", "evil()"), ("rel", "spoof"), ("data-kind", "locale")]
            , HeadLink "unsafe" "java\nscript:alert(1)" []
            , HeadJsonLd (object ["name" .= ("</script><script>evil()</script>" :: Text)])
            ]
    rendered
      `shouldSatisfy` T.isInfixOf "<title data-inertia>Page &lt;title&gt; &amp; &quot;quoted&quot;</title>"
    rendered
      `shouldSatisfy` T.isInfixOf "<meta name=\"description\" content=\"5 &lt; 6 &amp; &quot;quoted&quot;\">"
    rendered `shouldSatisfy` T.isInfixOf "<meta property=\"og:title\" content=\"Tom &amp; Sue\">"
    rendered `shouldSatisfy` T.isInfixOf "<meta http-equiv=\"content-language\" content=\"fr-CA\">"
    rendered `shouldSatisfy` T.isInfixOf "href=\"https://example.test/?a=1&amp;b=2\""
    rendered `shouldSatisfy` T.isInfixOf "hreflang=\"fr-CA\""
    rendered `shouldSatisfy` T.isInfixOf "data-kind=\"locale\""
    rendered
      `shouldSatisfy` T.isInfixOf "\\u003c/script\\u003e\\u003cscript\\u003eevil()\\u003c/script\\u003e"
    rendered `shouldSatisfy` (not . T.isInfixOf "onclick")
    rendered `shouldSatisfy` (not . T.isInfixOf "javascript:")
    rendered `shouldSatisfy` (not . T.isInfixOf "rel=\"spoof\"")
    rendered `shouldSatisfy` (not . T.isInfixOf "</script><script>")

  it "ROOT-03: keeps clean defaults and preserves the legacy renderer without the optional context" $ do
    counters <- newShellCounters
    app <- mkShellApp counters (Just defaultInertiaShellRuntime)
    response <- sendWai app methodGet "/clean-shell" [] ""
    simpleStatus response `shouldBe` status200
    let html = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody response))
    html `shouldSatisfy` T.isInfixOf "<html lang=\"en\">"
    html `shouldSatisfy` T.isInfixOf "<title data-inertia>Haskavel</title>"
    html `shouldSatisfy` T.isInfixOf "</head><body><div id=\"app\"></div>"
    html `shouldSatisfy` (not . T.isInfixOf "<!--legacy-shell-->")
    assertShellCountersZero counters

    legacyApp <- mkShellApp counters Nothing
    legacyResponse <- sendWai legacyApp methodGet "/shell" [] ""
    simpleStatus legacyResponse `shouldBe` status200
    let legacyHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody legacyResponse))
    legacyHtml `shouldSatisfy` T.isInfixOf "<!--legacy-shell-->"
    legacyHtml `shouldSatisfy` T.isInfixOf "<title data-inertia>Haskavel</title>"
    legacyHtml `shouldSatisfy` (not . T.isInfixOf "Page &lt;title&gt;")
    assertShellCountersZero counters

  it "ROOT-04: resolves request-aware defaults for pages without overrides" $ do
    counters <- newShellCounters
    app <- mkShellApp counters (Just (instrumentedShellRuntime counters))
    response <- sendWai app methodGet "/clean-shell" [("X-Demo-Lang", "de-DE")] ""
    simpleStatus response `shouldBe` status200
    let html = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody response))
    html `shouldSatisfy` T.isInfixOf "<html lang=\"de-DE\">"
    html `shouldSatisfy` T.isInfixOf "<title data-inertia>Default &lt;title&gt;</title>"
    html `shouldSatisfy` T.isInfixOf "<meta name=\"description\" content=\"Default description\">"
    html `shouldSatisfy` T.isInfixOf "<meta name=\"robots\" content=\"index,follow\">"
    html `shouldSatisfy` T.isInfixOf "<body class=\"default-body\">"
    readIORef counters.shellDefaultHeadCalls >>= (`shouldBe` 1)
    readIORef counters.shellDefaultLangCalls >>= (`shouldBe` 1)
    readIORef counters.shellDefaultBodyClassCalls >>= (`shouldBe` 1)
    readIORef counters.shellOverrideCalls >>= (`shouldBe` 0)

  it "ROOT-05: applies prop-derived and effectful page overrides only to the initial HTML shell" $ do
    counters <- newShellCounters
    app <- mkShellApp counters (Just (instrumentedShellRuntime counters))
    response <- sendWai app methodGet "/shell" [] ""
    simpleStatus response `shouldBe` status200
    let html = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody response))
    html `shouldSatisfy` T.isInfixOf "<html lang=\"fr-CA\">"
    html
      `shouldSatisfy` T.isInfixOf "<title data-inertia>Page &lt;title&gt; &amp; &quot;quoted&quot;</title>"
    html
      `shouldSatisfy` T.isInfixOf
        "<meta name=\"description\" content=\"Page &lt;description&gt; &amp; &quot;quoted&quot;\">"
    html
      `shouldSatisfy` T.isInfixOf "<meta property=\"og:title\" content=\"Page &lt;title&gt; &amp; &quot;quoted&quot;\">"
    html `shouldSatisfy` T.isInfixOf "<meta http-equiv=\"content-language\" content=\"fr-CA\">"
    html `shouldSatisfy` T.isInfixOf "<meta name=\"robots\" content=\"index,follow\">"
    html
      `shouldSatisfy` T.isInfixOf "<link rel=\"canonical\" href=\"https://example.test/page?a=1&amp;b=2\">"
    html `shouldSatisfy` T.isInfixOf "hreflang=\"fr-CA\""
    html `shouldSatisfy` T.isInfixOf "data-kind=\"locale\""
    html `shouldSatisfy` T.isInfixOf "<body class=\"page-body\">"
    html
      `shouldSatisfy` T.isInfixOf "\\u003c/script\\u003e\\u003cscript\\u003eevil()\\u003c/script\\u003e"
    html `shouldSatisfy` (not . T.isInfixOf "Default description")
    html `shouldSatisfy` (not . T.isInfixOf "Default &lt;title&gt;")
    html `shouldSatisfy` (not . T.isInfixOf "onclick")
    html `shouldSatisfy` (not . T.isInfixOf "javascript:")
    html `shouldSatisfy` (not . T.isInfixOf "</script><script>")
    T.count "<title data-inertia>" html `shouldBe` 1
    T.count "<meta name=\"description\"" html `shouldBe` 1
    T.count "<link rel=\"canonical\"" html `shouldBe` 1
    readIORef counters.shellDefaultHeadCalls >>= (`shouldBe` 1)
    readIORef counters.shellDefaultLangCalls >>= (`shouldBe` 1)
    readIORef counters.shellDefaultBodyClassCalls >>= (`shouldBe` 1)
    readIORef counters.shellOverrideCalls >>= (`shouldBe` 1)

  it "ROOT-06: leaves XHR JSON unchanged and skips all shell effects on XHR and HEAD" $ do
    counters <- newShellCounters
    app <- mkShellApp counters (Just (instrumentedShellRuntime counters))
    jsonResponse <-
      sendWai
        app
        methodGet
        "/shell"
        [(hXInertia, "true"), (hXInertiaVersion, "shell-v1")]
        ""
    simpleStatus jsonResponse `shouldBe` status200
    lookup hXInertia (simpleHeaders jsonResponse) `shouldBe` Just "true"
    envelope <- decodeObj (simpleBody jsonResponse)
    KM.size envelope `shouldBe` 6
    KM.lookup "component" envelope `shouldBe` Just (String "Demo/Shell")
    KM.member "head" envelope `shouldBe` False
    KM.member "lang" envelope `shouldBe` False
    KM.member "bodyClass" envelope `shouldBe` False
    assertShellCountersZero counters

    headResponse <- sendWai app methodHead "/shell" [] ""
    simpleStatus headResponse `shouldBe` status200
    simpleBody headResponse `shouldBe` LBS.empty
    assertShellCountersZero counters

  it "IN-02: escapes <, >, &, U+2028, and U+2029 inside script JSON and decodes back verbatim" $ do
    let payloadTxt = "</script><script>evil()</script><!--\x2028\x2029&"
        rawJson = LBS.fromStrict (TE.encodeUtf8 ("{\"msg\":\"" <> payloadTxt <> "\"}"))
        escaped = escapeJsonForScriptTag rawJson
        escapedTxt = TE.decodeUtf8Lenient (LBS.toStrict escaped)
    escapedTxt `shouldSatisfy` (not . T.isInfixOf "</script>")
    escapedTxt `shouldSatisfy` T.isInfixOf "\\u003c/script\\u003e"
    escapedTxt `shouldSatisfy` T.isInfixOf "\\u0026"
    escapedTxt `shouldSatisfy` T.isInfixOf "\\u2028"
    escapedTxt `shouldSatisfy` T.isInfixOf "\\u2029"
    obj <- decodeObj escaped
    KM.lookup "msg" obj `shouldBe` Just (String payloadTxt)

  it
    "IN-05: applies combined Partial-Data and Partial-Except while preserving auth, flash, errors, csrfToken"
    $ do
      let baseObj =
            KM.fromList
              [ ("title", String "T")
              , ("summary", String "S")
              , ("secondary", String "Sec")
              , ("auth", object [])
              , ("flash", object [])
              , ("errors", object [])
              , ("csrfToken", String "tok")
              ]
          hdrs =
            [ (hXInertiaPartialComponent, "Demo/Show")
            , (hXInertiaPartialData, "title,summary")
            , (hXInertiaPartialExcept, "summary,auth,errors")
            ]
          filtered = filterPartialProps True "Demo/Show" hdrs baseObj
      KM.member "title" filtered `shouldBe` True
      KM.member "summary" filtered `shouldBe` False
      KM.member "secondary" filtered `shouldBe` False
      KM.member "auth" filtered `shouldBe` True
      KM.member "flash" filtered `shouldBe` True
      KM.member "errors" filtered `shouldBe` True
      KM.member "csrfToken" filtered `shouldBe` True

  it "IN-06: merges SharedProps with reserved keys taking precedence over page collisions" $ do
    sharedAuthFromPrincipal (Just anonymousPrincipal) `shouldBe` SharedAuth Nothing
    let adminPrincipal =
          Principal
            { principalId = "u-9"
            , principalAccountId = Just 9
            , principalEmail = Just "admin@example.test"
            , principalDisplayName = Just "Admin"
            , principalRoles = ["admin"]
            , principalEmailVerified = True
            , principalSessionId = Just "secret-session-id"
            }
        shared =
          SharedProps
            { auth = sharedAuthFromPrincipal (Just adminPrincipal)
            , flash = SharedFlash (Just "ok") Nothing Nothing Map.empty
            , errors = KM.empty
            , csrfToken = "real-csrf"
            , extra = KM.singleton "locale" (String "en")
            }
        pageObj = KM.fromList [("title", String "Hello"), ("csrfToken", String "spoofed")]
    case mergeSharedProps pageObj shared of
      Object o -> do
        KM.lookup "title" o `shouldBe` Just (String "Hello")
        KM.lookup "locale" o `shouldBe` Just (String "en")
        KM.lookup "csrfToken" o `shouldBe` Just (String "real-csrf")
        KM.lookup "auth" o
          `shouldBe` Just
            ( object
                [ "user"
                    .= SharedUser
                      { id = "u-9"
                      , email = Just "admin@example.test"
                      , displayName = Just "Admin"
                      , roles = ["admin"]
                      , emailVerified = True
                      }
                ]
            )
      other -> expectationFailure ("Expected JSON object, got: " <> show other)

  it
    "IN-01, IN-03, IN-04: serves HTML and JSON with Vary: X-Inertia, Accept and preserves flash across 409"
    $ do
      app <- mkDemoApp
      rHtml <- sendWai app methodGet "/demo" [] ""
      simpleStatus rHtml `shouldBe` status200
      lookup hVary (simpleHeaders rHtml) `shouldBe` Just varyInertiaAcceptValue
      let setCookies = [v | (k, v) <- simpleHeaders rHtml, k == "Set-Cookie"]
          cookieVal =
            case setCookies of
              (c1 : c2 : _) ->
                fst (T.breakOn ";" (TE.decodeUtf8Lenient c1))
                  <> "; "
                  <> fst (T.breakOn ";" (TE.decodeUtf8Lenient c2))
              _ -> ""
          xsrfVal =
            case [v | v <- setCookies, "XSRF-TOKEN=" `T.isPrefixOf` TE.decodeUtf8Lenient v] of
              (c : _) -> T.drop (T.length "XSRF-TOKEN=") (fst (T.breakOn ";" (TE.decodeUtf8Lenient c)))
              [] -> ""

      -- Trigger a success flash via POST
      rPost <-
        sendWai
          app
          methodPost
          "/demo"
          [ (hCookie, TE.encodeUtf8 cookieVal)
          , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrfVal)
          , (hContentType, "application/json")
          ]
          "{\"title\":\"Valid\"}"
      simpleStatus rPost `shouldBe` status303
      lookup hLocation (simpleHeaders rPost) `shouldBe` Just "/demo"

      -- Stale version must return 409 WITHOUT popping the pending flash
      r409 <-
        sendWai
          app
          methodGet
          "/demo"
          [ (hCookie, TE.encodeUtf8 cookieVal)
          , (hXInertia, "true")
          , (hXInertiaVersion, "stale-old-version")
          ]
          ""
      simpleStatus r409 `shouldBe` status409
      lookup hXInertiaLocation (simpleHeaders r409) `shouldBe` Just "/demo"
      lookup hVary (simpleHeaders r409) `shouldBe` Just varyInertiaAcceptValue
      simpleBody r409 `shouldBe` ""

      -- Next valid Inertia GET receives the preserved flash and shared auth/extra props
      rJson <-
        sendWai
          app
          methodGet
          "/demo"
          [ (hCookie, TE.encodeUtf8 cookieVal)
          , (hXInertia, "true")
          , (hXInertiaVersion, "vite-0123456789abcdef")
          ]
          ""
      simpleStatus rJson `shouldBe` status200
      lookup hXInertia (simpleHeaders rJson) `shouldBe` Just "true"
      lookup hVary (simpleHeaders rJson) `shouldBe` Just varyInertiaAcceptValue
      obj <- decodeObj (simpleBody rJson)
      case KM.lookup "props" obj of
        Just (Object p) -> do
          KM.lookup "appTag" p `shouldBe` Just (String "demo")
          case KM.lookup "flash" p of
            Just (Object fl) -> do
              KM.lookup "success" fl `shouldBe` Just (String "Saved!")
              KM.lookup "notice" fl `shouldBe` Just (String "Synced.")
            other -> expectationFailure ("Expected flash object, got: " <> show other)
        other -> expectationFailure ("Expected props object, got: " <> show other)

  it "IN-07, IN-09, IN-10: supports named error bags, 419 CSRF rejection, and Errors/Status 404" $ do
    app <- mkDemoApp
    rInit <- sendWai app methodGet "/demo" [] ""
    let setCookies = [v | (k, v) <- simpleHeaders rInit, k == "Set-Cookie"]
        cookieVal =
          case setCookies of
            (c1 : c2 : _) ->
              fst (T.breakOn ";" (TE.decodeUtf8Lenient c1))
                <> "; "
                <> fst (T.breakOn ";" (TE.decodeUtf8Lenient c2))
            _ -> ""
        xsrfVal =
          case [v | v <- setCookies, "XSRF-TOKEN=" `T.isPrefixOf` TE.decodeUtf8Lenient v] of
            (c : _) -> T.drop (T.length "XSRF-TOKEN=") (fst (T.breakOn ";" (TE.decodeUtf8Lenient c)))
            [] -> ""

    -- CSRF failure returns 419 with Vary: X-Inertia, Accept
    r419 <-
      sendWai
        app
        methodPost
        "/demo"
        [(hCookie, TE.encodeUtf8 cookieVal), ("X-XSRF-TOKEN", "wrong"), (hXInertia, "true")]
        "{\"title\":\"Bad\"}"
    simpleStatus r419
      `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")
    lookup hVary (simpleHeaders r419) `shouldBe` Just varyInertiaAcceptValue

    -- Error bag scoping
    rErr <-
      sendWai
        app
        methodPost
        "/demo"
        [ (hCookie, TE.encodeUtf8 cookieVal)
        , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrfVal)
        , (hXInertiaErrorBag, "demoBag")
        , (hContentType, "application/json")
        ]
        "{\"title\":\"   \"}"
    simpleStatus rErr `shouldBe` status303
    rFollow <-
      sendWai
        app
        methodGet
        "/demo"
        [(hCookie, TE.encodeUtf8 cookieVal), (hXInertia, "true")]
        ""
    objErr <- decodeObj (simpleBody rFollow)
    case KM.lookup "props" objErr of
      Just (Object p) ->
        case KM.lookup "errors" p of
          Just (Object errs) ->
            case KM.lookup "demoBag" errs of
              Just (Object bag) -> KM.lookup "title" bag `shouldBe` Just (String "Title is required.")
              other -> expectationFailure ("Expected demoBag, got: " <> show other)
          other -> expectationFailure ("Expected errors, got: " <> show other)
      other -> expectationFailure ("Expected props, got: " <> show other)

    -- IN-10: 404 renders Errors/Status in both HTML and JSON modes
    r404Json <- sendWai app methodGet "/missing" [(hXInertia, "true")] ""
    simpleStatus r404Json `shouldBe` status404
    lookup hVary (simpleHeaders r404Json) `shouldBe` Just varyInertiaAcceptValue
    obj404 <- decodeObj (simpleBody r404Json)
    KM.lookup "component" obj404 `shouldBe` Just (String "Errors/Status")

    r404Html <- sendWai app methodGet "/missing" [] ""
    simpleStatus r404Html `shouldBe` status404
    lookup hVary (simpleHeaders r404Html) `shouldBe` Just varyInertiaAcceptValue
    TE.decodeUtf8Lenient (LBS.toStrict (simpleBody r404Html))
      `shouldSatisfy` T.isInfixOf "Errors/Status"

    -- Direct renderInertiaError call check
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sh, csrf) <-
      resolveOrInitSession
        store
        (mkSecret "0123456789abcdef0123456789abcdef01234567")
        defaultSessionConfig
        Nothing
        defaultRequest
    let rt =
          InertiaRuntime
            { appEnvMode = Development
            , assetVersion = "v1"
            , sessionHandle = sh
            , csrfToken = csrf
            , principal = Nothing
            , extraSharedProps = const (pure KM.empty)
            , secureCookies = False
            , secretAudit = Nothing
            , htmlCompanionShell = const (pure Nothing)
            , renderRootShell = renderInertiaDocument
            , ssrRender = Nothing
            }
    directResp <- renderInertiaError rt defaultRequest status404 "Custom missing"
    Wai.responseStatus directResp `shouldBe` status404

  it "preserves one-shot flash state and returns empty bodies on HEAD InertiaGet and error responses" $ do
    app <- mkDemoApp
    rInit <- sendWai app methodGet "/demo" [] ""
    let setCookies = [v | (k, v) <- simpleHeaders rInit, k == "Set-Cookie"]
        cookieVal =
          case setCookies of
            (c1 : c2 : _) ->
              fst (T.breakOn ";" (TE.decodeUtf8Lenient c1))
                <> "; "
                <> fst (T.breakOn ";" (TE.decodeUtf8Lenient c2))
            _ -> ""
        xsrfVal =
          case [v | v <- setCookies, "XSRF-TOKEN=" `T.isPrefixOf` TE.decodeUtf8Lenient v] of
            (c : _) -> T.drop (T.length "XSRF-TOKEN=") (fst (T.breakOn ";" (TE.decodeUtf8Lenient c)))
            [] -> ""
    -- Trigger a flash message
    rSave <-
      sendWai
        app
        methodPost
        "/demo"
        [ (hCookie, TE.encodeUtf8 cookieVal)
        , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrfVal)
        , (hContentType, "application/json")
        ]
        "{\"title\":\"Valid\"}"
    simpleStatus rSave `shouldBe` status303

    -- HEAD must return empty body and must NOT consume the pending flash message
    rHead <-
      sendWai
        app
        methodHead
        "/demo"
        [(hCookie, TE.encodeUtf8 cookieVal), (hXInertia, "true")]
        ""
    simpleStatus rHead `shouldBe` status200
    simpleBody rHead `shouldBe` LBS.empty

    -- Subsequent GET still receives the flash message
    rGet <-
      sendWai
        app
        methodGet
        "/demo"
        [(hCookie, TE.encodeUtf8 cookieVal), (hXInertia, "true")]
        ""
    simpleStatus rGet `shouldBe` status200
    objGet <- decodeObj (simpleBody rGet)
    case KM.lookup "props" objGet of
      Just (Object p) ->
        case KM.lookup "flash" p of
          Just (Object fl) -> KM.lookup "success" fl `shouldBe` Just (String "Saved!")
          other -> expectationFailure ("Expected flash object, got: " <> show other)
      other -> expectationFailure ("Expected props object, got: " <> show other)

    -- HEAD on 404 error returns empty body with Inertia headers
    rHead404 <- sendWai app methodHead "/missing" [(hXInertia, "true")] ""
    simpleStatus rHead404 `shouldBe` status404
    simpleBody rHead404 `shouldBe` LBS.empty
    lookup hXInertia (simpleHeaders rHead404) `shouldBe` Just "true"

  it "renders Inertia Errors/Status on 409 ServerError and contract-decode 422 failures" $ do
    app <- mkDemoApp
    rInit <- sendWai app methodGet "/demo" [] ""
    let setCookies = [v | (k, v) <- simpleHeaders rInit, k == "Set-Cookie"]
        cookieVal =
          case setCookies of
            (c1 : c2 : _) ->
              fst (T.breakOn ";" (TE.decodeUtf8Lenient c1))
                <> "; "
                <> fst (T.breakOn ";" (TE.decodeUtf8Lenient c2))
            _ -> ""
        xsrfVal =
          case [v | v <- setCookies, "XSRF-TOKEN=" `T.isPrefixOf` TE.decodeUtf8Lenient v] of
            (c : _) -> T.drop (T.length "XSRF-TOKEN=") (fst (T.breakOn ";" (TE.decodeUtf8Lenient c)))
            [] -> ""

    -- 409 ServerError renders Errors/Status with X-Inertia: true and Vary
    r409 <- sendWai app methodGet "/conflict" [(hXInertia, "true")] ""
    simpleStatus r409 `shouldBe` status409
    lookup hXInertia (simpleHeaders r409) `shouldBe` Just "true"
    lookup hVary (simpleHeaders r409) `shouldBe` Just varyInertiaAcceptValue
    obj409 <- decodeObj (simpleBody r409)
    KM.lookup "component" obj409 `shouldBe` Just (String "Errors/Status")

    -- Malformed contract JSON on X-Inertia: true BrowserPost renders Errors/Status 422
    r422 <-
      sendWai
        app
        methodPost
        "/demo"
        [ (hCookie, TE.encodeUtf8 cookieVal)
        , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrfVal)
        , (hXInertia, "true")
        , (hContentType, "application/json")
        ]
        "{\"title\": 12345}"
    simpleStatus r422 `shouldBe` status422
    lookup hXInertia (simpleHeaders r422) `shouldBe` Just "true"
    lookup hVary (simpleHeaders r422) `shouldBe` Just varyInertiaAcceptValue
    obj422 <- decodeObj (simpleBody r422)
    KM.lookup "component" obj422 `shouldBe` Just (String "Errors/Status")

  it
    "L-05: hides raw Aeson parser errors in Production 422 and strips leading // in X-Inertia-Location"
    $ do
      prodApp <- mkDemoAppWithMode Production
      rInit <- sendWai prodApp methodGet "/demo" [] ""
      let setCookies = [v | (k, v) <- simpleHeaders rInit, k == "Set-Cookie"]
          cookieVal =
            case setCookies of
              (c1 : c2 : _) ->
                fst (T.breakOn ";" (TE.decodeUtf8Lenient c1))
                  <> "; "
                  <> fst (T.breakOn ";" (TE.decodeUtf8Lenient c2))
              _ -> ""
          xsrfVal =
            case [v | v <- setCookies, "XSRF-TOKEN=" `T.isPrefixOf` TE.decodeUtf8Lenient v] of
              (c : _) -> T.drop (T.length "XSRF-TOKEN=") (fst (T.breakOn ";" (TE.decodeUtf8Lenient c)))
              [] -> ""

      r422Prod <-
        sendWai
          prodApp
          methodPost
          "/demo"
          [ (hCookie, TE.encodeUtf8 cookieVal)
          , ("X-XSRF-TOKEN", TE.encodeUtf8 xsrfVal)
          , (hContentType, "application/json")
          ]
          "{\"title\": 12345}"
      simpleStatus r422Prod `shouldBe` status422
      objProd <- decodeObj (simpleBody r422Prod)
      KM.lookup "error" objProd `shouldBe` Just (String "Invalid request payload.")

      -- Protocol-relative leading // in rawPathInfo collapses to single / in X-Inertia-Location
      let evilReq =
            defaultRequest
              { Wai.requestMethod = methodGet
              , Wai.rawPathInfo = "//evil.example/path"
              , Wai.rawQueryString = "?next=1"
              , Wai.requestHeaders =
                  [ (hXInertia, "true")
                  , (hXInertiaVersion, "stale-version")
                  ]
              }
      case checkAssetVersionConflict "v2" evilReq [] of
        Nothing -> expectationFailure "Expected 409 asset version conflict"
        Just resp -> do
          Wai.responseStatus resp `shouldBe` status409
          lookup hXInertiaLocation (Wai.responseHeaders resp) `shouldBe` Just "/evil.example/path?next=1"

  it "emits optional TypeScript fields for Deferred and Once and required fields for Merge" $ do
    let decls = contractDeclsOf (Proxy @AdvancedPropContract)
        tsText = renderTypeScriptModule Set.empty decls
    tsText `shouldSatisfy` T.isInfixOf "metrics?: string;"
    tsText `shouldSatisfy` T.isInfixOf "plans?: string;"
    tsText `shouldSatisfy` T.isInfixOf "feed: string;"
    let omittedVal =
          contractToValue
            AdvancedPropContract
              { advMetrics = Deferred Nothing
              , advPlans = Once Nothing
              , advFeed = Merge "feed-v1"
              }
    case omittedVal of
      Object obj -> do
        KM.member "metrics" obj `shouldBe` False
        KM.member "plans" obj `shouldBe` False
        KM.lookup "feed" obj `shouldBe` Just (String "feed-v1")
      other -> expectationFailure ("Expected JSON object, got " <> show other)
    decodeContract @AdvancedPropContract "{\"feed\":\"feed-v1\"}"
      `shouldBe` Right
        AdvancedPropContract
          { advMetrics = Deferred Nothing
          , advPlans = Once Nothing
          , advFeed = Merge "feed-v1"
          }
    decodeContract @AdvancedPropContract
      "{\"metrics\":\"m1\",\"plans\":\"p1\",\"feed\":\"feed-v2\"}"
      `shouldBe` Right
        AdvancedPropContract
          { advMetrics = Deferred (Just "m1")
          , advPlans = Once (Just "p1")
          , advFeed = Merge "feed-v2"
          }
    let clearedPw = withClearHistory (pageWith (pure () :: IO ()))
    clearedPw.pageMeta.metaClearHistory `shouldBe` True

  it "enforces SSR 2 MiB ceiling, loopback URL validation, and circuit breaker open isolation" $ do
    let validJson = "{\"head\":[\"<title>SSR</title>\"],\"body\":\"<div id=\\\"app\\\">SSR body</div>\"}"
    parseSsrPageBytes validJson
      `shouldBe` Right (SsrPage ["<title>SSR</title>"] "<div id=\"app\">SSR body</div>")
    let oversized = BS.replicate (maxSsrResponseBytes + 1) 0x20
    parseSsrPageBytes oversized
      `shouldBe` Left (SsrPayloadTooLarge (maxSsrResponseBytes + 1) maxSsrResponseBytes)
    case parseSsrPageBytes "<html>not json</html>" of
      Left (SsrInvalidResponse _) -> pure ()
      other -> expectationFailure ("Expected SsrInvalidResponse, got " <> show other)

    isLoopbackSsrEndpoint "http://127.0.0.1:13714/render" `shouldBe` True
    isLoopbackSsrEndpoint "http://localhost:13714/render" `shouldBe` True
    isLoopbackSsrEndpoint "http://[::1]:13714/render" `shouldBe` True
    isLoopbackSsrEndpoint "unix:///tmp/inertia.sock" `shouldBe` True
    isLoopbackSsrEndpoint "http://127.0.0.1.evil.test:13714/render" `shouldBe` False
    isLoopbackSsrEndpoint "http://ssr.internal:13714/render" `shouldBe` False
    isLoopbackSsrEndpoint "https://127.0.0.1:13714/render" `shouldBe` False
    isLoopbackSsrEndpoint "http://127.0.0.1:80@attacker.example/render" `shouldBe` False
    isLoopbackSsrEndpoint "http://localhost:pass@169.254.169.254/latest/meta-data/" `shouldBe` False
    isLoopbackSsrEndpoint "http://[::1]:80@attacker.example/" `shouldBe` False
    isLoopbackSsrEndpoint "http://127.0.0.1:evil.test/" `shouldBe` False
    isLoopbackSsrEndpoint "unix://" `shouldBe` False

    let injected =
          injectSsrIntoHtml
            (SsrPage ["<meta name=\"ssr\" content=\"1\">"] "<div id=\"app\"><h1>Hi</h1></div>")
            "<!DOCTYPE html><html><head><title>App</title></head><body><div id=\"app\"></div></body></html>"
    TE.decodeUtf8Lenient (LBS.toStrict injected)
      `shouldBe` "<!DOCTYPE html><html><head><title>App</title><meta name=\"ssr\" content=\"1\"></head><body><div id=\"app\"><h1>Hi</h1></div></body></html>"

    nowNsRef <- newIORef (1_000_000_000 :: Word64)
    callCountRef <- newIORef (0 :: Int)
    let fakeClk =
          systemClock
            { monotonicNsec = readIORef nowNsRef
            }
    breaker <-
      newSsrCircuitBreaker fakeClk SsrCircuitBreakerConfig {ssrFailureThreshold = 2, ssrCooldownMs = 1000}
    let failingRenderer = withSsrCircuitBreaker breaker $ \_ -> do
          modifyIORef' callCountRef (+ 1)
          pure (Left (SsrTransportError "down"))
    _ <- failingRenderer (object [])
    _ <- failingRenderer (object [])
    readIORef callCountRef >>= (`shouldBe` 2)

    -- While open, zero calls reach the underlying renderer
    resOpen <- failingRenderer (object [])
    resOpen `shouldBe` Left SsrCircuitOpen
    readIORef callCountRef >>= (`shouldBe` 2)

    -- After cooldown elapses, probe runs again and resets breaker on success
    writeIORef nowNsRef (3_000_000_000 :: Word64)
    let okRenderer = withSsrCircuitBreaker breaker $ \_ -> do
          modifyIORef' callCountRef (+ 1)
          pure (Right (SsrPage [] "<div id=\"app\">ok</div>"))
    resOk <- okRenderer (object [])
    resOk `shouldBe` Right (SsrPage [] "<div id=\"app\">ok</div>")
    -- Slow failure advances clock during call; cooldown must be measured from failure time
    slowBreaker <-
      newSsrCircuitBreaker fakeClk SsrCircuitBreakerConfig {ssrFailureThreshold = 1, ssrCooldownMs = 1000}
    writeIORef nowNsRef (10_000_000_000 :: Word64)
    let slowFailing = withSsrCircuitBreaker slowBreaker $ \_ -> do
          modifyIORef' callCountRef (+ 1)
          writeIORef nowNsRef (12_000_000_000 :: Word64)
          pure (Left (SsrTimeout 2000))
    _ <- slowFailing (object [])
    -- At t = 12.5s (500ms after failure at 12s), breaker MUST still be open (cooldown until 13s)
    writeIORef nowNsRef (12_500_000_000 :: Word64)
    resStillOpen <- slowFailing (object [])
    resStillOpen `shouldBe` Left SsrCircuitOpen
    readIORef callCountRef >>= (`shouldBe` 4)

  it "runs secretAudit before ssrRender and skips ssrRender on HEAD and X-Inertia JSON requests" $ do
    ssrCallsRef <- newIORef (0 :: Int)
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    let secretKey = mkSecret "0123456789abcdef0123456789abcdef01234567"
        auditCfg =
          SecretAuditConfig
            { forbiddenKeySubstrings = Set.fromList ["secret_key"]
            , allowedExactKeys = Set.fromList ["csrftoken"]
            , canarySecretValues = ["canary-ssr-leak-12345"]
            }
        mkSsrApp titleVal = \req respond -> do
          (sh, csrf) <- resolveOrInitSession store secretKey defaultSessionConfig Nothing req
          let rt =
                InertiaRuntime
                  { appEnvMode = Development
                  , assetVersion = "v1"
                  , sessionHandle = sh
                  , csrfToken = csrf
                  , principal = Nothing
                  , extraSharedProps = const (pure KM.empty)
                  , secureCookies = False
                  , secretAudit = Just (auditCfg, noopLogger)
                  , htmlCompanionShell = const (pure Nothing)
                  , renderRootShell = renderInertiaDocument
                  , ssrRender =
                      Just $ \_ -> do
                        modifyIORef' ssrCallsRef (+ 1)
                        pure (Right (SsrPage ["<meta name=\"x\" content=\"1\">"] "<div id=\"app\">SSR</div>"))
                  }
              srv :: DemoRoutes (AsServerT Handler)
              srv =
                DemoRoutes
                  { showDemo = pure (page DemoProps {title = titleVal, summary = "s", secondary = "2"})
                  , saveDemo = \_ -> redirectSeeOther "/demo"
                  , missingDemo = throwError err404
                  , conflictDemo = throwError err409
                  }
          serveWithContext (Proxy @(NamedRoutes DemoRoutes)) (rt :. EmptyContext) srv req respond

    -- Secret canary triggers 500 BEFORE ssrRender is ever invoked
    leakResp <- sendWai (mkSsrApp "canary-ssr-leak-12345") methodGet "/demo" [] ""
    simpleStatus leakResp `shouldBe` status500
    readIORef ssrCallsRef >>= (`shouldBe` 0)

    -- HEAD and X-Inertia JSON visits never invoke ssrRender
    let cleanApp = mkSsrApp "Safe title"
    headResp <- sendWai cleanApp methodHead "/demo" [] ""
    simpleStatus headResp `shouldBe` status200
    readIORef ssrCallsRef >>= (`shouldBe` 0)

    jsonResp <- sendWai cleanApp methodGet "/demo" [(hXInertia, "true")] ""
    simpleStatus jsonResp `shouldBe` status200
    readIORef ssrCallsRef >>= (`shouldBe` 0)

    -- 409 asset version conflict and 303 mutation redirect never invoke ssrRender
    conflictResp <-
      sendWai
        cleanApp
        methodGet
        "/demo"
        [(hXInertia, "true"), (hXInertiaVersion, "stale-v0")]
        ""
    simpleStatus conflictResp `shouldBe` status409
    readIORef ssrCallsRef >>= (`shouldBe` 0)

    -- Initial HTML GET invokes ssrRender once and injects head + body
    htmlResp <- sendWai cleanApp methodGet "/demo" [] ""
    simpleStatus htmlResp `shouldBe` status200
    readIORef ssrCallsRef >>= (`shouldBe` 1)
    let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody htmlResp))
    htmlTxt `shouldSatisfy` T.isInfixOf "<meta name=\"x\" content=\"1\"></head>"
    htmlTxt `shouldSatisfy` T.isInfixOf "<div id=\"app\">SSR</div>"

data AdvancedPropContract = AdvancedPropContract
  { advMetrics :: !(Deferred Text)
  , advPlans :: !(Once Text)
  , advFeed :: !(Merge Text)
  }
  deriving stock (Eq, Show)

instance HasContract AdvancedPropContract where
  contract =
    objectContract "AdvancedPropContract" $
      AdvancedPropContract
        <$> deferredField "metrics" (.advMetrics) textContract
        <*> onceField "plans" (.advPlans) textContract
        <*> mergeField "feed" (.advFeed) textContract
