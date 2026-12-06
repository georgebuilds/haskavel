module Feature.HtmlCompanionSpec (spec) where

import Application (mkStarterWaiAppWithViews, starterExtensions)
import Config (decodeStarterConfig)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (insert)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  CoreConfig (..),
  configSourceFromList,
 )
import Haskavel.Core.App (AppEnv (..), runAppM, sessionConfigFromCore)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  TestDbEnv (..),
  actingAsPrincipal,
  assertHtmlContains,
  assertHtmlNotContains,
  extractCookiePair,
  extractHiddenToken,
  mkTestAppEnv,
  testAuthorPrincipal,
  withHtmxHeaders,
  withIsolatedTestDb,
 )
import Haskavel.Views (hHxRedirect)
import Haskavel.Web.Session (putFlashSuccess, resolveOrInitSession)
import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodGet,
  methodPost,
  status200,
  status303,
  status404,
  status422,
 )
import Network.HTTP.Types.URI (renderSimpleQuery)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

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

encodeForm :: [(Text, Text)] -> LazyByteString
encodeForm pairs =
  LBS.fromStrict (renderSimpleQuery False [(TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- pairs])

resolveRuntimeTemplatePath :: IO FilePath
resolveRuntimeTemplatePath = do
  inStarter <- doesFileExist "application.cabal"
  pure $
    if inStarter
      then "resources" </> "views" </> "posts" </> "edit-runtime.hamlet"
      else "starter" </> "resources" </> "views" </> "posts" </> "edit-runtime.hamlet"

spec :: Spec
spec = do
  describe "Feature.HtmlCompanionSpec runtime template safety (HT-05)" $ do
    it
      "HT-05: rejects DEV_RUNTIME_TEMPLATES=1 in Production with UnsafeProductionDefault and loads runtime template in Development"
      $ do
        let prodSrc =
              configSourceFromList
                [ ("APP_ENV", "production")
                , ("APP_BASE_URL", "https://prod.example.test")
                , ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:5432/prod_db")
                , ("SESSION_SECRET", "prod-secret-value-that-is-well-over-thirty-two-bytes-long")
                , ("MAIL_FROM_ADDRESS", "noreply@prod.example.test")
                , ("DEV_RUNTIME_TEMPLATES", "1")
                ]
        case decodeStarterConfig starterExtensions prodSrc of
          Right _ -> expectationFailure "Expected UnsafeProductionDefault for DEV_RUNTIME_TEMPLATES=1 in Production"
          Left errs ->
            any (\e -> e.errKind == UnsafeProductionDefault && e.errKey == "DEV_RUNTIME_TEMPLATES") errs
              `shouldBe` True

        -- In Development mode, DEV_RUNTIME_TEMPLATES=1 renders edit-runtime.hamlet
        runtimeTemplatePath <- resolveRuntimeTemplatePath
        (baseEnv, _) <- mkTestAppEnv
        (env, authCookie, _) <- actingAsPrincipal testAuthorPrincipal baseEnv
        let devRuntimeView =
              defaultStarterViewRuntime
                { devRuntimeTemplates = True
                , runtimeEditTemplatePath = runtimeTemplatePath
                }
        app <- mkStarterWaiAppWithViews env devRuntimeView
        resp <- sendReq app methodGet "/html/posts/9007199254740993/edit" [(hCookie, authCookie)] ""
        simpleStatus resp `shouldBe` status200
        assertHtmlContains "data-marker=\"hamlet-runtime-v1\"" resp
        assertHtmlContains "Haskavel Starter Post" resp

  describe "Feature.HtmlCompanionSpec Postgres (HT-01..HT-04, XSS-01..XSS-06)" $ do
    it "verifies HT-01..HT-04 full Hamlet layout, bare HTMX fragments, 422 validation, and HX-Redirect" $
      withIsolatedTestDb 4 $ \tenv -> do
        now <- tenv.appEnv.clock.nowUtc
        let acctRec =
              AccountRecord
                { accountRecordEmail = "html-companion@example.test"
                , accountRecordDisplayName = "Starter Author"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
        acctKey <- runAppM tenv.appEnv (transaction_ (runSql (insert acctRec)))
        (authedEnv, authCookie, _) <-
          actingAsPrincipal (accountRecordToPrincipal acctKey acctRec Nothing) tenv.appEnv
        app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

        -- HT-01: Full GET /html/posts and GET /html/posts/create include DOCTYPE, Vite tags, typed links, CSRF token
        rIndex <- sendReq app methodGet "/html/posts" [(hCookie, authCookie)] ""
        simpleStatus rIndex `shouldBe` status200
        assertHtmlContains "<!DOCTYPE html>" rIndex
        assertHtmlContains "http://127.0.0.1:5173/@vite/client" rIndex
        assertHtmlContains "data-empty-state=\"posts\"" rIndex
        assertHtmlContains "href=\"/html/posts/create\"" rIndex

        rCreate <- sendReq app methodGet "/html/posts/create" [(hCookie, authCookie)] ""
        simpleStatus rCreate `shouldBe` status200
        let (mCookie, _) = extractCookiePair (simpleHeaders rCreate)
            createHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rCreate))
            mToken = extractHiddenToken createHtml
        (cookieVal, tokenTxt) <-
          case (mCookie, mToken) of
            (Just c, Just t) -> pure (c, t)
            _ -> fail "Expected session cookie and hidden _token input"

        -- HT-04 (Create via HTMX): persists row and returns 200 + HX-Redirect
        rStoreHtmx <-
          sendReq
            app
            methodPost
            "/html/posts"
            ( withHtmxHeaders
                [ (hCookie, cookieVal)
                , (hContentType, "application/x-www-form-urlencoded")
                ]
            )
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("title", "HTMX Created Post")
                , ("subtitle", "Initial subtitle")
                , ("wordBudget", "1500")
                , ("body", "First body draft")
                ]
            )
        simpleStatus rStoreHtmx `shouldBe` status200
        editLoc <-
          case lookup hHxRedirect (simpleHeaders rStoreHtmx) of
            Just l -> pure l
            Nothing -> fail "Expected HX-Redirect header on valid HTMX create"

        -- HT-01: Full edit page includes DOCTYPE, _token, _method=PUT, and success flash
        rEditFull <- sendReq app methodGet editLoc [(hCookie, cookieVal)] ""
        simpleStatus rEditFull `shouldBe` status200
        assertHtmlContains "<!DOCTYPE html>" rEditFull
        assertHtmlContains "name=\"_token\"" rEditFull
        assertHtmlContains "name=\"_method\" value=\"PUT\"" rEditFull
        assertHtmlContains "Post created." rEditFull

        -- HT-02: HX-Request: true returns bare form fragment without <!DOCTYPE
        rEditFrag <- sendReq app methodGet editLoc (withHtmxHeaders [(hCookie, cookieVal)]) ""
        simpleStatus rEditFrag `shouldBe` status200
        assertHtmlNotContains "<!DOCTYPE" rEditFrag
        assertHtmlContains "id=\"post-edit-form\"" rEditFrag

        -- HT-03: Invalid HTMX submit returns 422 bare fragment with preserved draft and role="alert"
        let updatePath = TE.encodeUtf8 (T.replace "/edit" "" (TE.decodeUtf8Lenient editLoc))
        rBadHtmx <-
          sendReq
            app
            methodPost
            updatePath
            ( withHtmxHeaders
                [ (hCookie, cookieVal)
                , (hContentType, "application/x-www-form-urlencoded")
                ]
            )
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("_method", "PUT")
                , ("slug", "htmx-created-post-1")
                , ("title", "   ")
                , ("subtitle", "Preserved Draft Subtitle")
                , ("_initial_subtitle", "Initial subtitle")
                , ("wordBudget", "-5")
                , ("expected_version", "1")
                , ("body", "Preserved Draft Body")
                ]
            )
        simpleStatus rBadHtmx `shouldBe` status422
        assertHtmlNotContains "<!DOCTYPE" rBadHtmx
        assertHtmlContains "role=\"alert\"" rBadHtmx
        assertHtmlContains "Title cannot be blank." rBadHtmx
        assertHtmlContains "Word budget must be positive." rBadHtmx
        assertHtmlContains "Preserved Draft Subtitle" rBadHtmx
        assertHtmlContains "Preserved Draft Body" rBadHtmx

        -- HT-04: Valid HTMX update persists and returns 200 + HX-Redirect
        rOkHtmx <-
          sendReq
            app
            methodPost
            updatePath
            ( withHtmxHeaders
                [ (hCookie, cookieVal)
                , (hContentType, "application/x-www-form-urlencoded")
                ]
            )
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("_method", "PUT")
                , ("slug", "htmx-updated-slug")
                , ("title", "HTMX Updated Title")
                , ("subtitle", "Updated Sub")
                , ("_initial_subtitle", "Initial subtitle")
                , ("wordBudget", "2200")
                , ("expected_version", "1")
                , ("body", "Updated body")
                ]
            )
        simpleStatus rOkHtmx `shouldBe` status200
        lookup hHxRedirect (simpleHeaders rOkHtmx) `shouldBe` Just editLoc

        -- Missing record returns clean 404 layout / bare HTMX 404
        r404Full <- sendReq app methodGet "/html/posts/999999/edit" [(hCookie, cookieVal)] ""
        simpleStatus r404Full `shouldBe` status404
        assertHtmlContains "<!DOCTYPE html>" r404Full
        assertHtmlContains "404 Not Found" r404Full

        r404Htmx <-
          sendReq app methodGet "/html/posts/999999/edit" (withHtmxHeaders [(hCookie, cookieVal)]) ""
        simpleStatus r404Htmx `shouldBe` status404
        assertHtmlNotContains "<!DOCTYPE" r404Htmx
        assertHtmlContains "404 Not Found" r404Htmx

    it "verifies XSS-01, XSS-02, XSS-03, XSS-04, and XSS-06 automatic escaping across Hamlet templates" $
      withIsolatedTestDb 4 $ \tenv -> do
        now <- tenv.appEnv.clock.nowUtc
        let acctRec =
              AccountRecord
                { accountRecordEmail = "html-xss@example.test"
                , accountRecordDisplayName = "Starter Author"
                , accountRecordRoleTag = "author"
                , accountRecordPasswordHash = emptyPasswordHash
                , accountRecordEmailVerifiedAt = Just now
                , accountRecordUpdatedAt = now
                , accountRecordCreatedAt = now
                }
        acctKey <- runAppM tenv.appEnv (transaction_ (runSql (insert acctRec)))
        (authedEnv, authCookie, _) <-
          actingAsPrincipal (accountRecordToPrincipal acctKey acctRec Nothing) tenv.appEnv
        -- Configure postsPerPage = 1 so pagination link renders @?{(RouteHtmlPostsIndex, [("search", ...), ("page", "2")])}
        let viewRt = defaultStarterViewRuntime {postsPerPage = 1}
        app <- mkStarterWaiAppWithViews authedEnv viewRt

        rCreate <- sendReq app methodGet "/html/posts/create" [(hCookie, authCookie)] ""
        (cookieVal, tokenTxt) <-
          case ( extractCookiePair (simpleHeaders rCreate)
               , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rCreate)))
               ) of
            ((Just c, _), Just t) -> pure (c, t)
            _ -> fail "Expected session cookie and hidden _token"

        -- Create post 1 with XSS-01 (element), XSS-02 (attribute), XSS-03 (textarea) payloads
        let xssTitle = "<script>alert(1)</script>"
            xssAttr = "\" autofocus onfocus=\"alert(2)"
            xssTextarea = "</textarea><img src=x onerror=alert(3)>"
        rStore1 <-
          sendReq
            app
            methodPost
            "/html/posts"
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("title", xssTitle)
                , ("subtitle", xssAttr)
                , ("wordBudget", "1000")
                , ("body", xssTextarea)
                ]
            )
        simpleStatus rStore1 `shouldBe` status303
        editLoc1 <-
          case lookup hLocation (simpleHeaders rStore1) of
            Just l -> pure l
            Nothing -> fail "Expected Location header on store"

        -- Check XSS-01, XSS-02, XSS-03 on edit view
        rEdit1 <- sendReq app methodGet editLoc1 [(hCookie, cookieVal)] ""
        simpleStatus rEdit1 `shouldBe` status200
        assertHtmlContains "&lt;script&gt;alert(1)&lt;/script&gt;" rEdit1
        assertHtmlNotContains "<script>alert(1)</script>" rEdit1
        assertHtmlContains "&quot; autofocus onfocus=&quot;alert(2)" rEdit1
        assertHtmlNotContains "autofocus onfocus=\"alert(2)\"" rEdit1
        assertHtmlContains "&lt;/textarea&gt;&lt;img src=x onerror=alert(3)&gt;" rEdit1
        assertHtmlNotContains "<img src=x onerror=alert(3)>" rEdit1

        -- Create two posts matching XSS-04 search query so pagination emits @?{(RouteHtmlPostsIndex, [("search", q), ("page", "2")])}
        let xssQuery = "a&b=\"1\"<tag>"
        _ <-
          sendReq
            app
            methodPost
            "/html/posts"
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("title", "First " <> xssQuery)
                , ("wordBudget", "1000")
                , ("body", "Body 1")
                ]
            )
        _ <-
          sendReq
            app
            methodPost
            "/html/posts"
            [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("title", "Second " <> xssQuery)
                , ("wordBudget", "1000")
                , ("body", "Body 2")
                ]
            )

        let searchPath =
              "/html/posts" <> renderSimpleQuery True [("search", TE.encodeUtf8 xssQuery)]
        rIndexXss <- sendReq app methodGet searchPath [(hCookie, cookieVal)] ""
        simpleStatus rIndexXss `shouldBe` status200
        assertHtmlNotContains "<tag>" rIndexXss
        assertHtmlContains "search=a%26b%3D%221%22%3Ctag%3E" rIndexXss

        -- XSS-06: Flash banner escapes <b>injected</b> inside role="status" and field errors escape inside role="alert"
        let sessReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, cookieVal)]}
        (sh, _) <-
          resolveOrInitSession
            tenv.appEnv.sessionStore
            tenv.appEnv.config.sessionSecret
            (sessionConfigFromCore tenv.appEnv.config)
            Nothing
            sessReq
        putFlashSuccess sh "<b>injected</b>"
        rFlashXss <- sendReq app methodGet "/html/posts" [(hCookie, cookieVal)] ""
        simpleStatus rFlashXss `shouldBe` status200
        assertHtmlContains "&lt;b&gt;injected&lt;/b&gt;" rFlashXss
        assertHtmlNotContains "<b>injected</b>" rFlashXss
        assertHtmlContains "role=\"status\"" rFlashXss

        rCreateBad <-
          sendReq
            app
            methodPost
            "/html/posts"
            ( withHtmxHeaders
                [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
            )
            ( encodeForm
                [ ("_token", tokenTxt)
                , ("title", "<b>injected</b>")
                , ("wordBudget", "not-a-number")
                , ("body", "Body")
                ]
            )
        simpleStatus rCreateBad `shouldBe` status422
        assertHtmlContains "&lt;b&gt;injected&lt;/b&gt;" rCreateBad
        assertHtmlNotContains "<b>injected</b>" rCreateBad
        assertHtmlContains "role=\"alert\"" rCreateBad
