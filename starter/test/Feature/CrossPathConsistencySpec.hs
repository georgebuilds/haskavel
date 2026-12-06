module Feature.CrossPathConsistencySpec (spec) where

import Application (mkStarterWaiAppWithViews)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Database.Persist (insert)
import Haskavel.Auth.Password (emptyPasswordHash)
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Inertia (hXInertia)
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
  assertInertiaRedirect,
  assertMaxQueries,
  assertVaryContains,
  extractCookiePair,
  extractHiddenToken,
  extractInertiaPageJson,
  withCsrfHeader,
  withInertiaHeaders,
  withIsolatedTestDb,
 )
import Http.Controllers.Posts (defaultStarterViewRuntime)
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodDelete,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status303,
  status404,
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

encodeForm :: [(Text, Text)] -> LazyByteString
encodeForm pairs =
  LBS.fromStrict (renderSimpleQuery False [(TE.encodeUtf8 k, TE.encodeUtf8 v) | (k, v) <- pairs])

seedAuthSession :: TestDbEnv -> IO (AppEnv, ByteString)
seedAuthSession tenv = do
  now <- tenv.appEnv.clock.nowUtc
  let acctRec =
        AccountRecord
          { accountRecordEmail = "cross-path@example.test"
          , accountRecordDisplayName = "Starter Author"
          , accountRecordRoleTag = "author"
          , accountRecordPasswordHash = emptyPasswordHash
          , accountRecordEmailVerifiedAt = Just now
          , accountRecordUpdatedAt = now
          , accountRecordCreatedAt = now
          }
  acctKey <- runAppM tenv.appEnv (transaction_ (runSql (insert acctRec)))
  (authedEnv, cookieVal, _) <-
    actingAsPrincipal (accountRecordToPrincipal acctKey acctRec Nothing) tenv.appEnv
  pure (authedEnv, cookieVal)

spec :: Spec
spec = describe "Feature.CrossPathConsistencySpec Postgres (CP-01..CP-07)" $ do
  it
    "CP-01: matches empty state across Inertia and HTML paths with <= 2 SQL queries (0 author queries)"
    $ withIsolatedTestDb 4
    $ \tenv -> do
      (authedEnv, authCookie) <- seedAuthSession tenv
      app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

      rInertia <-
        assertMaxQueries tenv.queryCounter 2 $
          sendReq app methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, authCookie)]) ""
      simpleStatus rInertia `shouldBe` status200
      snap <- assertInertiaComponent "Posts/Index" rInertia
      case (KM.lookup "posts" snap.pageProps, KM.lookup "pagination" snap.pageProps) of
        (Just (Array arr), Just (Object pag)) -> do
          V.length arr `shouldBe` 0
          KM.lookup "totalCount" pag `shouldBe` Just (String "0")
        other -> expectationFailure ("Expected empty posts array and pagination, got: " <> show other)

      rHtml <-
        assertMaxQueries tenv.queryCounter 2 $
          sendReq app methodGet "/html/posts" [(hCookie, authCookie)] ""
      simpleStatus rHtml `shouldBe` status200
      assertHtmlContains "data-empty-state=\"posts\"" rHtml
      assertHtmlContains "href=\"/html/posts/create\"" rHtml

  it "CP-02: shares create, list (N+1-free PostWithAuthor), edit, and delete across Inertia and HTML" $
    withIsolatedTestDb 4 $ \tenv -> do
      (authedEnv, authCookie) <- seedAuthSession tenv
      app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

      rInit <- sendReq app methodGet "/posts" [(hCookie, authCookie)] ""
      (cookieVal, xsrfVal) <-
        case extractCookiePair (simpleHeaders rInit) of
          (Just c, Just x) -> pure (c, x)
          _ -> fail "Expected session cookie and XSRF token"

      -- Create Post A via Inertia JSON POST
      rCreateA <-
        sendReq
          app
          methodPost
          "/posts"
          ( withCsrfHeader
              xsrfVal
              [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "title" .= ("Cross-Path Post A" :: Text)
                , "subtitle" .= ("Created via Inertia" :: Text)
                , "embargoDate" .= Null
                , "body" .= ("Body A" :: Text)
                , "wordBudget" .= ("1100" :: Text)
                ]
          )
      simpleStatus rCreateA `shouldBe` status303
      locA <-
        case lookup hLocation (simpleHeaders rCreateA) of
          Just l -> pure l
          Nothing -> fail "Expected Location header for Post A"

      -- Create Post B via Server HTML form POST
      rCreateForm <- sendReq app methodGet "/html/posts/create" [(hCookie, cookieVal)] ""
      formTok <-
        case extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rCreateForm))) of
          Just t -> pure t
          Nothing -> fail "Expected hidden _token input"
      rCreateB <-
        sendReq
          app
          methodPost
          "/html/posts"
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          ( encodeForm
              [ ("_token", formTok)
              , ("title", "Cross-Path Post B")
              , ("subtitle", "Created via HTML")
              , ("wordBudget", "1400")
              , ("body", "Body B")
              ]
          )
      simpleStatus rCreateB `shouldBe` status303
      locB <-
        case lookup hLocation (simpleHeaders rCreateB) of
          Just l -> pure l
          Nothing -> fail "Expected Location header for Post B"

      -- Both index views see BOTH posts with author display name within <= 3 SQL queries (0 N+1)
      rIndexInertia <-
        assertMaxQueries tenv.queryCounter 3 $
          sendReq app methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      snapIdx <- extractInertiaPageJson rIndexInertia
      case KM.lookup "posts" snapIdx.pageProps of
        Just (Array arr) -> V.length arr `shouldBe` 2
        other -> expectationFailure ("Expected 2 posts in Inertia index, got: " <> show other)
      assertHtmlContains "Cross-Path Post A" rIndexInertia
      assertHtmlContains "Cross-Path Post B" rIndexInertia
      assertHtmlContains "Starter Author" rIndexInertia

      rIndexHtml <-
        assertMaxQueries tenv.queryCounter 3 $
          sendReq app methodGet "/html/posts" [(hCookie, cookieVal)] ""
      assertHtmlContains "Cross-Path Post A" rIndexHtml
      assertHtmlContains "Cross-Path Post B" rIndexHtml
      assertHtmlContains "Starter Author" rIndexHtml

      -- Edit Post A via Server HTML (_method=PUT) and observe update via Inertia
      let htmlUpdatePathA = "/html" <> TE.encodeUtf8 (T.replace "/edit" "" (TE.decodeUtf8Lenient locA))
      rHtmlEditA <-
        sendReq
          app
          methodPost
          htmlUpdatePathA
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          ( encodeForm
              [ ("_token", formTok)
              , ("_method", "PUT")
              , ("slug", "post-a-edited-by-html")
              , ("title", "Post A Edited By HTML")
              , ("subtitle", "Created via Inertia")
              , ("_initial_subtitle", "Created via Inertia")
              , ("clear_subtitle", "1")
              , ("wordBudget", "1800")
              , ("expected_version", "1")
              , ("body", "Edited body A")
              ]
          )
      simpleStatus rHtmlEditA `shouldBe` status303

      rInertiaReadA <-
        sendReq app methodGet locA (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      snapA <- extractInertiaPageJson rInertiaReadA
      case KM.lookup "post" snapA.pageProps of
        Just (Object p) -> do
          KM.lookup "title" p `shouldBe` Just (String "Post A Edited By HTML")
          KM.lookup "subtitle" p `shouldBe` Just Null
          KM.lookup "wordBudget" p `shouldBe` Just (String "1800")
        other -> expectationFailure ("Expected updated post A, got: " <> show other)

      -- Delete Post B via Inertia DELETE and verify HTML edit returns 404
      let inertiaDeletePathB =
            TE.encodeUtf8
              (T.replace "/html" "" (T.replace "/edit" "" (TE.decodeUtf8Lenient locB)))
      rDelB <-
        sendReq
          app
          methodDelete
          inertiaDeletePathB
          (withCsrfHeader xsrfVal [(hCookie, cookieVal), (hXInertia, "true")])
          ""
      assertInertiaRedirect "/posts" rDelB

      rHtmlMissingB <- sendReq app methodGet locB [(hCookie, cookieVal)] ""
      simpleStatus rHtmlMissingB `shouldBe` status404

  it
    "CP-03 & CP-05: matches invalid form errors, PRG draft preservation, and one-shot success flashes"
    $ withIsolatedTestDb 4
    $ \tenv -> do
      (authedEnv, authCookie) <- seedAuthSession tenv
      app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

      rInit <- sendReq app methodGet "/html/posts/create" [(hCookie, authCookie)] ""
      (cookieVal, xsrfVal, formTok) <-
        case ( extractCookiePair (simpleHeaders rInit)
             , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rInit)))
             ) of
          ((Just c, Just x), Just t) -> pure (c, x, t)
          _ -> fail "Expected session cookie, XSRF token, and hidden _token"

      -- Invalid Inertia create -> 303 + identical field error keys + 0 DB rows
      rBadInertia <-
        sendReq
          app
          methodPost
          "/posts"
          ( withCsrfHeader
              xsrfVal
              [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "title" .= ("   " :: Text)
                , "subtitle" .= Null
                , "embargoDate" .= Null
                , "body" .= ("Draft" :: Text)
                , "wordBudget" .= ("0" :: Text)
                ]
          )
      assertInertiaRedirect "/posts/create" rBadInertia
      rInertiaErrs <-
        sendReq app methodGet "/posts/create" (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      inertiaErrObj <- assertInertiaErrors Nothing ["title", "wordBudget"] rInertiaErrs
      KM.lookup "title" inertiaErrObj `shouldBe` Just (String "Title cannot be blank.")
      KM.lookup "wordBudget" inertiaErrObj `shouldBe` Just (String "Word budget must be positive.")

      -- Invalid HTML create (plain PRG) -> 303 + oldInput preserved + _token/_method stripped + identical error messages
      rBadHtml <-
        sendReq
          app
          methodPost
          "/html/posts"
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          ( encodeForm
              [ ("_token", formTok)
              , ("_method", "POST")
              , ("title", "   ")
              , ("subtitle", "Kept Draft Sub")
              , ("wordBudget", "0")
              , ("body", "Kept Draft Body")
              ]
          )
      simpleStatus rBadHtml `shouldBe` status303
      lookup hLocation (simpleHeaders rBadHtml) `shouldBe` Just "/html/posts/create"

      rHtmlErrs <- sendReq app methodGet "/html/posts/create" [(hCookie, cookieVal)] ""
      simpleStatus rHtmlErrs `shouldBe` status200
      assertHtmlContains "Title cannot be blank." rHtmlErrs
      assertHtmlContains "Word budget must be positive." rHtmlErrs
      assertHtmlContains "Kept Draft Sub" rHtmlErrs
      assertHtmlContains "Kept Draft Body" rHtmlErrs

      -- Confirm 0 rows were inserted by either invalid submit
      rStillEmpty <- sendReq app methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      snapEmpty <- extractInertiaPageJson rStillEmpty
      case KM.lookup "posts" snapEmpty.pageProps of
        Just (Array arr) -> V.length arr `shouldBe` 0
        other -> expectationFailure ("Expected 0 posts after invalid submits, got: " <> show other)

      -- CP-05: Valid save flashes "Post changes saved." once and clears on second GET on both paths
      rCreate <-
        sendReq
          app
          methodPost
          "/posts"
          ( withCsrfHeader
              xsrfVal
              [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "title" .= ("Flash Parity Post" :: Text)
                , "subtitle" .= Null
                , "embargoDate" .= Null
                , "body" .= ("Body" :: Text)
                , "wordBudget" .= ("1000" :: Text)
                ]
          )
      editLoc <-
        case lookup hLocation (simpleHeaders rCreate) of
          Just l -> pure l
          Nothing -> fail "Expected Location header on create"
      let updateLoc = TE.encodeUtf8 (T.replace "/edit" "" (TE.decodeUtf8Lenient editLoc))
      -- Pop creation flash first
      _ <- sendReq app methodGet editLoc (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""

      -- Inertia update flash lifecycle
      _ <-
        sendReq
          app
          methodPut
          updateLoc
          ( withCsrfHeader
              xsrfVal
              [(hCookie, cookieVal), (hXInertia, "true"), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "slug" .= ("flash-parity-updated-1" :: Text)
                , "title" .= ("Flash Parity Updated 1" :: Text)
                , "status" .= object ["tag" .= ("Draft" :: Text)]
                , "wordBudget" .= ("1000" :: Text)
                , "expectedVersion" .= ("1" :: Text)
                ]
          )
      rFlash1 <- sendReq app methodGet editLoc (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      assertInertiaFlash "success" (Just "Post changes saved.") rFlash1
      rFlash2 <- sendReq app methodGet editLoc (withInertiaHeaders Nothing [(hCookie, cookieVal)]) ""
      assertInertiaFlash "success" Nothing rFlash2

      -- HTML update flash lifecycle
      let htmlEditLoc = "/html" <> editLoc
          htmlUpdateLoc = "/html" <> updateLoc
      _ <-
        sendReq
          app
          methodPost
          htmlUpdateLoc
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          ( encodeForm
              [ ("_token", formTok)
              , ("_method", "PUT")
              , ("slug", "flash-parity-updated-2")
              , ("title", "Flash Parity Updated 2")
              , ("wordBudget", "1000")
              , ("expected_version", "2")
              , ("body", "Body")
              ]
          )
      rHtmlFlash1 <- sendReq app methodGet htmlEditLoc [(hCookie, cookieVal)] ""
      assertHtmlContains "lh-flash-ok" rHtmlFlash1
      assertHtmlContains "Post changes saved." rHtmlFlash1
      rHtmlFlash2 <- sendReq app methodGet htmlEditLoc [(hCookie, cookieVal)] ""
      assertHtmlNotContains "lh-flash-ok" rHtmlFlash2

  it
    "CP-04, CP-06, CP-07: matches 404 missing records, 419 CSRF rejection, and XSS escaping across both paths"
    $ withIsolatedTestDb 4
    $ \tenv -> do
      (authedEnv, authCookie) <- seedAuthSession tenv
      app <- mkStarterWaiAppWithViews authedEnv defaultStarterViewRuntime

      -- CP-04: Missing record returns 404 on both paths without SQL leaks
      r404Inertia <-
        sendReq app methodGet "/posts/999999/edit" (withInertiaHeaders Nothing [(hCookie, authCookie)]) ""
      simpleStatus r404Inertia `shouldBe` status404
      assertVaryContains "X-Inertia" r404Inertia
      assertVaryContains "Accept" r404Inertia
      _ <- assertInertiaComponent "Errors/Status" r404Inertia
      assertHtmlNotContains "SELECT" r404Inertia

      r404Html <- sendReq app methodGet "/html/posts/999999/edit" [(hCookie, authCookie)] ""
      simpleStatus r404Html `shouldBe` status404
      assertHtmlContains "404 Not Found" r404Html
      assertHtmlNotContains "SELECT" r404Html

      -- CP-06: CSRF rejection returns 419 on both paths with 0 DB mutations
      rInit <- sendReq app methodGet "/html/posts/create" [(hCookie, authCookie)] ""
      (cookieVal, formTok) <-
        case ( extractCookiePair (simpleHeaders rInit)
             , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rInit)))
             ) of
          ((Just c, _), Just t) -> pure (c, t)
          _ -> fail "Expected session cookie and hidden _token"
      r419Inertia <-
        sendReq
          app
          methodPost
          "/posts"
          [ (hCookie, cookieVal)
          , ("X-XSRF-TOKEN", "bad")
          , (hXInertia, "true")
          , (hContentType, "application/json")
          ]
          ( encode $
              object
                [ "title" .= ("Unauthorized" :: Text)
                , "subtitle" .= Null
                , "embargoDate" .= Null
                , "body" .= ("Body" :: Text)
                , "wordBudget" .= ("1000" :: Text)
                ]
          )
      simpleStatus r419Inertia
        `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")

      r419Html <-
        sendReq
          app
          methodPost
          "/html/posts"
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          (encodeForm [("_token", "bad"), ("title", "Unauthorized"), ("wordBudget", "1000")])
      simpleStatus r419Html
        `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")

      -- CP-07: XSS payload stored once is escaped on BOTH Inertia initial HTML and Server HTML views
      let xssPayload = "</script><script>alert(7)</script>"
      rStored <-
        sendReq
          app
          methodPost
          "/html/posts"
          [(hCookie, cookieVal), (hContentType, "application/x-www-form-urlencoded")]
          ( encodeForm
              [ ("_token", formTok)
              , ("title", xssPayload)
              , ("wordBudget", "1000")
              , ("body", "</textarea><img src=x onerror=alert(7)>")
              ]
          )
      simpleStatus rStored `shouldBe` status303

      rInertiaDoc <- sendReq app methodGet "/posts" [(hCookie, cookieVal)] ""
      assertHtmlNotContains "</script><script>alert(7)</script>" rInertiaDoc
      assertHtmlContains
        "\\u003c/script\\u003e\\u003cscript\\u003ealert(7)\\u003c/script\\u003e"
        rInertiaDoc

      rHtmlDoc <- sendReq app methodGet "/html/posts" [(hCookie, cookieVal)] ""
      assertHtmlNotContains "<script>alert(7)</script>" rHtmlDoc
      assertHtmlContains "&lt;/script&gt;&lt;script&gt;alert(7)&lt;/script&gt;" rHtmlDoc
