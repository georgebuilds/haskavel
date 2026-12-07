module Feature.QualityRegressionSpec (spec) where

import Actions.Posts (
  createPostAction,
  deletePostAction,
 )
import Application (mkStarterWaiApp)
import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Database.Persist (Entity (..), insert)
import Database.Persist.Sql (Single (..), fromSqlKey, rawSql, toSqlKey)
import Domain.Posts (PostId (..), mkPostTitle, mkWordBudget)
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction_)
import Haskavel.Inertia (hXInertia)
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  actingAsPrincipal,
  assertInertiaComponent,
  assertInertiaRedirect,
  assertVaryContains,
  defaultSqliteTestConfig,
  encodeUrlEncodedPairs,
  extractCookiePair,
  readStoredObjects,
  withCsrfHeader,
  withInertiaHeaders,
  withSqliteTestDb,
 )
import Haskavel.Views (hHxRedirect, hHxRequest)
import Http.Requests.StorePost (PostDto (..), ValidatedCreatePost (..))
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Models.Publishing (PostRecord (..))
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodGet,
  methodHead,
  methodPost,
  methodPut,
  status200,
  status303,
  status400,
  status401,
  status403,
  status404,
  status422,
  statusCode,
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
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

sendReq ::
  Wai.Application ->
  ByteString ->
  ByteString ->
  [Header] ->
  LazyByteString ->
  IO SResponse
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

buildMultipartBody :: ByteString -> [(ByteString, Maybe ByteString, ByteString)] -> LazyByteString
buildMultipartBody boundary parts =
  LBS.fromStrict $
    BS.concat
      [ "--"
          <> boundary
          <> "\r\nContent-Disposition: form-data; name=\""
          <> fieldName
          <> "\""
          <> maybe "" (\fn -> "; filename=\"" <> fn <> "\"\r\nContent-Type: text/plain") mFn
          <> "\r\n\r\n"
          <> content
          <> "\r\n"
      | (fieldName, mFn, content) <- parts
      ]
      <> "--"
      <> boundary
      <> "--\r\n"

seedAccount :: TestDbEnv -> Text -> Text -> Text -> IO (Entity AccountRecord, Principal)
seedAccount tenv emailTxt nameTxt roleTxt = do
  let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
  hashRes <- tenv.appEnv.passwordHasher.hashPassword "correct-horse-battery-staple"
  pwdHash <- either (fail . show) pure hashRes
  let acctRec =
        AccountRecord
          { accountRecordEmail = emailTxt
          , accountRecordDisplayName = nameTxt
          , accountRecordRoleTag = roleTxt
          , accountRecordPasswordHash = pwdHash
          , accountRecordEmailVerifiedAt = Just t0
          , accountRecordCreatedAt = t0
          , accountRecordUpdatedAt = t0
          }
  acctKey <- runAppM tenv.appEnv (transaction_ (runSql (insert acctRec)))
  pure (Entity acctKey acctRec, accountRecordToPrincipal acctKey acctRec Nothing)

seedDraftPost :: TestDbEnv -> Int64 -> Text -> Text -> Text -> IO PostId
seedDraftPost tenv authorId slugTxt titleTxt bodyTxt = do
  let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
      rec =
        PostRecord
          { postRecordAuthorId = toSqlKey authorId
          , postRecordSlug = slugTxt
          , postRecordTitle = titleTxt
          , postRecordSubtitle = Nothing
          , postRecordEditorId = Nothing
          , postRecordBody = bodyTxt
          , postRecordStatusTag = "Draft"
          , postRecordScheduledFor = Nothing
          , postRecordPublishedAt = Nothing
          , postRecordReviewerId = Nothing
          , postRecordEmbargoDate = Nothing
          , postRecordWordBudget = 1200
          , postRecordVersion = 1
          , postRecordUpdatedAt = t0
          }
  k <- runAppM tenv.appEnv (transaction_ (runSql (insert rec)))
  pure (PostId (fromSqlKey k))

countAuthSessions :: TestDbEnv -> IO Int64
countAuthSessions tenv = do
  rows <- runAppM tenv.appEnv (transaction_ (runSql (rawSql "SELECT COUNT(*) FROM auth_session" [])))
  pure $ case rows of
    [Single n] -> n
    _ -> 0

spec :: Spec
spec = describe "Feature.QualityRegressionSpec (SQLite)" $ do
  it "rotates session and emits Set-Cookie on POST /api/auth/login so GET /api/auth/me authenticates" $ do
    cfg <- defaultSqliteTestConfig
    withSqliteTestDb cfg $ \tenv -> do
      _ <- seedAccount tenv "api-login@example.test" "API User" "author"
      app <- mkStarterWaiApp tenv.appEnv

      -- Acquire guest session + CSRF cookie from /login
      rLoginPage <- sendReq app methodGet "/login" [] ""
      (guestCookie, guestXsrfVal) <-
        case extractCookiePair (simpleHeaders rLoginPage) of
          (Just c, Just x) -> pure (c, x)
          other -> fail ("Missing guest cookies from /login: " <> show other)

      rApiLogin <-
        sendReq
          app
          methodPost
          "/api/auth/login"
          (withCsrfHeader guestXsrfVal [(hCookie, guestCookie), (hContentType, "application/json")])
          ( encode
              ( object
                  [ "email" .= ("api-login@example.test" :: Text)
                  , "password" .= ("correct-horse-battery-staple" :: Text)
                  ]
              )
          )
      simpleStatus rApiLogin `shouldBe` status200
      authedCookie <-
        case extractCookiePair (simpleHeaders rApiLogin) of
          (Just c, Just _) -> pure c
          other ->
            fail
              ("Expected Set-Cookie haskavel_session and XSRF-TOKEN from POST /api/auth/login, got: " <> show other)
      authedCookie `shouldNotBe` guestCookie

      rMe <- sendReq app methodGet "/api/auth/me" [(hCookie, authedCookie)] ""
      simpleStatus rMe `shouldBe` status200

  it
    "renders Inertia Errors/Status on CSRF 419, unmatched browser 404/400, and avoids orphaned auth_session rows"
    $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        app <- mkStarterWaiApp tenv.appEnv

        -- Cookieless healthz HEAD, unmatched 404, bad capture 400, and unauthenticated API 401 create 0 sessions
        rHeadHealth <- sendReq app methodHead "/healthz" [] ""
        simpleStatus rHeadHealth `shouldBe` status200
        simpleBody rHeadHealth `shouldBe` LBS.empty

        rApiUnauth <- sendReq app methodGet "/api/auth/me" [] ""
        simpleStatus rApiUnauth `shouldBe` status401

        rUnmatched <- sendReq app methodGet "/does-not-exist" (withInertiaHeaders Nothing []) ""
        simpleStatus rUnmatched `shouldBe` status404
        lookup hXInertia (simpleHeaders rUnmatched) `shouldBe` Just "true"
        assertVaryContains "X-Inertia" rUnmatched
        assertVaryContains "Accept" rUnmatched
        _ <- assertInertiaComponent "Errors/Status" rUnmatched

        rBadCapture <- sendReq app methodGet "/posts/not-a-number/edit" (withInertiaHeaders Nothing []) ""
        simpleStatus rBadCapture `shouldBe` status400
        lookup hXInertia (simpleHeaders rBadCapture) `shouldBe` Just "true"
        _ <- assertInertiaComponent "Errors/Status" rBadCapture

        -- Inertia CSRF 419 from verifyBrowserCsrfMiddleware returns Errors/Status with X-Inertia: true
        r419 <-
          sendReq
            app
            methodPut
            "/posts/1"
            [(hXInertia, "true"), (hContentType, "application/json"), ("X-XSRF-TOKEN", "bad")]
            "{}"
        statusCode (simpleStatus r419) `shouldBe` 419
        lookup hXInertia (simpleHeaders r419) `shouldBe` Just "true"
        assertVaryContains "X-Inertia" r419
        assertVaryContains "Accept" r419
        _ <- assertInertiaComponent "Errors/Status" r419

        countAuthSessions tenv >>= (`shouldBe` 0)

  it
    "returns HX-Redirect for HTMX Access policy rejections, preserves flash on HEAD /html/posts, and renders reset token errors"
    $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        (_, authorPrincipal) <- seedAccount tenv "htmx-author@example.test" "HTMX Author" "author"
        (authedEnv, authCookie, authCsrf) <- actingAsPrincipal authorPrincipal tenv.appEnv
        app <- mkStarterWaiApp authedEnv

        -- Unauthenticated HTMX GET /html/posts returns 200 with HX-Redirect instead of 303
        rHtmxUnauth <- sendReq app methodGet "/html/posts" [(hHxRequest, "true")] ""
        simpleStatus rHtmxUnauth `shouldBe` status200
        lookup hHxRedirect (simpleHeaders rHtmxUnauth) `shouldBe` Just "/html/login"

        -- Create a post via HTML form to flash "Post created."
        rCreate <-
          sendReq
            app
            methodPost
            "/html/posts"
            [(hCookie, authCookie), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeUrlEncodedPairs
                [ ("_token", authCsrf)
                , ("title", "Flash Preservation Post")
                , ("wordBudget", "1000")
                , ("body", "Body content")
                ]
            )
        simpleStatus rCreate `shouldBe` status303
        loc <- maybe (fail "Missing Location") pure (lookup hLocation (simpleHeaders rCreate))

        -- HEAD on the edit page must not consume the one-shot flash message
        rHead <- sendReq app methodHead loc [(hCookie, authCookie)] ""
        simpleStatus rHead `shouldBe` status200
        simpleBody rHead `shouldBe` LBS.empty

        rGet <- sendReq app methodGet loc [(hCookie, authCookie)] ""
        simpleStatus rGet `shouldBe` status200
        TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rGet))
          `shouldSatisfy` T.isInfixOf "Post created."

        -- Reset password HTML form with blank token renders #auth-reset-token-error on HTMX 422
        rForgotPage <- sendReq app methodGet "/html/login" [] ""
        (guestCookie, guestXsrfVal) <-
          case extractCookiePair (simpleHeaders rForgotPage) of
            (Just c, Just x) -> pure (c, x)
            other -> fail ("Missing guest cookies from /html/login: " <> show other)
        let guestCsrf = TE.decodeUtf8Lenient guestXsrfVal
        rResetErr <-
          sendReq
            app
            methodPost
            "/html/reset-password"
            [ (hCookie, guestCookie)
            , (hHxRequest, "true")
            , (hContentType, "application/x-www-form-urlencoded")
            ]
            ( encodeUrlEncodedPairs
                [ ("_token", guestCsrf)
                , ("token", "")
                , ("password", "valid-password-1234")
                , ("passwordConfirmation", "valid-password-1234")
                ]
            )
        simpleStatus rResetErr `shouldBe` status422
        TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rResetErr))
          `shouldSatisfy` T.isInfixOf "auth-reset-token-error"

  it
    "handles publish domain errors with 303/HX-Redirect, accepts multipart _token CSRF, preserves HTMX edit attachments, generates unique slugs, and deletes attachments on post delete"
    $ do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \tenv -> do
        (Entity editorKey _, editorPrincipal) <-
          seedAccount tenv "editor-reg@example.test" "Editor" "editor"
        let editorId = fromSqlKey editorKey

        -- Auto-generated slugs do not collide with pre-existing <slug>-1 or across repeated creates
        _ <- seedDraftPost tenv editorId "hello-world-1" "Hello World" "Seeded"
        validTitle <- either (fail . show) pure (mkPostTitle "Hello World")
        validBudget <- either (fail . show) pure (mkWordBudget 1200)
        let validInput =
              ValidatedCreatePost
                { validTitle = validTitle
                , validSubtitle = Nothing
                , validEmbargoDate = Nothing
                , validWordBudget = validBudget
                , validBody = ""
                }
        c1 <- runAppM tenv.appEnv (createPostAction editorPrincipal validInput)
        c2 <- runAppM tenv.appEnv (createPostAction editorPrincipal validInput)
        (p1, p2) <-
          case (c1, c2) of
            (Right a, Right b) -> pure (a, b)
            other -> fail ("Expected two created posts, got: " <> show other)
        p1.slug `shouldNotBe` p2.slug
        p1.slug `shouldNotBe` "hello-world-1"

        (authedEnv, authCookie, authCsrf) <- actingAsPrincipal editorPrincipal tenv.appEnv
        app <- mkStarterWaiApp authedEnv
        let pidTxt = T.pack (show p1.id.unPostId)
            pidBs = TE.encodeUtf8 pidTxt

        -- Publishing empty-body post on Inertia redirects 303 with flash error (never leaks raw 422 JSON)
        rPubInertia <-
          sendReq
            app
            methodPost
            ("/posts/" <> pidBs <> "/publish")
            ( withCsrfHeader
                (TE.encodeUtf8 authCsrf)
                [(hCookie, authCookie), (hXInertia, "true"), (hContentType, "application/json")]
            )
            "{}"
        assertInertiaRedirect ("/posts/" <> pidTxt <> "/edit") rPubInertia

        -- Publishing empty-body post on HTMX returns 200 HX-Redirect (never throws JSON)
        rPubHtmx <-
          sendReq
            app
            methodPost
            ("/html/posts/" <> pidBs <> "/publish")
            (withCsrfHeader (TE.encodeUtf8 authCsrf) [(hCookie, authCookie), (hHxRequest, "true")])
            ""
        simpleStatus rPubHtmx `shouldBe` status200
        lookup hHxRedirect (simpleHeaders rPubHtmx) `shouldBe` Just ("/html/posts/" <> pidBs <> "/edit")

        -- Multipart upload on Inertia route authenticated solely with _token (no CSRF header) succeeds
        let boundary = "----RegBoundary77"
            mpBody =
              buildMultipartBody
                boundary
                [ ("_token", Nothing, TE.encodeUtf8 authCsrf)
                , ("attachment", Just "notes.txt", "attachment payload")
                ]
        rUpload <-
          sendReq
            app
            methodPost
            ("/posts/" <> pidBs <> "/attachments")
            [(hCookie, authCookie), (hContentType, "multipart/form-data; boundary=" <> boundary)]
            mpBody
        simpleStatus rUpload `shouldBe` status303
        storedBefore <- readStoredObjects tenv.testHandles.inMemoryStorage
        Map.size storedBefore `shouldBe` 1

        -- HTMX edit validation error targets #post-edit-wrapper and preserves existing attachments
        rEditErr <-
          sendReq
            app
            methodPost
            ("/html/posts/" <> pidBs)
            [ (hCookie, authCookie)
            , (hHxRequest, "true")
            , (hContentType, "application/x-www-form-urlencoded")
            ]
            ( encodeUrlEncodedPairs
                [ ("_token", authCsrf)
                , ("_method", "PUT")
                , ("expected_version", "1")
                , ("slug", p1.slug)
                , ("title", "   ")
                , ("wordBudget", "1200")
                , ("body", "")
                ]
            )
        simpleStatus rEditErr `shouldBe` status422
        let editErrHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rEditErr))
        editErrHtml `shouldSatisfy` T.isInfixOf "hx-target=\"#post-edit-wrapper\""
        editErrHtml `shouldSatisfy` T.isInfixOf "notes.txt"

        -- Unauthorized non-owner sending invalid HTMX edit receives 403 without leaking post or attachment data
        (_, outsiderPrincipal) <-
          seedAccount tenv "outsider-reg@example.test" "Outsider" "author"
        (outsiderEnv, outsiderCookie, outsiderCsrf) <- actingAsPrincipal outsiderPrincipal tenv.appEnv
        outsiderApp <- mkStarterWaiApp outsiderEnv
        rUnauthEdit <-
          sendReq
            outsiderApp
            methodPost
            ("/html/posts/" <> pidBs)
            [ (hCookie, outsiderCookie)
            , (hHxRequest, "true")
            , (hContentType, "application/x-www-form-urlencoded")
            ]
            ( encodeUrlEncodedPairs
                [ ("_token", outsiderCsrf)
                , ("_method", "PUT")
                , ("expected_version", "1")
                , ("slug", "bad")
                , ("title", "   ")
                , ("wordBudget", "1200")
                , ("body", "")
                ]
            )
        simpleStatus rUnauthEdit `shouldBe` status403
        let unauthHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rUnauthEdit))
        unauthHtml `shouldSatisfy` (not . T.isInfixOf "notes.txt")
        unauthHtml `shouldSatisfy` (not . T.isInfixOf p1.slug)

        -- Deleting the post cleans up its uploaded attachment object from storage
        delRes <- runAppM authedEnv (deletePostAction editorPrincipal p1.id)
        case delRes of
          Right () -> pure ()
          Left err -> expectationFailure ("Expected deletePostAction to succeed, got: " <> show err)
        storedAfter <- readStoredObjects tenv.testHandles.inMemoryStorage
        Map.size storedAfter `shouldBe` 0
