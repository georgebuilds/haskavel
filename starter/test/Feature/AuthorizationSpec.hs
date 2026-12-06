module Feature.AuthorizationSpec (spec) where

import Application (mkStarterWaiApp)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Haskavel.Auth.Policy (assertAllRoutesDeclareAccess)
import Haskavel.Inertia (hXInertia)
import Haskavel.Routing (RouteMeta (..), renderRouteJson, renderRouteTable)
import Haskavel.Test (
  actingAsPrincipal,
  assertHtmlContains,
  assertInertiaComponent,
  assertInertiaRedirect,
  assertVaryContains,
  encodeUrlEncodedPairs,
  extractCookiePair,
  mkTestAppEnv,
  testAuthorPrincipal,
  testEditorPrincipal,
  testOtherAuthorPrincipal,
  testUnverifiedPrincipal,
  withCsrfHeader,
 )
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodGet,
  methodPatch,
  methodPost,
  methodPut,
  status200,
  status303,
  status401,
  status403,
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
import Routes.Api (apiRouteInventory, _verifyApiRoutesAccess)
import Routes.Web (webRouteInventory, _verifyWebRoutesAccess)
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

initGuestCookies :: Wai.Application -> IO (ByteString, ByteString)
initGuestCookies app = do
  r <- sendReq app methodGet "/login" [] ""
  case extractCookiePair (simpleHeaders r) of
    (Just c, Just x) -> pure (c, x)
    _ -> fail "Expected guest session cookie and XSRF token from /login"

spec :: Spec
spec = describe "Feature.AuthorizationSpec (P-01, P-02, R-04, R-05)" $ do
  it "P-01: denies unauthenticated browser routes with 303 -> /login and API routes with 401 JSON" $ do
    (env, _) <- mkTestAppEnv
    app <- mkStarterWaiApp env
    (guestC, guestX) <- initGuestCookies app

    -- Anonymous GET /posts/create -> 303 /login
    rCreate <- sendReq app methodGet "/posts/create" [] ""
    assertInertiaRedirect "/login" rCreate

    -- Anonymous PUT /posts/9007199254740993 (with valid guest CSRF) -> 303 /login before handler executes
    rPut <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        (withCsrfHeader guestX [(hCookie, guestC), (hXInertia, "true"), (hContentType, "application/json")])
        "{}"
    assertInertiaRedirect "/login" rPut

    -- Anonymous PATCH /api/posts/9007199254740993 (with valid guest CSRF) -> 401 JSON without Location
    rApiPatch <-
      sendReq
        app
        methodPatch
        "/api/posts/9007199254740993"
        (withCsrfHeader guestX [(hCookie, guestC), (hContentType, "application/json")])
        "{}"
    simpleStatus rApiPatch `shouldBe` status401
    lookup hLocation (simpleHeaders rApiPatch) `shouldBe` Nothing

    -- Anonymous POST /api/posts/9007199254740993/publish -> 401 JSON
    rApiPub <-
      sendReq
        app
        methodPost
        "/api/posts/9007199254740993/publish"
        (withCsrfHeader guestX [(hCookie, guestC)])
        ""
    simpleStatus rApiPub `shouldBe` status401

  it
    "P-02: enforces guest-only, verified-email, and editor-role route policies across Inertia, HTML, and API"
    $ do
      (baseEnv, _) <- mkTestAppEnv
      (env1, authorCookie, authorCsrf) <- actingAsPrincipal testAuthorPrincipal baseEnv
      (env2, unverifiedCookie, unverifiedCsrf) <- actingAsPrincipal testUnverifiedPrincipal env1
      (env3, editorCookie, editorCsrf) <- actingAsPrincipal testEditorPrincipal env2
      (env4, otherAuthorCookie, otherAuthorCsrf) <- actingAsPrincipal testOtherAuthorPrincipal env3
      app <- mkStarterWaiApp env4

      -- Signed-in user hitting GET /login -> 303 /posts
      rGuestLogin <- sendReq app methodGet "/login" [(hCookie, authorCookie)] ""
      assertInertiaRedirect "/posts" rGuestLogin

      -- Signed-in user hitting GET /html/login -> 303 /html/posts
      rGuestHtmlLogin <- sendReq app methodGet "/html/login" [(hCookie, authorCookie)] ""
      simpleStatus rGuestHtmlLogin `shouldBe` status303
      lookup hLocation (simpleHeaders rGuestHtmlLogin) `shouldBe` Just "/html/posts"

      -- Unverified user hitting GET /posts/create -> 303 /verify-email
      rUnverWeb <- sendReq app methodGet "/posts/create" [(hCookie, unverifiedCookie)] ""
      assertInertiaRedirect "/verify-email" rUnverWeb

      -- Unverified user hitting PATCH /api/posts/9007199254740993 -> 403 JSON (no redirect)
      rUnverApi <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          ( withCsrfHeader
              (TE.encodeUtf8 unverifiedCsrf)
              [(hCookie, unverifiedCookie), (hContentType, "application/json")]
          )
          "{}"
      simpleStatus rUnverApi `shouldBe` status403
      lookup hLocation (simpleHeaders rUnverApi) `shouldBe` Nothing

      -- Author hitting POST /posts/:id/publish (RoleAccess "editor") -> 403 Inertia Errors/Status (JSON & HTML)
      rAuthorPubJson <-
        sendReq
          app
          methodPost
          "/posts/9007199254740993/publish"
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [(hCookie, authorCookie), (hXInertia, "true"), (hContentType, "application/json")]
          )
          "{}"
      simpleStatus rAuthorPubJson `shouldBe` status403
      assertVaryContains "X-Inertia" rAuthorPubJson
      assertVaryContains "Accept" rAuthorPubJson
      _ <- assertInertiaComponent "Errors/Status" rAuthorPubJson

      rAuthorPubHtml <-
        sendReq
          app
          methodPost
          "/html/posts/9007199254740993/publish"
          [(hCookie, authorCookie), (hContentType, "application/x-www-form-urlencoded")]
          (encodeUrlEncodedPairs [("_token", authorCsrf)])
      simpleStatus rAuthorPubHtml `shouldBe` status403
      assertHtmlContains "403 Forbidden" rAuthorPubHtml

      -- Author hitting POST /api/posts/:id/publish -> 403 JSON
      rAuthorPubApi <-
        sendReq
          app
          methodPost
          "/api/posts/9007199254740993/publish"
          (withCsrfHeader (TE.encodeUtf8 authorCsrf) [(hCookie, authorCookie)])
          ""
      simpleStatus rAuthorPubApi `shouldBe` status403

      -- Other author cannot edit post owned by author 42 -> 403 JSON on API PATCH
      rOtherPatch <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          ( withCsrfHeader
              (TE.encodeUtf8 otherAuthorCsrf)
              [(hCookie, otherAuthorCookie), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "slug" .= ("haskavel-starter-post" :: Text)
                , "title" .= ("Hijacked Title" :: Text)
                , "status" .= object ["tag" .= ("Draft" :: Text)]
                , "wordBudget" .= ("1500" :: Text)
                , "expectedVersion" .= ("1" :: Text)
                ]
          )
      simpleStatus rOtherPatch `shouldBe` status403

      -- H-01: Author editing own draft via PUT /posts/:id and PATCH /api/posts/:id cannot self-publish or alter status
      rAuthorSelfPubPut <-
        sendReq
          app
          methodPut
          "/posts/9007199254740993"
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [(hCookie, authorCookie), (hXInertia, "true"), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "slug" .= ("haskavel-starter-post" :: Text)
                , "title" .= ("Author Content Edit" :: Text)
                , "status"
                    .= object
                      [ "tag" .= ("Published" :: Text)
                      , "publishedAt" .= ("2020-01-01T00:00:00Z" :: Text)
                      , "reviewerId" .= ("1" :: Text)
                      ]
                , "wordBudget" .= ("1500" :: Text)
                , "expectedVersion" .= ("1" :: Text)
                ]
          )
      simpleStatus rAuthorSelfPubPut `shouldBe` status303

      rAuthorSelfPubApi <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          ( withCsrfHeader
              (TE.encodeUtf8 authorCsrf)
              [(hCookie, authorCookie), (hContentType, "application/json")]
          )
          ( encode $
              object
                [ "slug" .= ("haskavel-starter-post" :: Text)
                , "title" .= ("Author API Edit" :: Text)
                , "status"
                    .= object
                      [ "tag" .= ("Published" :: Text)
                      , "publishedAt" .= ("2020-01-01T00:00:00Z" :: Text)
                      , "reviewerId" .= ("1" :: Text)
                      ]
                , "wordBudget" .= ("1500" :: Text)
                , "expectedVersion" .= ("2" :: Text)
                ]
          )
      simpleStatus rAuthorSelfPubApi `shouldBe` status200
      case eitherDecode @Value (simpleBody rAuthorSelfPubApi) of
        Right (Object postObj) ->
          KM.lookup "status" postObj `shouldBe` Just (object ["tag" .= ("Draft" :: Text)])
        other -> expectationFailure ("Expected PostDto JSON with Draft status, got: " <> show other)

      -- H-05: Other author cannot see author 42's unpublished draft on GET /posts, GET /html/posts, or ?search=
      rOtherIndex <-
        sendReq
          app
          methodGet
          "/posts?search=Author"
          [(hCookie, otherAuthorCookie), (hXInertia, "true")]
          ""
      simpleStatus rOtherIndex `shouldBe` status200
      TE.decodeUtf8Lenient (Wai.responseLBS status200 [] (simpleBody rOtherIndex) `seq` "") `shouldBe` ""
      let otherIdxTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rOtherIndex))
      otherIdxTxt `shouldSatisfy` (not . T.isInfixOf "Author API Edit")

      rOtherHtml <-
        sendReq
          app
          methodGet
          "/html/posts?search=Author"
          [(hCookie, otherAuthorCookie)]
          ""
      simpleStatus rOtherHtml `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rOtherHtml))
        `shouldSatisfy` (not . T.isInfixOf "Author API Edit")

      -- Owner author and editor CAN see the unpublished draft
      rOwnerIndex <-
        sendReq
          app
          methodGet
          "/posts"
          [(hCookie, authorCookie), (hXInertia, "true")]
          ""
      simpleStatus rOwnerIndex `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rOwnerIndex))
        `shouldSatisfy` T.isInfixOf "Author API Edit"

      rEditorIndex <-
        sendReq
          app
          methodGet
          "/posts"
          [(hCookie, editorCookie), (hXInertia, "true")]
          ""
      simpleStatus rEditorIndex `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rEditorIndex))
        `shouldSatisfy` T.isInfixOf "Author API Edit"

      -- Editor hitting POST /api/posts/:id/publish -> 200 JSON Published
      rEditorPubApi <-
        sendReq
          app
          methodPost
          "/api/posts/9007199254740993/publish"
          (withCsrfHeader (TE.encodeUtf8 editorCsrf) [(hCookie, editorCookie)])
          ""
      simpleStatus rEditorPubApi `shouldBe` status200

      -- After publishing, other author CAN see the published post on GET /posts
      rOtherAfterPub <-
        sendReq
          app
          methodGet
          "/posts"
          [(hCookie, otherAuthorCookie), (hXInertia, "true")]
          ""
      simpleStatus rOtherAfterPub `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rOtherAfterPub))
        `shouldSatisfy` T.isInfixOf "Author API Edit"

      -- N-05: Unverified user posting to attachment upload/delete is redirected to /verify-email (VerifiedAccess)
      rUnverAtt <-
        sendReq
          app
          methodPost
          "/posts/9007199254740993/attachments"
          (withCsrfHeader (TE.encodeUtf8 unverifiedCsrf) [(hCookie, unverifiedCookie)])
          ""
      simpleStatus rUnverAtt `shouldBe` status303
      lookup hLocation (simpleHeaders rUnverAtt) `shouldBe` Just "/verify-email"

  it
    "R-04 & R-05: verifies assertAllRoutesDeclareAccess, route:list ACCESS column, and route:list --json access field"
    $ do
      _verifyWebRoutesAccess `shouldBe` ()
      _verifyApiRoutesAccess `shouldBe` ()
      let allRoutes = webRouteInventory <> apiRouteInventory
      assertAllRoutesDeclareAccess allRoutes `shouldBe` Right ()

      -- Undeclared route rejected cleanly
      let broken = RouteMeta "GET" [Left "leak"] [] ["leak"] "api:json" "undeclared" Nothing Nothing Nothing
      assertAllRoutesDeclareAccess (broken : allRoutes)
        `shouldSatisfy` either (any (T.isInfixOf "does not declare an Access policy")) (const False)

      -- Table output includes ACCESS column and expected tags
      let tableTxt = renderRouteTable allRoutes
      tableTxt `shouldSatisfy` T.isInfixOf "ACCESS"
      tableTxt `shouldSatisfy` T.isInfixOf "guest"
      tableTxt `shouldSatisfy` T.isInfixOf "verified"
      tableTxt `shouldSatisfy` T.isInfixOf "role:editor"

      -- JSON output emits non-empty "access" on every route
      case eitherDecode @Value (renderRouteJson allRoutes) of
        Right (Object rootObj) ->
          case KM.lookup "routes" rootObj of
            Just (Array arr) -> do
              V.length arr `shouldBe` length allRoutes
              let hasValidAccess (Object o) =
                    case KM.lookup "access" o of
                      Just (String acc) -> not (T.null acc) && acc /= "undeclared"
                      _ -> False
                  hasValidAccess _ = False
              V.all hasValidAccess arr `shouldBe` True
            other -> expectationFailure ("Expected routes array, got: " <> show other)
        other -> expectationFailure ("Expected route JSON object, got: " <> show other)
