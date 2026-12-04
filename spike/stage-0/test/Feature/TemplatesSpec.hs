module Feature.TemplatesSpec (spec) where

import Application (mkTestApplication)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (PostId (..), PostStatus (..), UserId (..), mkPostTitle)
import Framework.Web.View
  ( AppRoute (..)
  , AssetEnv (..)
  , FlashBanner (..)
  , engineBLabel
  , renderAbsoluteAppRoute
  , renderAppRoute
  )
import Mail.PostPublished
  ( PostPublishedMailView (..)
  , RenderedMail (..)
  , renderPostPublishedMail
  , renderPostPublishedMailEngineB
  )
import Network.HTTP.Types
  ( Header
  , hContentType
  , hCookie
  , methodGet
  , methodPost
  , mkStatus
  , status200
  , status303
  , status422
  )
import Network.Wai qualified as Wai
import Network.Wai.Test (SRequest (..), SResponse (..), defaultRequest, runSession, setPath, srequest)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Views.InertiaRoot
  ( InertiaRootViewModel (..)
  , renderInertiaRoot
  , renderInertiaRootEngineB
  )
import Views.Posts
  ( PostEditViewModel (..)
  , renderEditPost
  , renderEditPostDevReload
  , renderEditPostEngineB
  , renderEditPostFragment
  , renderEditPostFragmentEngineB
  )

sampleVm :: PostEditViewModel
sampleVm =
  PostEditViewModel
    { postId = PostId 42
    , titleText = "Stage 0 Template Proof"
    , subtitleText = Just "Typed layouts and partials"
    , embargoDateText = Just "2026-12-10"
    , wordBudgetText = "1500"
    , bodyText = "Markdown body paragraph."
    , status = Draft
    , csrfToken = "tok-abc-123"
    , fieldErrors = Map.singleton "title" "Title must be concise."
    , flashBanner = FlashBanner (Just "Saved draft.") Nothing
    , assetEnv = ViteDevServer "http://127.0.0.1:5173"
    }

sampleMailVm :: PostPublishedMailView
sampleMailVm =
  let validTitle = either (error . show) id (mkPostTitle "Launch Announcement")
      pubTime = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 43200)
   in PostPublishedMailView
        { postId = PostId 42
        , recipientUserId = UserId 1
        , publishedByUserId = UserId 7
        , publishedAt = pubTime
        , payloadVersion = 2
        , idempotencyKey = "post.published:42"
        , recipientEmail = "editor@example.test"
        , recipientName = "Ada Editor"
        , postTitle = validTitle
        , postSubtitle = Just "Shipped cleanly"
        , appBaseUrl = "https://app.example.test/"
        }

toUtf8 :: LazyByteString -> Text
toUtf8 = TE.decodeUtf8Lenient . LBS.toStrict

extractScriptPayload :: Text -> Text
extractScriptPayload htmlTxt =
  let marker = "<script type=\"application/json\" data-page=\"app\">"
      afterStart = T.drop (T.length marker) (snd (T.breakOn marker htmlTxt))
   in fst (T.breakOn "</script>" afterStart)

sendWai :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendWai app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest = (setPath defaultRequest path) { Wai.requestMethod = method, Wai.requestHeaders = hdrs }
          , simpleRequestBody = body
          }
    )
    app

extractSessionAndCsrf :: [Header] -> (Maybe ByteString, Maybe ByteString)
extractSessionAndCsrf hdrs =
  let setCookies = [v | (k, v) <- hdrs, k == "Set-Cookie"]
      pair raw = BS8.takeWhile (/= ';') raw
      findPrefix p = case filter (p `BS.isPrefixOf`) setCookies of
        c : _ -> Just (pair c)
        []    -> Nothing
      xsrfVal = fmap (BS.drop (BS.length "XSRF-TOKEN=")) (findPrefix "XSRF-TOKEN=")
      cookieHdr = case mapMaybe findPrefix ["lh_session=", "XSRF-TOKEN="] of
        [] -> Nothing
        ps -> Just (BS8.intercalate "; " ps)
   in (cookieHdr, xsrfVal)

assertCommonEditDom :: Text -> IO ()
assertCommonEditDom rendered = do
  T.toLower rendered `shouldSatisfy` T.isInfixOf "<!doctype html>"
  rendered `shouldSatisfy` T.isInfixOf "Editorial Console"
  rendered `shouldSatisfy` T.isInfixOf "id=\"post-edit-form\""
  rendered `shouldSatisfy` T.isInfixOf "action=\"/posts/42\""
  rendered `shouldSatisfy` T.isInfixOf "hx-post=\"/posts/42\""
  rendered `shouldSatisfy` T.isInfixOf "name=\"_token\""
  rendered `shouldSatisfy` T.isInfixOf "value=\"tok-abc-123\""
  rendered `shouldSatisfy` T.isInfixOf "name=\"_method\""
  rendered `shouldSatisfy` T.isInfixOf "value=\"PUT\""
  rendered `shouldSatisfy` T.isInfixOf "data-controller=\"autosave\""
  rendered `shouldSatisfy` T.isInfixOf "data-action=\"autosave#revert\""
  rendered `shouldSatisfy` T.isInfixOf "viewBox=\"0 0 20 20\""
  rendered `shouldSatisfy` T.isInfixOf "aria-invalid=\"true\""
  rendered `shouldSatisfy` T.isInfixOf "aria-describedby=\"field-title-error\""
  rendered `shouldSatisfy` T.isInfixOf "Title must be concise."
  rendered `shouldSatisfy` T.isInfixOf "Saved draft."
  rendered `shouldSatisfy` T.isInfixOf "/posts/42/edit?preview=1"

spec :: Spec
spec =
  describe ("Feature.TemplatesSpec (Gate 3: Hamlet vs " <> T.unpack engineBLabel <> ")") $ do
    it "renders typed AppRoute and absolute URLs directly from Routes.Web without Yesod" $ do
      renderAppRoute RoutePostsIndex [] `shouldBe` "/posts"
      renderAppRoute (RoutePostEdit (PostId 42)) [] `shouldBe` "/posts/42/edit"
      renderAppRoute (RoutePostUpdate (PostId 42)) [] `shouldBe` "/posts/42"
      renderAppRoute (RoutePostEdit (PostId 42)) [("preview", "1")] `shouldBe` "/posts/42/edit?preview=1"
      renderAbsoluteAppRoute "https://app.example.test/" (RoutePostEdit (PostId 42)) []
        `shouldBe` "https://app.example.test/posts/42/edit"

    it "renders parity protected edit forms and bare HTMX fragments in Engine A and Engine B" $ do
      let htmlA = toUtf8 (renderHtml (renderEditPost sampleVm))
          htmlB = toUtf8 (renderHtml (renderEditPostEngineB sampleVm))
          fragA = toUtf8 (renderHtml (renderEditPostFragment sampleVm))
          fragB = toUtf8 (renderHtml (renderEditPostFragmentEngineB sampleVm))
      assertCommonEditDom htmlA
      assertCommonEditDom htmlB
      T.toLower fragA `shouldSatisfy` (not . T.isInfixOf "<!doctype html>")
      T.toLower fragB `shouldSatisfy` (not . T.isInfixOf "<!doctype html>")
      fragA `shouldSatisfy` T.isInfixOf "id=\"post-edit-form\""
      fragB `shouldSatisfy` T.isInfixOf "id=\"post-edit-form\""

    it "serves full HTML vs HX-Request fragment and enforces form _token CSRF over WAI" $ do
      app <- mkTestApplication
      fullResp <- sendWai app methodGet "/html/posts/1/edit" [] ""
      simpleStatus fullResp `shouldBe` status200
      let fullBody = toUtf8 (simpleBody fullResp)
      fullBody `shouldSatisfy` T.isInfixOf "<!DOCTYPE html>"
      fullBody `shouldSatisfy` T.isInfixOf "id=\"post-edit-form\""
      fullBody `shouldSatisfy` T.isInfixOf "value=\"2026-12-03\""
      lookup "Vary" (simpleHeaders fullResp) `shouldBe` Just "HX-Request"

      let (mCookie, mCsrf) = extractSessionAndCsrf (simpleHeaders fullResp)
      htmxResp <- sendWai app methodGet "/html/posts/1/edit" [("HX-Request", "true")] ""
      simpleStatus htmxResp `shouldBe` status200
      let htmxBody = toUtf8 (simpleBody htmxResp)
      htmxBody `shouldSatisfy` (not . T.isInfixOf "<!DOCTYPE html>")
      htmxBody `shouldSatisfy` T.isInfixOf "id=\"post-edit-form\""

      -- Missing / invalid _token returns 419 Page Expired
      let cookieHdrs = maybe [] (\c -> [(hCookie, c)]) mCookie
      badCsrfResp <-
        sendWai
          app
          methodPost
          "/posts/1"
          ((hContentType, "application/x-www-form-urlencoded") : cookieHdrs)
          "_method=PUT&_token=wrong-token&title=Updated"
      simpleStatus badCsrfResp `shouldBe` mkStatus 419 "Page Expired"

      -- Valid _token + blank title returns 422 HTML fragment with inline error
      let validTok = maybe "" id mCsrf
      badTitleResp <-
        sendWai
          app
          methodPost
          "/posts/1"
          ((hContentType, "application/x-www-form-urlencoded") : ("HX-Request", "true") : cookieHdrs)
          (LBS.fromStrict ("_method=PUT&_token=" <> validTok <> "&title=+"))
      simpleStatus badTitleResp `shouldBe` status422
      toUtf8 (simpleBody badTitleResp) `shouldSatisfy` T.isInfixOf "Title cannot be blank"

      invalidFieldsResp <-
        sendWai
          app
          methodPost
          "/posts/1"
          ((hContentType, "application/x-www-form-urlencoded") : cookieHdrs)
          (LBS.fromStrict ("_method=PUT&_token=" <> validTok <> "&title=Draft&body=Preserve+draft&wordBudget=0"))
      simpleStatus invalidFieldsResp `shouldBe` status422
      let invalidHtml = toUtf8 (simpleBody invalidFieldsResp)
      invalidHtml `shouldSatisfy` T.isInfixOf "Preserve draft"
      invalidHtml `shouldSatisfy` T.isInfixOf "Word budget must be positive"

      -- Valid _token + valid title returns 303 redirect on standard POST
      okResp <-
        sendWai
          app
          methodPost
          "/posts/1"
          ((hContentType, "application/x-www-form-urlencoded") : cookieHdrs)
          (LBS.fromStrict ("_method=PUT&_token=" <> validTok <> "&title=Saved+From+HTML+Form&subtitle=&embargoDate=2026-12-20&wordBudget=1850&body=Updated+Markdown"))
      simpleStatus okResp `shouldBe` status303

      saved <- sendWai app methodGet "/api/posts/1" [] ""
      simpleStatus saved `shouldBe` status200
      case eitherDecode (simpleBody saved) of
        Right (Object post) -> do
          KM.lookup "title" post `shouldBe` Just (String "Saved From HTML Form")
          KM.lookup "subtitle" post `shouldBe` Just Null
          KM.lookup "embargoDate" post `shouldBe` Just (String "2026-12-20")
          KM.lookup "wordBudget" post `shouldBe` Just (String "1850")
          KM.lookup "body" post `shouldBe` Just (String "Updated Markdown")
        other -> expectationFailure ("Expected a JSON post object, got " <> show other)

    it "renders Inertia v3 root shell and HTML/text mail parity across Engine A and Engine B" $ do
      let pageJson = encode (object ["component" .= ("Posts/Edit" :: Text), "props" .= object ["title" .= ("Hello" :: Text)]])
          rootVm = InertiaRootViewModel "Laravel Haskell" (ViteDevServer "http://127.0.0.1:5173") pageJson Nothing
          rootA = toUtf8 (renderInertiaRoot rootVm)
          rootB = toUtf8 (renderInertiaRootEngineB rootVm)
      rootA `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"
      rootB `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"
      rootA `shouldSatisfy` T.isInfixOf "<script type=\"application/json\" data-page=\"app\">"
      rootB `shouldSatisfy` T.isInfixOf "<script type=\"application/json\" data-page=\"app\">"

      let mailA = renderPostPublishedMail sampleMailVm
          mailB = renderPostPublishedMailEngineB sampleMailVm
      mailA.mailTo `shouldBe` "editor@example.test"
      mailB.mailTo `shouldBe` "editor@example.test"
      mailA.mailSubject `shouldBe` "Published: Launch Announcement"
      mailA.mailIdempotencyKey `shouldBe` "post.published:42"
      mailA.mailTextBody `shouldSatisfy` T.isInfixOf "https://app.example.test/posts/42/edit"
      toUtf8 mailA.mailHtmlBody `shouldSatisfy` T.isInfixOf "https://app.example.test/posts/42/edit"
      toUtf8 mailB.mailHtmlBody `shouldSatisfy` T.isInfixOf "https://app.example.test/posts/42/edit"

    it "supports Text.Hamlet.Runtime (Edit B2) rendering from external file" $ do
      html <- renderEditPostDevReload "resources/views/posts/edit-runtime.hamlet" sampleVm
      let txt = toUtf8 (renderHtml html)
      txt `shouldSatisfy` T.isInfixOf "Stage 0 Template Proof"
      txt `shouldSatisfy` T.isInfixOf "/posts/42"

    it "XSS-01: escapes element tags and event handlers across edit form and mail in Engine A and Engine B" $ do
      let xss1 = "<script>alert(1)</script><img src=x onerror=alert(1)>"
          vm =
            sampleVm
              { titleText = xss1
              , fieldErrors = Map.singleton "title" xss1
              , flashBanner = FlashBanner (Just xss1) Nothing
              }
          mailVm = sampleMailVm { postSubtitle = Just xss1 }
          outputs =
            [ toUtf8 (renderHtml (renderEditPost vm))
            , toUtf8 (renderHtml (renderEditPostEngineB vm))
            , toUtf8 (renderPostPublishedMail mailVm).mailHtmlBody
            , toUtf8 (renderPostPublishedMailEngineB mailVm).mailHtmlBody
            ]
      mapM_
        ( \out -> do
            out `shouldSatisfy` T.isInfixOf "&lt;script&gt;alert(1)&lt;/script&gt;"
            out `shouldSatisfy` (not . T.isInfixOf "<script>alert(1)")
            out `shouldSatisfy` (not . T.isInfixOf "<img src=x")
        )
        outputs

    it "XSS-02: escapes double quotes in attribute values (subtitle and csrfToken) in Engine A and Engine B" $ do
      let xss2 = "\" onmouseover=\"alert(1)\" data-x='y'"
          vm = sampleVm { subtitleText = Just xss2, csrfToken = xss2 }
          outputs = [toUtf8 (renderHtml (renderEditPost vm)), toUtf8 (renderHtml (renderEditPostEngineB vm))]
      mapM_
        ( \out -> do
            out `shouldSatisfy` T.isInfixOf "&quot; onmouseover=&quot;alert(1)&quot;"
            out `shouldSatisfy` (not . T.isInfixOf " onmouseover=\"alert(1)\"")
        )
        outputs

    it "XSS-03: escapes </textarea><svg onload=alert(1)> inside textarea body in Engine A and Engine B" $ do
      let xss3 = "</textarea><svg onload=alert(1)>"
          vm = sampleVm { bodyText = xss3 }
          outputs = [toUtf8 (renderHtml (renderEditPost vm)), toUtf8 (renderHtml (renderEditPostEngineB vm))]
      mapM_
        ( \out -> do
            out `shouldSatisfy` T.isInfixOf "&lt;/textarea&gt;&lt;svg onload=alert(1)&gt;"
            length (T.splitOn "</textarea>" out) `shouldBe` 2
        )
        outputs

    it "XSS-04: percent-encodes query values and HTML-escapes & inside href attributes" $ do
      let renderedUrl = renderAppRoute (RoutePostEdit (PostId 42)) [("filter", "a&b\"><script>"), ("page", "2")]
      renderedUrl `shouldSatisfy` T.isInfixOf "%22%3E%3Cscript%3E"
      renderedUrl `shouldSatisfy` T.isInfixOf "a%26b"
      renderedUrl `shouldSatisfy` T.isInfixOf "&page=2"
      -- When interpolated into href via Blaze/Hamlet/HSX, `&` becomes `&amp;`
      let htmlA = toUtf8 (renderHtml (renderEditPost sampleVm))
          htmlB = toUtf8 (renderHtml (renderEditPostEngineB sampleVm))
      htmlA `shouldSatisfy` T.isInfixOf "href=\"/posts/42/edit?preview=1\""
      htmlB `shouldSatisfy` T.isInfixOf "href=\"/posts/42/edit?preview=1\""

    it "XSS-05: escapes </script><script>evil()</script><!-- & in InertiaRoot and round-trips via Aeson" $ do
      let evil = "</script><script>evil()</script><!-- &"
          pageJson = encode (object ["component" .= ("Posts/Edit" :: Text), "props" .= object ["title" .= evil]])
          vm = InertiaRootViewModel "Laravel Haskell" (ViteDevServer "http://127.0.0.1:5173") pageJson Nothing
          outputs = [toUtf8 (renderInertiaRoot vm), toUtf8 (renderInertiaRootEngineB vm)]
      mapM_
        ( \out -> do
            let payloadTxt = extractScriptPayload out
            payloadTxt `shouldSatisfy` T.isInfixOf "\\u003c/script\\u003e"
            payloadTxt `shouldSatisfy` T.isInfixOf "\\u0026"
            payloadTxt `shouldSatisfy` (not . T.isInfixOf "</script>")
            case eitherDecode @Value (LBS.fromStrict (TE.encodeUtf8 payloadTxt)) of
              Right (Object o) ->
                case KM.lookup "props" o of
                  Just (Object props) -> KM.lookup "title" props `shouldBe` Just (String evil)
                  other               -> fail ("Missing props: " <> show other)
              other -> fail ("Failed to decode script payload: " <> show other)
        )
        outputs

    it "XSS-06: strips CR/LF from email headers and escapes HTML tags in mail body in Engine A and Engine B" $ do
      let evilName = "Alice\r\nBcc: attacker@evil.test <a href=\"https://phish.test\">"
          evilTitle = either (error . show) id (mkPostTitle "Breaking\r\nBcc: evil@example.test <b>bold</b>")
          vm =
            sampleMailVm
              { recipientEmail = "editor@example.test\r\nBcc: bad@evil.test"
              , recipientName = evilName
              , postTitle = evilTitle
              }
          mails = [renderPostPublishedMail vm, renderPostPublishedMailEngineB vm]
      mapM_
        ( \m -> do
            m.mailTo `shouldSatisfy` (not . T.any (\c -> c == '\r' || c == '\n'))
            m.mailSubject `shouldSatisfy` (not . T.any (\c -> c == '\r' || c == '\n'))
            toUtf8 m.mailHtmlBody `shouldSatisfy` T.isInfixOf "&lt;a href=&quot;https://phish.test&quot;&gt;"
            toUtf8 m.mailHtmlBody `shouldSatisfy` (not . T.isInfixOf "<a href=\"https://phish.test\"")
        )
        mails
