module Feature.InertiaProtocolSpec (spec) where

import Application (mkTestApplication)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Framework.Web.Inertia (escapeJsonForScriptTag)
import Network.HTTP.Types
  ( Header
  , hContentType
  , hCookie
  , hLocation
  , methodGet
  , methodPatch
  , methodPut
  , status200
  , status303
  , status409
  , status422
  )
import Network.Wai.Test (SResponse (..), defaultRequest, runSession, setPath, srequest, SRequest (..))
import Network.Wai qualified as Wai
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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

extractCookies :: [Header] -> (Maybe ByteString, Maybe ByteString)
extractCookies hdrs =
  let setCookies = [v | (k, v) <- hdrs, k == "Set-Cookie"]
      cookiePair raw = BS8.takeWhile (/= ';') raw
      findPrefix p = case filter (p `BS.isPrefixOf`) setCookies of
        c : _ -> Just (cookiePair c)
        []    -> Nothing
      xsrfVal = fmap (BS.drop (BS.length "XSRF-TOKEN=")) (findPrefix "XSRF-TOKEN=")
      cookieHdr =
        case mapMaybe (\p -> findPrefix p) ["lh_session=", "XSRF-TOKEN="] of
          [] -> Nothing
          ps -> Just (BS8.intercalate "; " ps)
   in (cookieHdr, xsrfVal)

decodeJsonObj :: LazyByteString -> IO (KM.KeyMap Value)
decodeJsonObj raw =
  case eitherDecode @Value raw of
    Right (Object o) -> pure o
    other            -> fail ("Expected JSON object, got: " <> show other)

spec :: Spec
spec =
  describe "Feature.InertiaProtocolSpec (Gate 1 P-01 through P-09)" $ do
    it "escapes script-closing sequences inside embedded JSON payloads" $ do
      let raw = LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"</script>&<!--\"}")
          escaped = escapeJsonForScriptTag raw
      escaped `shouldBe` LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"\\u003c/script\\u003e\\u0026\\u003c!--\"}")

    it "P-01: serves Inertia v3 initial HTML with <div id=\"app\"></div>, script data-page, Vary, and session/XSRF cookies" $ do
      app <- mkTestApplication
      resp <- sendReq app methodGet "/posts/9007199254740993/edit" [] ""
      simpleStatus resp `shouldBe` status200
      lookup hContentType (simpleHeaders resp) `shouldBe` Just "text/html; charset=utf-8"
      lookup "Vary" (simpleHeaders resp) `shouldBe` Just "X-Inertia"
      let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
      T.isInfixOf "<div id=\"app\"></div>" bodyTxt `shouldBe` True
      T.isInfixOf "<template id=\"stage0-hamlet-preview\">" bodyTxt `shouldBe` True
      T.isInfixOf "data-controller-banner=\"controller-banner-v1\"" bodyTxt `shouldBe` True
      T.count "<!DOCTYPE html>" bodyTxt `shouldBe` 1
      T.isInfixOf "<script type=\"application/json\" data-page=\"app\">" bodyTxt `shouldBe` True
      let setCookies = [TE.decodeUtf8Lenient v | (k, v) <- simpleHeaders resp, k == "Set-Cookie"]
      any (\c -> T.isPrefixOf "lh_session=" c && T.isInfixOf "HttpOnly" c && T.isInfixOf "SameSite=Lax" c) setCookies `shouldBe` True
      any (\c -> T.isPrefixOf "XSRF-TOKEN=" c && T.isInfixOf "SameSite=Lax" c) setCookies `shouldBe` True

    it "P-02: escapes </script><script>evil()</script><!-- in initial HTML script payload and round-trips via Aeson" $ do
      app <- mkTestApplication
      let evilTitle :: Text
          evilTitle = "</script><script>evil()</script><!--"
          patchBody =
            "{\"title\":\"</script><script>evil()</script><!--\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      patchResp <- sendReq app methodPatch "/api/posts/9007199254740993" [(hContentType, "application/json")] patchBody
      simpleStatus patchResp `shouldBe` status200
      resp <- sendReq app methodGet "/posts/9007199254740993/edit" [] ""
      simpleStatus resp `shouldBe` status200
      let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
      T.isInfixOf "</script><script>" htmlTxt `shouldBe` False
      let startTag = "<script type=\"application/json\" data-page=\"app\">"
          (_, afterStart) = T.breakOn startTag htmlTxt
          jsonTxt = fst (T.breakOn "</script>" (T.drop (T.length startTag) afterStart))
      pageObj <- decodeJsonObj (LBS.fromStrict (TE.encodeUtf8 jsonTxt))
      case KM.lookup "props" pageObj of
        Just (Object propsObj) ->
          case KM.lookup "post" propsObj of
            Just (Object postObj) -> KM.lookup "title" postObj `shouldBe` Just (String evilTitle)
            other                 -> fail ("Missing post object: " <> show other)
        other -> fail ("Missing props object: " <> show other)

    it "P-03: serves Inertia JSON visit when X-Inertia: true and X-Inertia-Version matches" $ do
      app <- mkTestApplication
      resp <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [("X-Inertia", "true"), ("X-Inertia-Version", "stage0-dev-v1")]
          ""
      simpleStatus resp `shouldBe` status200
      lookup hContentType (simpleHeaders resp) `shouldBe` Just "application/json; charset=utf-8"
      lookup "X-Inertia" (simpleHeaders resp) `shouldBe` Just "true"
      lookup "Vary" (simpleHeaders resp) `shouldBe` Just "X-Inertia"
      pageObj <- decodeJsonObj (simpleBody resp)
      KM.lookup "component" pageObj `shouldBe` Just (String "Posts/Edit")
      KM.lookup "url" pageObj `shouldBe` Just (String "/posts/9007199254740993/edit")
      case KM.lookup "props" pageObj of
        Just (Object propsObj) ->
          case KM.lookup "post" propsObj of
            Just (Object postObj) -> KM.lookup "id" postObj `shouldBe` Just (String "9007199254740993")
            other                 -> fail ("Missing post: " <> show other)
        other -> fail ("Missing props: " <> show other)

    it "P-04: returns 409 Conflict with X-Inertia-Location and empty body on stale X-Inertia-Version" $ do
      app <- mkTestApplication
      resp <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [("X-Inertia", "true"), ("X-Inertia-Version", "stale-v0")]
          ""
      simpleStatus resp `shouldBe` status409
      lookup "X-Inertia-Location" (simpleHeaders resp) `shouldBe` Just "/posts/9007199254740993/edit"
      simpleBody resp `shouldBe` ""

    it "P-05: filters props on matching X-Inertia-Partial-Component while retaining errors and flash" $ do
      app <- mkTestApplication
      resp <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [ ("X-Inertia", "true")
          , ("X-Inertia-Version", "stage0-dev-v1")
          , ("X-Inertia-Partial-Component", "Posts/Edit")
          , ("X-Inertia-Partial-Data", "post")
          ]
          ""
      simpleStatus resp `shouldBe` status200
      pageObj <- decodeJsonObj (simpleBody resp)
      case KM.lookup "props" pageObj of
        Just (Object propsObj) -> do
          KM.member "post" propsObj `shouldBe` True
          KM.member "errors" propsObj `shouldBe` True
          KM.member "flash" propsObj `shouldBe` True
          KM.member "submitUrl" propsObj `shouldBe` False
          KM.member "indexUrl" propsObj `shouldBe` False
        other -> fail ("Missing props: " <> show other)

      -- Mismatched component must return full prop set
      respFull <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [ ("X-Inertia", "true")
          , ("X-Inertia-Version", "stage0-dev-v1")
          , ("X-Inertia-Partial-Component", "Other/Page")
          , ("X-Inertia-Partial-Data", "post")
          ]
          ""
      pageFull <- decodeJsonObj (simpleBody respFull)
      case KM.lookup "props" pageFull of
        Just (Object propsObj) -> do
          KM.member "submitUrl" propsObj `shouldBe` True
          KM.member "indexUrl" propsObj `shouldBe` True
        other -> fail ("Missing props: " <> show other)

    it "P-06: flashes validation errors on 303 redirect once (default bag and named X-Inertia-Error-Bag)" $ do
      app <- mkTestApplication
      initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [] ""
      (Just cookieVal, Just xsrfVal) <- pure (extractCookies (simpleHeaders initResp))
      let invalidBody = "{\"title\":\"   \",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"

      -- Default bag
      putResp <-
        sendReq
          app
          methodPut
          "/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), ("X-Inertia", "true"), (hContentType, "application/json")]
          invalidBody
      simpleStatus putResp `shouldBe` status303
      lookup hLocation (simpleHeaders putResp) `shouldBe` Just "/posts/9007199254740993/edit"

      -- First follow-up GET sees props.errors.title
      follow1 <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal), ("X-Inertia", "true")] ""
      obj1 <- decodeJsonObj (simpleBody follow1)
      case KM.lookup "props" obj1 of
        Just (Object p) ->
          case KM.lookup "errors" p of
            Just (Object errs) -> KM.member "title" errs `shouldBe` True
            other              -> fail ("Expected errors object: " <> show other)
        other -> fail ("Missing props: " <> show other)

      -- Second follow-up GET has cleared errors
      follow2 <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal), ("X-Inertia", "true")] ""
      obj2 <- decodeJsonObj (simpleBody follow2)
      case KM.lookup "props" obj2 of
        Just (Object p) -> KM.lookup "errors" p `shouldBe` Just (Object KM.empty)
        other           -> fail ("Missing props: " <> show other)

      -- Scoped X-Inertia-Error-Bag: postEdit
      putBag <-
        sendReq
          app
          methodPut
          "/posts/9007199254740993"
          [ (hCookie, cookieVal)
          , ("X-XSRF-TOKEN", xsrfVal)
          , ("X-Inertia", "true")
          , ("X-Inertia-Error-Bag", "postEdit")
          , (hContentType, "application/json")
          ]
          invalidBody
      simpleStatus putBag `shouldBe` status303
      followBag <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal), ("X-Inertia", "true")] ""
      objBag <- decodeJsonObj (simpleBody followBag)
      case KM.lookup "props" objBag of
        Just (Object p) ->
          case KM.lookup "errors" p of
            Just (Object errs) ->
              case KM.lookup "postEdit" errs of
                Just (Object bag) -> KM.member "title" bag `shouldBe` True
                other             -> fail ("Expected postEdit bag: " <> show other)
            other -> fail ("Expected errors: " <> show other)
        other -> fail ("Missing props: " <> show other)

    it "P-07: applies Patch Clear (subtitle: null) with one-hop flash success and Patch Keep (omitted key)" $ do
      app <- mkTestApplication
      initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [] ""
      (Just cookieVal, Just xsrfVal) <- pure (extractCookies (simpleHeaders initResp))
      let clearBody = "{\"title\":\"Cleared Subtitle\",\"subtitle\":null,\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      putClear <-
        sendReq
          app
          methodPut
          "/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), ("X-Inertia", "true"), (hContentType, "application/json")]
          clearBody
      simpleStatus putClear `shouldBe` status303

      afterClear <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal), ("X-Inertia", "true")] ""
      objClear <- decodeJsonObj (simpleBody afterClear)
      case KM.lookup "props" objClear of
        Just (Object p) -> do
          case KM.lookup "post" p of
            Just (Object postObj) -> KM.lookup "subtitle" postObj `shouldBe` Just Null
            other                 -> fail ("Missing post: " <> show other)
          case KM.lookup "flash" p of
            Just (Object fl) -> KM.lookup "success" fl `shouldBe` Just (String "Post changes saved.")
            other            -> fail ("Missing flash: " <> show other)
        other -> fail ("Missing props: " <> show other)

      -- Set a subtitle, then issue a Keep update (subtitle key omitted) and confirm it stays preserved
      let setBody = "{\"title\":\"With Subtitle\",\"subtitle\":\"Kept Sub\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      _ <- sendReq app methodPut "/posts/9007199254740993" [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), (hContentType, "application/json")] setBody
      let keepBody = "{\"title\":\"Keep Check\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      putKeep <- sendReq app methodPut "/posts/9007199254740993" [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), (hContentType, "application/json")] keepBody
      simpleStatus putKeep `shouldBe` status303

      afterKeep <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal), ("X-Inertia", "true")] ""
      objKeep <- decodeJsonObj (simpleBody afterKeep)
      case KM.lookup "props" objKeep of
        Just (Object p) ->
          case KM.lookup "post" p of
            Just (Object postObj) -> do
              KM.lookup "title" postObj `shouldBe` Just (String "Keep Check")
              KM.lookup "subtitle" postObj `shouldBe` Just (String "Kept Sub")
            other -> fail ("Missing post: " <> show other)
        other -> fail ("Missing props: " <> show other)

    it "P-08: rejects PUT with missing or tampered X-XSRF-TOKEN using 419 Page Expired without mutating state" $ do
      app <- mkTestApplication
      initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [] ""
      (Just cookieVal, _) <- pure (extractCookies (simpleHeaders initResp))
      let body = "{\"title\":\"Hacked Title\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      badResp <-
        sendReq
          app
          methodPut
          "/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", "tampered-token"), (hContentType, "application/json")]
          body
      simpleStatus badResp `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")

      -- Confirm post title was not modified
      checkResp <- sendReq app methodGet "/api/posts/9007199254740993" [] ""
      postObj <- decodeJsonObj (simpleBody checkResp)
      KM.lookup "title" postObj `shouldBe` Just (String "Stage 0 architecture proof")

    it "P-09: serves stateless JSON API PATCH without cookies/CSRF (200 on valid, 422 JSON without Set-Cookie on invalid)" $ do
      app <- mkTestApplication
      let validBody = "{\"title\":\"API Updated\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      okResp <- sendReq app methodPatch "/api/posts/9007199254740993" [(hContentType, "application/json")] validBody
      simpleStatus okResp `shouldBe` status200
      lookup "Set-Cookie" (simpleHeaders okResp) `shouldBe` Nothing
      okObj <- decodeJsonObj (simpleBody okResp)
      KM.lookup "title" okObj `shouldBe` Just (String "API Updated")

      let badBody = "{\"title\":\"   \",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      errResp <- sendReq app methodPatch "/api/posts/9007199254740993" [(hContentType, "application/json")] badBody
      simpleStatus errResp `shouldBe` status422
      lookup "Set-Cookie" (simpleHeaders errResp) `shouldBe` Nothing
      errObj <- decodeJsonObj (simpleBody errResp)
      KM.member "errors" errObj `shouldBe` True
