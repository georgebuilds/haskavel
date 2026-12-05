module Feature.InertiaProtocolSpec (spec) where

import Application (mkStarterWaiApp)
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
import Laravel.Inertia (escapeJsonForScriptTag)
import Laravel.Test (actingAsPrincipal, mkTestAppEnv, testAuthorPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodDelete,
  methodGet,
  methodPatch,
  methodPut,
  status200,
  status303,
  status409,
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
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

mkTestApp :: IO (Wai.Application, ByteString, ByteString)
mkTestApp = do
  (baseEnv, _) <- mkTestAppEnv
  (env, cookieVal, csrfTxt) <- actingAsPrincipal testAuthorPrincipal baseEnv
  app <- mkStarterWaiApp env
  pure (app, cookieVal, TE.encodeUtf8 csrfTxt)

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
      findPrefix p =
        case filter (p `BS.isPrefixOf`) setCookies of
          c : _ -> Just (cookiePair c)
          [] -> Nothing
      xsrfVal = fmap (BS.drop (BS.length "XSRF-TOKEN=")) (findPrefix "XSRF-TOKEN=")
      cookieHdr =
        case mapMaybe findPrefix ["lh_session=", "XSRF-TOKEN="] of
          [] -> Nothing
          ps -> Just (BS8.intercalate "; " ps)
   in (cookieHdr, xsrfVal)

decodeJsonObj :: LazyByteString -> IO (KM.KeyMap Value)
decodeJsonObj raw =
  case eitherDecode @Value raw of
    Right (Object o) -> pure o
    other -> fail ("Expected JSON object, got: " <> show other)

spec :: Spec
spec = describe "Feature.InertiaProtocolSpec (S1.3-04)" $ do
  it "escapes script-closing sequences inside embedded JSON payloads" $ do
    let raw = LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"</script>&<!--\"}")
    escapeJsonForScriptTag raw
      `shouldBe` LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"\\u003c/script\\u003e\\u0026\\u003c!--\"}")

  it
    "serves Inertia v3 initial HTML with <div id=\"app\"></div>, script data-page, Vary, and session/XSRF cookies"
    $ do
      (app, cookieVal, _) <- mkTestApp
      resp <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal)] ""
      simpleStatus resp `shouldBe` status200
      lookup hContentType (simpleHeaders resp) `shouldBe` Just "text/html; charset=utf-8"
      lookup "Vary" (simpleHeaders resp) `shouldBe` Just "X-Inertia, Accept"
      let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
      T.isInfixOf "<div id=\"app\"></div>" bodyTxt `shouldBe` True
      T.count "<!DOCTYPE html>" bodyTxt `shouldBe` 1
      T.isInfixOf "<script type=\"application/json\" data-page=\"app\">" bodyTxt `shouldBe` True
      let setCookies = [TE.decodeUtf8Lenient v | (k, v) <- simpleHeaders resp, k == "Set-Cookie"]
      any
        (\c -> T.isPrefixOf "lh_session=" c && T.isInfixOf "HttpOnly" c && T.isInfixOf "SameSite=Lax" c)
        setCookies
        `shouldBe` True
      any (\c -> T.isPrefixOf "XSRF-TOKEN=" c && T.isInfixOf "SameSite=Lax" c) setCookies `shouldBe` True

  it
    "escapes </script><script>evil()</script><!-- in initial HTML script payload and round-trips via Aeson"
    $ do
      (app, cookieVal, csrfVal) <- mkTestApp
      let evilTitle :: Text
          evilTitle = "</script><script>evil()</script><!--"
          patchBody =
            "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"</script><script>evil()</script><!--\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"1\"}"
      patchResp <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", csrfVal), (hContentType, "application/json")]
          patchBody
      simpleStatus patchResp `shouldBe` status200
      resp <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, cookieVal)] ""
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
            other -> fail ("Missing post object: " <> show other)
        other -> fail ("Missing props object: " <> show other)

  it "serves Inertia JSON visit when X-Inertia: true and X-Inertia-Version matches" $ do
    (app, cookieVal, _) <- mkTestApp
    resp <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true"), ("X-Inertia-Version", "test")]
        ""
    simpleStatus resp `shouldBe` status200
    lookup hContentType (simpleHeaders resp) `shouldBe` Just "application/json; charset=utf-8"
    lookup "X-Inertia" (simpleHeaders resp) `shouldBe` Just "true"
    lookup "Vary" (simpleHeaders resp) `shouldBe` Just "X-Inertia, Accept"
    pageObj <- decodeJsonObj (simpleBody resp)
    KM.lookup "component" pageObj `shouldBe` Just (String "Posts/Edit")
    KM.lookup "url" pageObj `shouldBe` Just (String "/posts/9007199254740993/edit")
    case KM.lookup "props" pageObj of
      Just (Object propsObj) ->
        case KM.lookup "post" propsObj of
          Just (Object postObj) -> KM.lookup "id" postObj `shouldBe` Just (String "9007199254740993")
          other -> fail ("Missing post: " <> show other)
      other -> fail ("Missing props: " <> show other)

  it "returns 409 Conflict with X-Inertia-Location and empty body on stale X-Inertia-Version" $ do
    (app, cookieVal, _) <- mkTestApp
    resp <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true"), ("X-Inertia-Version", "stale-v0")]
        ""
    simpleStatus resp `shouldBe` status409
    lookup "X-Inertia-Location" (simpleHeaders resp) `shouldBe` Just "/posts/9007199254740993/edit"
    simpleBody resp `shouldBe` ""

  it
    "filters props on matching X-Inertia-Partial-Component while retaining errors, flash, and csrfToken"
    $ do
      (app, cookieVal, _) <- mkTestApp
      resp <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [ (hCookie, cookieVal)
          , ("X-Inertia", "true")
          , ("X-Inertia-Version", "test")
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
          KM.member "csrfToken" propsObj `shouldBe` True
          KM.member "submitUrl" propsObj `shouldBe` False
          KM.member "indexUrl" propsObj `shouldBe` False
        other -> fail ("Missing props: " <> show other)

      respFull <-
        sendReq
          app
          methodGet
          "/posts/9007199254740993/edit"
          [ (hCookie, cookieVal)
          , ("X-Inertia", "true")
          , ("X-Inertia-Version", "test")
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

  it "flashes validation errors on 303 redirect once (default bag and named X-Inertia-Error-Bag)" $ do
    (app, authCookie, _) <- mkTestApp
    initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, authCookie)] ""
    (Just cookieVal, Just xsrfVal) <- pure (extractCookies (simpleHeaders initResp))
    let invalidBody =
          "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"   \",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"1\"}"

    putResp <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        [ (hCookie, cookieVal)
        , ("X-XSRF-TOKEN", xsrfVal)
        , ("X-Inertia", "true")
        , (hContentType, "application/json")
        ]
        invalidBody
    simpleStatus putResp `shouldBe` status303
    lookup hLocation (simpleHeaders putResp) `shouldBe` Just "/posts/9007199254740993/edit"

    follow1 <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true")]
        ""
    obj1 <- decodeJsonObj (simpleBody follow1)
    case KM.lookup "props" obj1 of
      Just (Object p) ->
        case KM.lookup "errors" p of
          Just (Object errs) -> KM.member "title" errs `shouldBe` True
          other -> fail ("Expected errors object: " <> show other)
      other -> fail ("Missing props: " <> show other)

    follow2 <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true")]
        ""
    obj2 <- decodeJsonObj (simpleBody follow2)
    case KM.lookup "props" obj2 of
      Just (Object p) -> KM.lookup "errors" p `shouldBe` Just (Object KM.empty)
      other -> fail ("Missing props: " <> show other)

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
    followBag <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true")]
        ""
    objBag <- decodeJsonObj (simpleBody followBag)
    case KM.lookup "props" objBag of
      Just (Object p) ->
        case KM.lookup "errors" p of
          Just (Object errs) ->
            case KM.lookup "postEdit" errs of
              Just (Object bag) -> KM.member "title" bag `shouldBe` True
              other -> fail ("Expected postEdit bag: " <> show other)
          other -> fail ("Expected errors: " <> show other)
      other -> fail ("Missing props: " <> show other)

  it "applies Patch Clear and Patch Keep over PUT and supports BrowserDelete 303 redirect" $ do
    (app, authCookie, _) <- mkTestApp
    initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, authCookie)] ""
    (Just cookieVal, Just xsrfVal) <- pure (extractCookies (simpleHeaders initResp))
    let clearBody =
          "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"Cleared Subtitle\",\"subtitle\":null,\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"1\"}"
    putClear <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        [ (hCookie, cookieVal)
        , ("X-XSRF-TOKEN", xsrfVal)
        , ("X-Inertia", "true")
        , (hContentType, "application/json")
        ]
        clearBody
    simpleStatus putClear `shouldBe` status303

    afterClear <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true")]
        ""
    objClear <- decodeJsonObj (simpleBody afterClear)
    case KM.lookup "props" objClear of
      Just (Object p) -> do
        case KM.lookup "post" p of
          Just (Object postObj) -> KM.lookup "subtitle" postObj `shouldBe` Just Null
          other -> fail ("Missing post: " <> show other)
        case KM.lookup "flash" p of
          Just (Object fl) -> KM.lookup "success" fl `shouldBe` Just (String "Post changes saved.")
          other -> fail ("Missing flash: " <> show other)
      other -> fail ("Missing props: " <> show other)

    let setBody =
          "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"With Subtitle\",\"subtitle\":\"Kept Sub\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"2\"}"
    _ <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), (hContentType, "application/json")]
        setBody
    let keepBody =
          "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"Keep Check\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"3\"}"
    putKeep <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), (hContentType, "application/json")]
        keepBody
    simpleStatus putKeep `shouldBe` status303

    afterKeep <-
      sendReq
        app
        methodGet
        "/posts/9007199254740993/edit"
        [(hCookie, cookieVal), ("X-Inertia", "true")]
        ""
    objKeep <- decodeJsonObj (simpleBody afterKeep)
    case KM.lookup "props" objKeep of
      Just (Object p) ->
        case KM.lookup "post" p of
          Just (Object postObj) -> do
            KM.lookup "title" postObj `shouldBe` Just (String "Keep Check")
            KM.lookup "subtitle" postObj `shouldBe` Just (String "Kept Sub")
          other -> fail ("Missing post: " <> show other)
      other -> fail ("Missing props: " <> show other)

    delResp <-
      sendReq
        app
        methodDelete
        "/posts/9007199254740993"
        [(hCookie, cookieVal), ("X-XSRF-TOKEN", xsrfVal), ("X-Inertia", "true")]
        ""
    simpleStatus delResp `shouldBe` status303
    lookup hLocation (simpleHeaders delResp) `shouldBe` Just "/posts"

  it "rejects PUT with tampered X-XSRF-TOKEN using 419 Page Expired without mutating state" $ do
    (app, authCookie, _) <- mkTestApp
    initResp <- sendReq app methodGet "/posts/9007199254740993/edit" [(hCookie, authCookie)] ""
    (Just cookieVal, _) <- pure (extractCookies (simpleHeaders initResp))
    let body =
          "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"Hacked Title\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"1\"}"
    badResp <-
      sendReq
        app
        methodPut
        "/posts/9007199254740993"
        [(hCookie, cookieVal), ("X-XSRF-TOKEN", "tampered-token"), (hContentType, "application/json")]
        body
    simpleStatus badResp
      `shouldSatisfy` (\st -> show st == "Status {statusCode = 419, statusMessage = \"Page Expired\"}")

    checkResp <- sendReq app methodGet "/api/posts/9007199254740993" [(hCookie, cookieVal)] ""
    postObj <- decodeJsonObj (simpleBody checkResp)
    KM.lookup "title" postObj `shouldBe` Just (String "Laravel Haskell Starter Post")

  it
    "serves authenticated JSON API PATCH with CSRF (200 on valid, 422 JSON without Set-Cookie on invalid)"
    $ do
      (app, cookieVal, csrfVal) <- mkTestApp
      let validBody =
            "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"API Updated\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"1\"}"
      okResp <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", csrfVal), (hContentType, "application/json")]
          validBody
      simpleStatus okResp `shouldBe` status200
      lookup "Set-Cookie" (simpleHeaders okResp) `shouldBe` Nothing
      okObj <- decodeJsonObj (simpleBody okResp)
      KM.lookup "title" okObj `shouldBe` Just (String "API Updated")

      let badBody =
            "{\"slug\":\"laravel-haskell-starter-post\",\"title\":\"   \",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"1500\",\"expectedVersion\":\"2\"}"
      errResp <-
        sendReq
          app
          methodPatch
          "/api/posts/9007199254740993"
          [(hCookie, cookieVal), ("X-XSRF-TOKEN", csrfVal), (hContentType, "application/json")]
          badBody
      simpleStatus errResp `shouldBe` status422
      lookup "Set-Cookie" (simpleHeaders errResp) `shouldBe` Nothing
      errObj <- decodeJsonObj (simpleBody errResp)
      KM.member "errors" errObj `shouldBe` True
