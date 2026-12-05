module Laravel.SessionSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Laravel.Config.Secret (Secret, mkSecret)
import Laravel.Web.Session (
  FlashBag (..),
  SessionHandle (..),
  checkRequestCsrf,
  checkRequestOrFormCsrf,
  emptyFlashBag,
  newInMemorySessionStore,
  popFlashAndErrors,
  popFlashBag,
  putFlashError,
  putFlashErrors,
  putFlashNotice,
  putFlashOldInput,
  putFlashSuccess,
  resolveOrInitSession,
  sessionCookieName,
  sessionSetCookieHeaders,
  verifyCsrfConstantTime,
  xsrfCookieName,
 )
import Network.HTTP.Types (hCookie)
import Network.Wai qualified as Wai
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

testSecret :: Secret ByteString
testSecret = mkSecret "session-spec-signing-secret-with-more-than-32-bytes-0123456"

extractCookieValue :: ByteString -> [(a, ByteString)] -> Maybe ByteString
extractCookieValue targetName hdrs =
  case [v | (_, v) <- hdrs, (targetName <> "=") `BS.isPrefixOf` v] of
    (raw : _) ->
      let withoutName = BS.drop (BS.length targetName + 1) raw
       in Just (BS.takeWhile (/= 0x3B) withoutName)
    [] -> Nothing

spec :: Spec
spec = describe "Laravel.Web.Session (A-04)" $ do
  it "signs session cookies, restores valid sessions, and rejects tampered signatures" $ do
    store <- newInMemorySessionStore
    (sh1, csrf1) <- resolveOrInitSession store testSecret Wai.defaultRequest
    let setCookies = sessionSetCookieHeaders True testSecret sh1.sessionId csrf1
    length setCookies `shouldBe` 2
    case extractCookieValue sessionCookieName setCookies of
      Nothing -> expectationFailure "Expected lh_session Set-Cookie header"
      Just cookieVal -> do
        -- Valid signed cookie resolves the exact same session and CSRF token
        let validReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> cookieVal)]}
        (sh2, csrf2) <- resolveOrInitSession store testSecret validReq
        sh2.sessionId `shouldBe` sh1.sessionId
        csrf2 `shouldBe` csrf1

        -- Tampered cookie mints a brand-new session
        let tamperedVal = cookieVal <> "X"
            tamperedReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> tamperedVal)]}
        (sh3, csrf3) <- resolveOrInitSession store testSecret tamperedReq
        sh3.sessionId `shouldNotBe` sh1.sessionId
        csrf3 `shouldNotBe` csrf1

        -- Wrong signing secret also mints a brand-new session
        let otherSecret = mkSecret "different-signing-secret-with-more-than-32-bytes-999999999"
        (sh4, _) <- resolveOrInitSession store otherSecret validReq
        sh4.sessionId `shouldNotBe` sh1.sessionId

        -- Verify XSRF-TOKEN cookie header is also emitted
        extractCookieValue xsrfCookieName setCookies `shouldSatisfy` (/= Nothing)

  it "verifies CSRF tokens in constant time from X-XSRF-TOKEN and X-CSRF-Token headers" $ do
    store <- newInMemorySessionStore
    (sh, csrf) <- resolveOrInitSession store testSecret Wai.defaultRequest

    verifyCsrfConstantTime csrf csrf `shouldBe` True
    verifyCsrfConstantTime csrf "wrong-token" `shouldBe` False
    verifyCsrfConstantTime "" "" `shouldBe` False

    let reqXsrf = Wai.defaultRequest {Wai.requestHeaders = [("X-XSRF-TOKEN", TE.encodeUtf8 csrf)]}
        reqCsrf = Wai.defaultRequest {Wai.requestHeaders = [("X-CSRF-Token", TE.encodeUtf8 csrf)]}
        reqWrong = Wai.defaultRequest {Wai.requestHeaders = [("X-XSRF-TOKEN", "bad-token")]}
        reqMissing = Wai.defaultRequest
    checkRequestCsrf sh reqXsrf >>= (`shouldBe` True)
    checkRequestCsrf sh reqCsrf >>= (`shouldBe` True)
    checkRequestCsrf sh reqWrong >>= (`shouldBe` False)
    checkRequestCsrf sh reqMissing >>= (`shouldBe` False)
    checkRequestOrFormCsrf sh reqMissing (Just csrf) >>= (`shouldBe` True)
    checkRequestOrFormCsrf sh reqMissing (Just "bad-token") >>= (`shouldBe` False)

  it "stores flash messages, errors, and secret-stripped oldInput and consumes them once" $ do
    store <- newInMemorySessionStore
    (sh, csrf) <- resolveOrInitSession store testSecret Wai.defaultRequest

    putFlashErrors sh (Map.fromList [("title", "Title is required")])
    putFlashNotice sh "Draft saved locally"
    putFlashError sh "Check highlighted fields"
    putFlashOldInput
      sh
      ( Map.fromList
          [ ("title", "My Post")
          , ("email", "ada@example.com")
          , ("password", "super-secret-pw")
          , ("password_confirmation", "super-secret-pw")
          , ("api_key", "sk_live_123")
          , ("_token", csrf)
          , ("_method", "PUT")
          ]
      )

    (bag1, csrf1) <- popFlashBag sh
    csrf1 `shouldBe` csrf
    bag1.flashNotice `shouldBe` Just "Draft saved locally"
    bag1.flashError `shouldBe` Just "Check highlighted fields"
    bag1.pendingErrors `shouldBe` KM.singleton "title" (String "Title is required")
    bag1.oldInput `shouldBe` Map.fromList [("title", "My Post"), ("email", "ada@example.com")]

    -- Second read returns empty FlashBag (one-hop consumption)
    (bag2, _) <- popFlashBag sh
    bag2 `shouldBe` emptyFlashBag

    -- popFlashAndErrors preserves the JSON wire contract
    putFlashSuccess sh "Post published"
    (errsVal, flashVal, csrf2) <- popFlashAndErrors sh
    csrf2 `shouldBe` csrf
    errsVal `shouldBe` Object KM.empty
    flashVal
      `shouldBe` object
        [ "success" .= ("Post published" :: String)
        , "notice" .= Null
        , "error" .= Null
        , "oldInput" .= object []
        ]
