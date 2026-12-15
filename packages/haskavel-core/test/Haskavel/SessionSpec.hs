module Haskavel.SessionSpec (spec) where

import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  configSourceFromList,
  decodeCoreConfig,
  runEnvReader,
 )
import Haskavel.Config.Secret (Secret, mkSecret)
import Haskavel.Services (Clock (..), systemClock)
import Haskavel.Web.Session (
  ActiveSessionState (..),
  FlashBag (..),
  SessionConfig (..),
  SessionRecord (..),
  SessionStore (..),
  checkRequestCsrf,
  checkRequestOrFormCsrf,
  currentSessionState,
  defaultSessionConfig,
  emptyFlashBag,
  isSessionMaterialized,
  newInMemorySessionStore,
  peekFlashBag,
  popFlashAndErrors,
  popFlashBag,
  popIntendedUrl,
  putFlashError,
  putFlashErrors,
  putFlashNotice,
  putFlashOldInput,
  putFlashSuccess,
  putIntendedUrl,
  resolveOrInitSession,
  resolveSessionLazy,
  revokeHandleSession,
  rotateHandleSession,
  sessionCookieName,
  sessionSetCookieHeaders,
  sessionSetCookieHeadersFromHandle,
  sessionSetCookieHeadersIfMaterialized,
  stripSecretInputKeys,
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
spec = describe "Haskavel.Web.Session (A-04, AU-08, AU-09)" $ do
  it "signs session cookies, restores valid sessions, and rejects tampered signatures" $ do
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sh1, csrf1) <-
      resolveOrInitSession store testSecret defaultSessionConfig (Just "127.0.0.1") Wai.defaultRequest
    st1 <- currentSessionState sh1
    let setCookies = sessionSetCookieHeaders True testSecret st1.activeSessionId csrf1
    length setCookies `shouldBe` 2
    case extractCookieValue sessionCookieName setCookies of
      Nothing -> expectationFailure "Expected haskavel_session Set-Cookie header"
      Just cookieVal -> do
        let validReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> cookieVal)]}
        (sh2, csrf2) <-
          resolveOrInitSession store testSecret defaultSessionConfig (Just "127.0.0.1") validReq
        st2 <- currentSessionState sh2
        st2.activeSessionId `shouldBe` st1.activeSessionId
        csrf2 `shouldBe` csrf1

        -- Tampered cookie mints a brand-new session
        let tamperedVal = cookieVal <> "X"
            tamperedReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> tamperedVal)]}
        (sh3, csrf3) <-
          resolveOrInitSession store testSecret defaultSessionConfig (Just "127.0.0.1") tamperedReq
        st3 <- currentSessionState sh3
        st3.activeSessionId `shouldNotBe` st1.activeSessionId
        csrf3 `shouldNotBe` csrf1

        -- Wrong signing secret also mints a brand-new session
        let otherSecret = mkSecret "different-signing-secret-with-more-than-32-bytes-999999999"
        (sh4, _) <- resolveOrInitSession store otherSecret defaultSessionConfig (Just "127.0.0.1") validReq
        st4 <- currentSessionState sh4
        st4.activeSessionId `shouldNotBe` st1.activeSessionId

        -- Verify XSRF-TOKEN cookie header is emitted and Secure flag is present when True
        extractCookieValue xsrfCookieName setCookies `shouldSatisfy` (/= Nothing)
        all (\(_, v) -> "Secure" `BS.isInfixOf` v && "SameSite=Lax" `BS.isInfixOf` v) setCookies
          `shouldBe` True

  it "AU-08: enforces idle timeout and hard absolute lifetime via Clock" $ do
    let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
    clockVar <- newTVarIO t0
    let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
        advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
        cfg =
          SessionConfig
            { idleTimeout = 120
            , absoluteLifetime = 300
            , touchInterval = 10
            , secureCookies = False
            }
    store <- newInMemorySessionStore clk cfg

    -- Inactive session expires after idleTimeout
    (shIdle, _) <- resolveOrInitSession store testSecret cfg Nothing Wai.defaultRequest
    stIdle <- currentSessionState shIdle
    hdrsIdle <- sessionSetCookieHeadersFromHandle False shIdle
    cookieIdle <- maybe (fail "missing cookie") pure (extractCookieValue sessionCookieName hdrsIdle)
    advance 121
    (shAfterIdle, _) <-
      resolveOrInitSession
        store
        testSecret
        cfg
        Nothing
        Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> cookieIdle)]}
    stAfterIdle <- currentSessionState shAfterIdle
    stAfterIdle.activeSessionId `shouldNotBe` stIdle.activeSessionId

    -- Active session refreshed periodically survives past idleTimeout, then expires at absoluteLifetime
    (shActive, _) <- resolveOrInitSession store testSecret cfg Nothing Wai.defaultRequest
    stActive <- currentSessionState shActive
    hdrsActive <- sessionSetCookieHeadersFromHandle False shActive
    cookieActive <- maybe (fail "missing cookie") pure (extractCookieValue sessionCookieName hdrsActive)
    let activeReq = Wai.defaultRequest {Wai.requestHeaders = [(hCookie, sessionCookieName <> "=" <> cookieActive)]}

    advance 90
    (shTouch1, _) <- resolveOrInitSession store testSecret cfg Nothing activeReq
    (currentSessionState shTouch1 >>= pure . (.activeSessionId))
      >>= (`shouldBe` stActive.activeSessionId)

    advance 90
    (shTouch2, _) <- resolveOrInitSession store testSecret cfg Nothing activeReq
    (currentSessionState shTouch2 >>= pure . (.activeSessionId))
      >>= (`shouldBe` stActive.activeSessionId)

    advance 130
    (shExpired, _) <- resolveOrInitSession store testSecret cfg Nothing activeReq
    (currentSessionState shExpired >>= pure . (.activeSessionId))
      >>= (`shouldNotBe` stActive.activeSessionId)

  it
    "AU-09: rotates session/CSRF dynamically, revokes with Max-Age=0, and rejects SESSION_DRIVER=memory in Production"
    $ do
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      (sh, csrf1) <- resolveOrInitSession store testSecret defaultSessionConfig Nothing Wai.defaultRequest
      stBefore <- currentSessionState sh
      stAfter <- rotateHandleSession sh (Just 99)
      stAfter.activeSessionId `shouldNotBe` stBefore.activeSessionId
      stAfter.activeCsrfToken `shouldNotBe` csrf1
      stAfter.activeAccountId `shouldBe` Just 99

      -- Dynamic cookie header reflects rotated session ID
      rotatedHdrs <- sessionSetCookieHeadersFromHandle True sh
      all (\(_, v) -> "Secure" `BS.isInfixOf` v) rotatedHdrs `shouldBe` True

      -- Revoking emits Max-Age=0 cleared cookies
      revokeHandleSession sh
      clearedHdrs <- sessionSetCookieHeadersFromHandle True sh
      all (\(_, v) -> "Max-Age=0" `BS.isInfixOf` v) clearedHdrs `shouldBe` True

      -- Production config rejects SESSION_DRIVER=memory and weak Argon2 params
      let prodSrc =
            configSourceFromList
              [ ("APP_ENV", "production")
              , ("APP_BASE_URL", "https://prod.example.test")
              , ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:5432/prod_db")
              , ("SESSION_SECRET", "prod-secret-value-that-is-well-over-thirty-two-bytes-long")
              , ("SESSION_DRIVER", "memory")
              , ("AUTH_ARGON2_MEMORY_KIB", "2048")
              , ("AUTH_ARGON2_ITERATIONS", "1")
              ]
      case runEnvReader prodSrc decodeCoreConfig of
        Right _ -> expectationFailure "Expected UnsafeProductionDefault errors"
        Left errs -> do
          any (\e -> e.errKind == UnsafeProductionDefault && e.errKey == "SESSION_DRIVER") errs
            `shouldBe` True
          any (\e -> e.errKind == UnsafeProductionDefault && e.errKey == "AUTH_ARGON2_MEMORY_KIB") errs
            `shouldBe` True
          any (\e -> e.errKind == UnsafeProductionDefault && e.errKey == "AUTH_ARGON2_ITERATIONS") errs
            `shouldBe` True

  it "verifies CSRF tokens in constant time from X-XSRF-TOKEN and X-CSRF-Token headers" $ do
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sh, csrf) <- resolveOrInitSession store testSecret defaultSessionConfig Nothing Wai.defaultRequest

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

  it
    "stores flash messages, errors, intendedUrl, and secret-stripped oldInput and consumes flashes once"
    $ do
      store <- newInMemorySessionStore systemClock defaultSessionConfig
      (sh, csrf) <- resolveOrInitSession store testSecret defaultSessionConfig Nothing Wai.defaultRequest

      putIntendedUrl sh "/posts?page=2"
      putIntendedUrl sh "//evil.test/phish"
      putIntendedUrl sh "https://evil.test/phish"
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
      bag1.intendedUrl `shouldBe` Just "/posts?page=2"

      -- Second popFlashBag returns empty one-shot flashes while preserving intendedUrl until login pops it
      (bag2, _) <- popFlashBag sh
      bag2 `shouldBe` emptyFlashBag {intendedUrl = Just "/posts?page=2"}
      popIntendedUrl sh >>= (`shouldBe` Just "/posts?page=2")
      popIntendedUrl sh >>= (`shouldBe` Nothing)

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

  it
    "R-02: stripSecretInputKeys removes passwords, reset/verification tokens, session_id, _token, and secret while keeping safe fields"
    $ do
      let stripped =
            stripSecretInputKeys $
              Map.fromList
                [ ("email", "ada@example.test")
                , ("title", "Safe Post Title")
                , ("password", "pw-1")
                , ("password_confirmation", "pw-1")
                , ("reset_token", "raw-reset-tok")
                , ("verification_token", "raw-verify-tok")
                , ("session_id", "raw-session-id")
                , ("_token", "raw-csrf-tok")
                , ("secret", "raw-secret")
                , ("api_key", "sk-123")
                ]
      stripped
        `shouldBe` Map.fromList
          [ ("email", "ada@example.test")
          , ("title", "Safe Post Title")
          ]

  it "peekFlashBag reads pending flash state without clearing one-shot messages" $ do
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sh, _) <- resolveOrInitSession store testSecret defaultSessionConfig Nothing Wai.defaultRequest
    putFlashSuccess sh "Saved once"
    putFlashErrors sh (Map.singleton "title" "Required")
    (peeked1, _) <- peekFlashBag sh
    peeked1.flashSuccess `shouldBe` Just "Saved once"
    KM.lookup "title" peeked1.pendingErrors `shouldBe` Just (String "Required")
    -- Subsequent popFlashBag still observes the unconsumed flash state
    (popped, _) <- popFlashBag sh
    popped.flashSuccess `shouldBe` Just "Saved once"
    KM.lookup "title" popped.pendingErrors `shouldBe` Just (String "Required")
    (afterPop, _) <- popFlashBag sh
    afterPop.flashSuccess `shouldBe` Nothing

  it "resolveSessionLazy avoids creating store rows until materialized on demand" $ do
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sh, csrf0) <- resolveSessionLazy store testSecret defaultSessionConfig Nothing Wai.defaultRequest
    csrf0 `shouldBe` ""
    isSessionMaterialized sh >>= (`shouldBe` False)
    sessionSetCookieHeadersIfMaterialized False sh >>= (`shouldBe` [])
    isSessionMaterialized sh >>= (`shouldBe` False)
    -- Writing flash materializes the session once
    putFlashNotice sh "Materialized"
    isSessionMaterialized sh >>= (`shouldBe` True)
    hdrs <- sessionSetCookieHeadersIfMaterialized False sh
    length hdrs `shouldBe` 2

  it "filters revoked sessions across in-memory popFlash, rotateSession, and concurrent rotations" $ do
    store <- newInMemorySessionStore systemClock defaultSessionConfig
    (sid1, _) <- store.createSession Nothing (Just "127.0.0.1") (Just "SpecAgent")
    store.saveFlash
      sid1
      (\b -> b {flashSuccess = Just "Private flash", intendedUrl = Just "/private/draft"})
    store.revokeSession sid1

    -- Revoked session must not leak flash or CSRF token via popFlash
    store.popFlash sid1 >>= (`shouldBe` (emptyFlashBag, ""))

    -- Revoked session must not transfer flash or intendedUrl during rotation
    (_, recAfterRevoke) <- store.rotateSession sid1 (Just 42) (Just "127.0.0.1") (Just "SpecAgent")
    recAfterRevoke.flashBag `shouldBe` emptyFlashBag

    -- Concurrent rotations on one active pre-login session inherit flash at most once
    (sidRace, _) <- store.createSession Nothing (Just "127.0.0.1") (Just "SpecAgent")
    store.saveFlash
      sidRace
      (\b -> b {flashNotice = Just "One-shot", intendedUrl = Just "/secret"})
    results <-
      forConcurrently [1 :: Int .. 8] $ \_ ->
        store.rotateSession sidRace (Just 77) (Just "127.0.0.1") (Just "SpecAgent")
    let inheritedCount =
          length [rec | (_, rec) <- results, rec.flashBag.intendedUrl == Just "/secret"]
        emptyCount =
          length [rec | (_, rec) <- results, rec.flashBag == emptyFlashBag]
    inheritedCount `shouldBe` 1
    emptyCount `shouldBe` 7
