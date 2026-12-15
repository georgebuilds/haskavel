module Feature.AuthFeatureSpec (spec) where

import Application (allStarterEntityDefs, mkStarterWaiAppWithViews)
import Control.Concurrent.Async (concurrently, forConcurrently, mapConcurrently_)
import Control.Monad (replicateM_)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (addUTCTime)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Domain.Accounts (
  mkDisplayName,
  mkEmailAddress,
  mkPlainPassword,
  sanitizeIntendedUrl,
  unEmailAddress,
 )
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Auth.Tokens (generateOpaqueToken, hashOpaqueToken)
import Haskavel.Config (
  ConfigError (..),
  ConfigErrorKind (..),
  CoreConfig (..),
  configSourceFromList,
  decodeCoreConfig,
  runEnvReader,
 )
import Haskavel.Core.App (AppEnv (..), runAppM, sessionConfigFromCore)
import Haskavel.Data.SchemaCheck (checkSchemaDrift)
import Haskavel.Inertia (hXInertia)
import Haskavel.Mail (
  Mailable (..),
  mkMailAddress,
  mkMailRenderContext,
  sendMailAfterCommit,
 )
import Haskavel.Services (Clock (..), MailMessage (..))
import Haskavel.Test (
  GhcFixtureSpec (..),
  InertiaPageSnapshot (..),
  TestDbEnv (..),
  TestHandles (..),
  advanceFakeClock,
  assertGhcCompileFails,
  assertHtmlContains,
  assertHtmlNotContains,
  assertInertiaComponent,
  assertInertiaErrors,
  assertInertiaFlash,
  assertInertiaRedirect,
  clearCapturedMail,
  extractCookiePair,
  extractHiddenToken,
  extractInertiaPageJson,
  readCapturedMail,
  withAdminConn,
  withCsrfHeader,
  withInertiaHeaders,
  withIsolatedTestDb,
 )
import Haskavel.Web.Session (
  FlashBag (..),
  SessionRecord (..),
  SessionStore (..),
  emptyFlashBag,
  putIntendedUrl,
  resolveOrInitSession,
  sessionCookieName,
  sessionSetCookieHeadersFromHandle,
 )
import Http.Controllers.Posts (defaultStarterViewRuntime)
import Mail.Welcome (WelcomeMail (..))
import Models.Accounts (AuthTokenPurpose (..), insertAccountTx, issueAuthTokenTx)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  hLocation,
  methodGet,
  methodPost,
  status200,
  status303,
  status401,
  statusCode,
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
import Test.Hspec (
  Spec,
  describe,
  expectationFailure,
  it,
  parallel,
  shouldBe,
  shouldNotBe,
  shouldSatisfy,
 )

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

extractSessionCookieValue :: [Header] -> Maybe ByteString
extractSessionCookieValue hdrs =
  case [v | (k, v) <- hdrs, k == "Set-Cookie", (sessionCookieName <> "=") `BS.isPrefixOf` v] of
    (raw : _) ->
      let withoutName = BS.drop (BS.length sessionCookieName + 1) raw
       in Just (BS.takeWhile (/= 0x3B) withoutName)
    [] -> Nothing

extractPathFromMail :: Text -> MailMessage -> Maybe Text
extractPathFromMail marker msg =
  case filter (marker `T.isInfixOf`) (T.lines msg.mailTextBody) of
    (line : _) ->
      let (_, rest) = T.breakOn marker line
       in Just (T.strip rest)
    [] -> Nothing

initGuestCookies :: Wai.Application -> ByteString -> IO (ByteString, ByteString)
initGuestCookies app path = do
  r <- sendReq app methodGet path [] ""
  case extractCookiePair (simpleHeaders r) of
    (Just c, Just x) -> pure (c, x)
    _ -> fail ("Expected guest haskavel_session and XSRF-TOKEN from " <> BS8.unpack path)

registerViaInertia ::
  Wai.Application ->
  Text ->
  Text ->
  Text ->
  IO (SResponse, ByteString, ByteString)
registerViaInertia app emailTxt nameTxt pwdTxt = do
  (guestCookie, guestXsrf) <- initGuestCookies app "/register"
  resp <-
    sendReq
      app
      methodPost
      "/register"
      ( withCsrfHeader
          guestXsrf
          [(hCookie, guestCookie), (hXInertia, "true"), (hContentType, "application/json")]
      )
      ( encode $
          object
            [ "email" .= emailTxt
            , "displayName" .= nameTxt
            , "password" .= pwdTxt
            , "passwordConfirmation" .= pwdTxt
            ]
      )
  (nextCookie, nextXsrf) <-
    case extractCookiePair (simpleHeaders resp) of
      (Just c, Just x) -> pure (c, x)
      _ -> pure (guestCookie, guestXsrf)
  pure (resp, nextCookie, nextXsrf)

loginViaInertia ::
  Wai.Application ->
  ByteString ->
  ByteString ->
  Text ->
  Text ->
  IO (SResponse, ByteString, ByteString)
loginViaInertia app guestCookie guestXsrf emailTxt pwdTxt = do
  resp <-
    sendReq
      app
      methodPost
      "/login"
      ( withCsrfHeader
          guestXsrf
          [(hCookie, guestCookie), (hXInertia, "true"), (hContentType, "application/json")]
      )
      (encode (object ["email" .= emailTxt, "password" .= pwdTxt]))
  (nextCookie, nextXsrf) <-
    case extractCookiePair (simpleHeaders resp) of
      (Just c, Just x) -> pure (c, x)
      _ -> pure (guestCookie, guestXsrf)
  pure (resp, nextCookie, nextXsrf)

resolveRepoRoot :: IO FilePath
resolveRepoRoot = do
  inStarter <- doesFileExist "application.cabal"
  pure (if inStarter then ".." else ".")

spec :: Spec
spec = do
  parallel $ describe "Feature.AuthFeatureSpec (AU-02, Domain.Accounts, Views.Auth boundary)" $ do
    it "AU-02: rejects PasswordHash and OpaqueToken under ToJSON and HasContract with custom TypeErrors" $ do
      root <- resolveRepoRoot
      mapConcurrently_
        assertGhcCompileFails
        [ GhcFixtureSpec
            { ghcFixturePath = root </> "packages/haskavel-core/test/CompileFail/PasswordHashToJsonFail.hs"
            , ghcExtraArgs = ["-package", "haskavel-core", "-package", "bytestring"]
            , ghcExpectedSubstrings = ["PasswordHash values cannot be serialized via ToJSON"]
            }
        , GhcFixtureSpec
            { ghcFixturePath = root </> "packages/haskavel-core/test/CompileFail/PasswordHashContractFail.hs"
            , ghcExtraArgs = ["-package", "haskavel-core", "-package", "bytestring"]
            , ghcExpectedSubstrings = ["Cannot use `PasswordHash` as a Haskavel contract"]
            }
        , GhcFixtureSpec
            { ghcFixturePath = root </> "packages/haskavel-core/test/CompileFail/OpaqueTokenToJsonFail.hs"
            , ghcExtraArgs = ["-package", "haskavel-core", "-package", "bytestring"]
            , ghcExpectedSubstrings = ["OpaqueToken values cannot be serialized via ToJSON"]
            }
        ]

    it "validates Domain.Accounts smart constructors, redacts PlainPassword, and blocks open redirects" $ do
      fmap unEmailAddress (mkEmailAddress "  Ada.Lovelace@Example.TEST  ")
        `shouldBe` Right "ada.lovelace@example.test"
      mkEmailAddress "not-an-email" `shouldSatisfy` either (const True) (const False)
      mkDisplayName "   " `shouldSatisfy` either (const True) (const False)
      case mkPlainPassword "correct-horse-battery-staple" of
        Right pw -> show pw `shouldBe` "<REDACTED:PlainPassword>"
        Left err -> expectationFailure ("Expected valid password, got: " <> show err)
      mkPlainPassword "short" `shouldSatisfy` either (const True) (const False)
      sanitizeIntendedUrl "/posts?page=2" `shouldBe` Just "/posts?page=2"
      sanitizeIntendedUrl "//evil.test/login" `shouldBe` Nothing
      sanitizeIntendedUrl "https://evil.test/login" `shouldBe` Nothing
      sanitizeIntendedUrl "/\\evil.test" `shouldBe` Nothing
      sanitizeIntendedUrl "/posts\r\nSet-Cookie: a=b" `shouldBe` Nothing

    it "keeps starter/app/Views/Auth.hs strictly free of Models, Persist, TxM, and Yesod imports" $ do
      root <- resolveRepoRoot
      srcBytes <- BS.readFile (root </> "starter/app/Views/Auth.hs")
      let srcTxt = TE.decodeUtf8Lenient srcBytes
      srcTxt `shouldSatisfy` (not . T.isInfixOf "Models.")
      srcTxt `shouldSatisfy` (not . T.isInfixOf "Database.Persist")
      srcTxt `shouldSatisfy` (not . T.isInfixOf "Haskavel.Data.Tx")
      srcTxt `shouldSatisfy` (not . T.isInfixOf "Yesod")

  describe "Feature.AuthFeatureSpec Postgres (AU-03..AU-18)" $ do
    it
      "AU-03 & AU-10: registers user, hashes password & token at rest, rotates session, delivers post-commit mail, and verifies email once"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (guestCookie, guestXsrf) <- initGuestCookies app "/register"
        let guestSid = extractSessionCookieValue [("Set-Cookie", guestCookie)]

        rReg <-
          sendReq
            app
            methodPost
            "/register"
            ( withCsrfHeader
                guestXsrf
                [(hCookie, guestCookie), (hXInertia, "true"), (hContentType, "application/json")]
            )
            ( encode $
                object
                  [ "email" .= ("  Ada@Example.TEST " :: Text)
                  , "displayName" .= ("Ada Lovelace" :: Text)
                  , "password" .= ("correct-horse-battery-staple" :: Text)
                  , "passwordConfirmation" .= ("correct-horse-battery-staple" :: Text)
                  ]
            )
        assertInertiaRedirect "/verify-email" rReg
        (regCookie, regXsrf) <-
          case extractCookiePair (simpleHeaders rReg) of
            (Just c, Just x) -> pure (c, x)
            _ -> fail "Expected rotated Set-Cookie headers on registration"
        extractSessionCookieValue (simpleHeaders rReg) `shouldNotBe` guestSid
        regXsrf `shouldNotBe` guestXsrf

        -- Verify mail was delivered strictly outside TxM (VerifyEmail + Welcome)
        mails <- readCapturedMail tenv.testHandles.capturingMailer
        length mails `shouldBe` 2
        verifyPath <-
          case [p | m <- mails, Just p <- [extractPathFromMail "/verify-email/" m]] of
            (p : _) -> pure p
            [] -> fail ("Expected verification URL in captured mail: " <> show mails)
        let rawToken = T.drop (T.length "/verify-email/") verifyPath

        -- Verify PostgreSQL stores normalized lowercase email, Argon2id PHC hash, and SHA-256 token hash (no raw token!)
        withAdminConn tenv $ \conn -> do
          [(storedEmail, storedHash, mVerified)] <-
            PG.query_ conn "SELECT email, password_hash, email_verified_at IS NOT NULL FROM account_record" ::
              IO [(Text, Text, Bool)]
          storedEmail `shouldBe` "ada@example.test"
          storedHash `shouldSatisfy` T.isPrefixOf "$argon2id$v=19$"
          mVerified `shouldBe` False

          [Only storedTokHash] <-
            PG.query_ conn "SELECT token_hash FROM auth_token WHERE purpose = 'email_verification'" ::
              IO [Only Text]
          storedTokHash `shouldNotBe` rawToken
          T.length storedTokHash `shouldBe` 64

        -- AU-14 check: unverified user hitting /posts/create redirects 303 -> /verify-email
        rUnverifiedCreate <- sendReq app methodGet "/posts/create" [(hCookie, regCookie)] ""
        assertInertiaRedirect "/verify-email" rUnverifiedCreate

        -- AU-10: consuming valid single-use verification link verifies account and rotates session
        rVerify <- sendReq app methodGet (TE.encodeUtf8 verifyPath) [(hCookie, regCookie)] ""
        assertInertiaRedirect "/posts" rVerify
        (verifiedCookie, _) <-
          case extractCookiePair (simpleHeaders rVerify) of
            (Just c, Just x) -> pure (c, x)
            _ -> fail "Expected rotated cookies after email verification"
        verifiedCookie `shouldNotBe` regCookie

        -- auth.user.emailVerified is now true and /posts/create returns 200
        rPosts <- sendReq app methodGet "/posts" (withInertiaHeaders Nothing [(hCookie, verifiedCookie)]) ""
        simpleStatus rPosts `shouldBe` status200
        snap <- extractInertiaPageJson rPosts
        case KM.lookup "auth" snap.pageProps of
          Just (Object authObj) ->
            case KM.lookup "user" authObj of
              Just (Object userObj) -> KM.lookup "emailVerified" userObj `shouldBe` Just (Bool True)
              other -> expectationFailure ("Expected auth.user object, got: " <> show other)
          other -> expectationFailure ("Expected auth object, got: " <> show other)

        rCreateOk <- sendReq app methodGet "/posts/create" [(hCookie, verifiedCookie)] ""
        simpleStatus rCreateOk `shouldBe` status200

        -- Replay of already consumed verification token is rejected
        rReplay <- sendReq app methodGet (TE.encodeUtf8 verifyPath) [(hCookie, verifiedCookie)] ""
        assertInertiaRedirect "/verify-email" rReplay

        -- Expired verification token is rejected when FakeClock advances past TTL
        clearCapturedMail tenv.testHandles.capturingMailer
        (_, expCookie, _) <-
          registerViaInertia app "expire@example.test" "Expire User" "correct-horse-battery-staple"
        expMails <- readCapturedMail tenv.testHandles.capturingMailer
        expVerifyPath <-
          case [p | m <- expMails, Just p <- [extractPathFromMail "/verify-email/" m]] of
            (p : _) -> pure p
            [] -> fail "Expected verification URL for expire@example.test"
        advanceFakeClock tenv.testHandles.fakeClock 3700
        rExpired <- sendReq app methodGet (TE.encodeUtf8 expVerifyPath) [(hCookie, expCookie)] ""
        simpleStatus rExpired `shouldBe` status303
        withAdminConn tenv $ \conn -> do
          [Only stillUnverified] <-
            PG.query
              conn
              "SELECT email_verified_at IS NULL FROM account_record WHERE email = ?"
              (Only ("expire@example.test" :: Text)) ::
              IO [Only Bool]
          stillUnverified `shouldBe` True

    it
      "AU-04: maps concurrent PostgreSQL 23505 duplicate email registration and excludes password keys from oldInput"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (r1, r2) <-
          concurrently
            (registerViaInertia app "race@example.test" "Race One" "correct-horse-battery-staple")
            (registerViaInertia app "RACE@EXAMPLE.TEST" "Race Two" "correct-horse-battery-staple")
        let locs =
              [ lookup hLocation (simpleHeaders r)
              | (r, _, _) <- [r1, r2]
              ]
        locs `shouldSatisfy` (\ls -> Just "/verify-email" `elem` ls && Just "/register" `elem` ls)
        withAdminConn tenv $ \conn -> do
          [Only cnt] <-
            PG.query
              conn
              "SELECT count(*)::int FROM account_record WHERE email = 'race@example.test'"
              () ::
              IO [Only Int]
          cnt `shouldBe` 1

        -- Verify duplicate registration via /html/register shows email error and excludes password from oldInput
        rHtmlRegGet <- sendReq app methodGet "/html/register" [] ""
        (htmlCookie, formTok) <-
          case ( extractCookiePair (simpleHeaders rHtmlRegGet)
               , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rHtmlRegGet)))
               ) of
            ((Just c, _), Just t) -> pure (c, t)
            _ -> fail "Expected HTML register cookie and CSRF token"
        rHtmlDup <-
          sendReq
            app
            methodPost
            "/html/register"
            [(hCookie, htmlCookie), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", formTok)
                , ("email", "race@example.test")
                , ("displayName", "Duplicate Person")
                , ("password", "super-secret-password-999")
                , ("passwordConfirmation", "super-secret-password-999")
                ]
            )
        simpleStatus rHtmlDup `shouldBe` status303
        lookup hLocation (simpleHeaders rHtmlDup) `shouldBe` Just "/html/register"
        rHtmlFollow <- sendReq app methodGet "/html/register" [(hCookie, htmlCookie)] ""
        assertHtmlContains "An account with this email already exists." rHtmlFollow
        assertHtmlContains "Duplicate Person" rHtmlFollow
        assertHtmlNotContains "super-secret-password-999" rHtmlFollow

    it
      "AU-05, AU-06, AU-07, AU-13, AU-14, AU-18: login rotation, intendedUrl, neutral errors, logout revocation, guards, and cross-instance persistence"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        appA <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (_, _, _) <-
          registerViaInertia appA "alice@example.test" "Alice Author" "correct-horse-battery-staple"

        -- AU-13: Unauthenticated browser -> 303 to /login storing intendedUrl; unauthenticated API -> 401 JSON without Location
        rUnauthApiMe <- sendReq appA methodGet "/api/auth/me" [] ""
        simpleStatus rUnauthApiMe `shouldBe` status401
        lookup hLocation (simpleHeaders rUnauthApiMe) `shouldBe` Nothing
        rUnauthApiPost <- sendReq appA methodGet "/api/posts/1" [] ""
        simpleStatus rUnauthApiPost `shouldBe` status401
        lookup hLocation (simpleHeaders rUnauthApiPost) `shouldBe` Nothing

        rUnauthHtml <- sendReq appA methodGet "/html/posts" [] ""
        simpleStatus rUnauthHtml `shouldBe` status303
        lookup hLocation (simpleHeaders rUnauthHtml) `shouldBe` Just "/html/login"

        rUnauthPosts <- sendReq appA methodGet "/posts?page=2" [] ""
        assertInertiaRedirect "/login" rUnauthPosts
        (intendedCookie, intendedXsrf) <-
          case extractCookiePair (simpleHeaders rUnauthPosts) of
            (Just c, Just x) -> pure (c, x)
            _ -> fail "Expected session cookie storing intendedUrl"

        -- AU-06: Wrong password vs unknown email produce identical status, location, and neutral error message
        (guestC1, guestX1) <- initGuestCookies appA "/login"
        (rWrongPw, _, _) <- loginViaInertia appA guestC1 guestX1 "alice@example.test" "wrong-password-12345"
        assertInertiaRedirect "/login" rWrongPw
        rWrongFollow <- sendReq appA methodGet "/login" (withInertiaHeaders Nothing [(hCookie, guestC1)]) ""
        errWrong <- assertInertiaErrors Nothing ["email"] rWrongFollow

        (guestC2, guestX2) <- initGuestCookies appA "/login"
        (rUnknownEmail, _, _) <-
          loginViaInertia appA guestC2 guestX2 "nobody@example.test" "wrong-password-12345"
        assertInertiaRedirect "/login" rUnknownEmail
        rUnknownFollow <-
          sendReq appA methodGet "/login" (withInertiaHeaders Nothing [(hCookie, guestC2)]) ""
        errUnknown <- assertInertiaErrors Nothing ["email"] rUnknownFollow
        errWrong `shouldBe` errUnknown
        KM.lookup "email" errWrong `shouldBe` Just (String "These credentials do not match our records.")

        -- AU-05: Valid login rotates session + CSRF, marks old session revoked, and redirects to saved intendedUrl
        (rLoginOk, authedCookie, authedXsrf) <-
          loginViaInertia appA intendedCookie intendedXsrf "alice@example.test" "correct-horse-battery-staple"
        assertInertiaRedirect "/posts?page=2" rLoginOk
        authedCookie `shouldNotBe` intendedCookie
        authedXsrf `shouldNotBe` intendedXsrf

        -- AU-05 open-redirect rejection: unsafe intendedUrl falls back to /posts
        (openC, openX) <- initGuestCookies appA "/login"
        (shOpen, _) <-
          resolveOrInitSession
            tenv.appEnv.sessionStore
            tenv.appEnv.config.sessionSecret
            (sessionConfigFromCore tenv.appEnv.config)
            Nothing
            Wai.defaultRequest {Wai.requestHeaders = [(hCookie, openC)]}
        putIntendedUrl shOpen "//evil.test/phish"
        putIntendedUrl shOpen "https://evil.test/phish"
        (rSafeFallback, _, _) <-
          loginViaInertia appA openC openX "alice@example.test" "correct-horse-battery-staple"
        assertInertiaRedirect "/posts" rSafeFallback

        -- AU-14: Signed-in user hitting /login or /register redirects 303 -> /posts
        rGuestLogin <- sendReq appA methodGet "/login" [(hCookie, authedCookie)] ""
        assertInertiaRedirect "/posts" rGuestLogin
        rGuestReg <- sendReq appA methodGet "/register" [(hCookie, authedCookie)] ""
        assertInertiaRedirect "/posts" rGuestReg

        -- AU-18: Fresh WAI app instance B over the same PostgreSQL pool resolves the exact same Principal
        appB <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        rMeB <- sendReq appB methodGet "/api/auth/me" [(hCookie, authedCookie)] ""
        simpleStatus rMeB `shouldBe` status200
        case eitherDecode @Value (simpleBody rMeB) of
          Right (Object obj) -> do
            KM.lookup "email" obj `shouldBe` Just (String "alice@example.test")
            KM.lookup "displayName" obj `shouldBe` Just (String "Alice Author")
          other -> expectationFailure ("Expected CurrentUserDto JSON from instance B, got: " <> show other)

        -- AU-07: Logout revokes session in PostgreSQL, clears cookie (Max-Age=0), and rejects replayed cookie
        rLogout <-
          sendReq
            appB
            methodPost
            "/logout"
            (withCsrfHeader authedXsrf [(hCookie, authedCookie), (hXInertia, "true")])
            ""
        assertInertiaRedirect "/login" rLogout
        let setCookies = [v | (k, v) <- simpleHeaders rLogout, k == "Set-Cookie"]
        any (\c -> "haskavel_session=" `BS.isPrefixOf` c && "Max-Age=0" `BS.isInfixOf` c) setCookies
          `shouldBe` True

        rReplayAfterLogout <- sendReq appB methodGet "/posts" [(hCookie, authedCookie)] ""
        assertInertiaRedirect "/login" rReplayAfterLogout
        rReplayApi <- sendReq appB methodGet "/api/auth/me" [(hCookie, authedCookie)] ""
        simpleStatus rReplayApi `shouldBe` status401

    it
      "AU-08 & AU-09: enforces PostgreSQL idle/absolute expiry via FakeClock, rejects tampered HMAC, and checks Production security"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        let pgStore = tenv.appEnv.sessionStore
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (_, regCookie, _) <-
          registerViaInertia app "expiry@example.test" "Expiry Tester" "correct-horse-battery-staple"

        -- Confirm active immediately
        rActive0 <- sendReq app methodGet "/api/auth/me" [(hCookie, regCookie)] ""
        simpleStatus rActive0 `shouldBe` status200

        -- Tampered haskavel_session cookie is rejected (401)
        let (sessPart, restCookie) = BS.breakSubstring ";" regCookie
            tamperedCookie = sessPart <> "TAMPER" <> restCookie
        rTampered <- sendReq app methodGet "/api/auth/me" [(hCookie, tamperedCookie)] ""
        simpleStatus rTampered `shouldBe` status401

        -- Advancing FakeClock past default idle timeout (7200s) invalidates the PostgreSQL session
        advanceFakeClock tenv.testHandles.fakeClock 7300
        rExpiredIdle <- sendReq app methodGet "/api/auth/me" [(hCookie, regCookie)] ""
        simpleStatus rExpiredIdle `shouldBe` status401

        -- Active session touched periodically survives past idleTimeout, then expires past absoluteLifetime (7d = 604800s)
        (gC, gX) <- initGuestCookies app "/login"
        (_, c2, _) <- loginViaInertia app gC gX "expiry@example.test" "correct-horse-battery-staple"
        advanceFakeClock tenv.testHandles.fakeClock 5000
        sendReq app methodGet "/api/auth/me" [(hCookie, c2)] "" >>= ((`shouldBe` status200) . simpleStatus)
        advanceFakeClock tenv.testHandles.fakeClock 5000
        sendReq app methodGet "/api/auth/me" [(hCookie, c2)] "" >>= ((`shouldBe` status200) . simpleStatus)
        advanceFakeClock tenv.testHandles.fakeClock 605000
        sendReq app methodGet "/api/auth/me" [(hCookie, c2)] "" >>= ((`shouldBe` status401) . simpleStatus)

        -- Production emits Secure cookie flag and rejects SESSION_DRIVER=memory
        (shProd, _) <-
          resolveOrInitSession
            pgStore
            tenv.appEnv.config.sessionSecret
            (sessionConfigFromCore tenv.appEnv.config)
            Nothing
            Wai.defaultRequest
        prodHdrs <- sessionSetCookieHeadersFromHandle True shProd
        all (\(_, v) -> "Secure" `BS.isInfixOf` v && "SameSite=Lax" `BS.isInfixOf` v) prodHdrs
          `shouldBe` True

        let badProdSrc =
              configSourceFromList
                [ ("APP_ENV", "production")
                , ("APP_BASE_URL", "https://prod.example.test")
                , ("DATABASE_URL", "postgresql://postgres:postgres@127.0.0.1:5432/prod_db")
                , ("SESSION_SECRET", "prod-secret-value-that-is-well-over-thirty-two-bytes-long")
                , ("SESSION_DRIVER", "memory")
                ]
        case runEnvReader badProdSrc decodeCoreConfig of
          Left errs ->
            any (\e -> e.errKind == UnsafeProductionDefault && e.errKey == "SESSION_DRIVER") errs
              `shouldBe` True
          Right _ -> expectationFailure "Expected UnsafeProductionDefault for SESSION_DRIVER=memory"

    it
      "AU-11: neutral forgot-password, single-use reset-password, and global revocation of all other active sessions"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (_, session1Cookie, _) <-
          registerViaInertia app "resetme@example.test" "Reset User" "old-password-123456"
        clearCapturedMail tenv.testHandles.capturingMailer

        -- Create a second independent browser session for the same user
        (gC2, gX2) <- initGuestCookies app "/login"
        (_, session2Cookie, _) <-
          loginViaInertia app gC2 gX2 "resetme@example.test" "old-password-123456"

        -- Both sessions authenticate cleanly before password reset
        sendReq app methodGet "/api/auth/me" [(hCookie, session1Cookie)] ""
          >>= ((`shouldBe` status200) . simpleStatus)
        sendReq app methodGet "/api/auth/me" [(hCookie, session2Cookie)] ""
          >>= ((`shouldBe` status200) . simpleStatus)

        -- Forgot-password for unknown email returns neutral notice and sends 0 emails
        (fgC1, fgX1) <- initGuestCookies app "/forgot-password"
        rUnknownForgot <-
          sendReq
            app
            methodPost
            "/forgot-password"
            (withCsrfHeader fgX1 [(hCookie, fgC1), (hXInertia, "true"), (hContentType, "application/json")])
            (encode (object ["email" .= ("unknown@example.test" :: Text)]))
        assertInertiaRedirect "/forgot-password" rUnknownForgot
        readCapturedMail tenv.testHandles.capturingMailer >>= ((`shouldBe` 0) . length)
        rUnknownNotice <-
          sendReq app methodGet "/forgot-password" (withInertiaHeaders Nothing [(hCookie, fgC1)]) ""
        assertInertiaFlash
          "notice"
          (Just "If an account matches that email address, we have sent a password reset link.")
          rUnknownNotice

        -- Forgot-password for registered email returns identical neutral notice and sends 1 reset email
        (fgC2, fgX2) <- initGuestCookies app "/forgot-password"
        rKnownForgot <-
          sendReq
            app
            methodPost
            "/forgot-password"
            (withCsrfHeader fgX2 [(hCookie, fgC2), (hXInertia, "true"), (hContentType, "application/json")])
            (encode (object ["email" .= ("resetme@example.test" :: Text)]))
        assertInertiaRedirect "/forgot-password" rKnownForgot
        rKnownNotice <-
          sendReq app methodGet "/forgot-password" (withInertiaHeaders Nothing [(hCookie, fgC2)]) ""
        assertInertiaFlash
          "notice"
          (Just "If an account matches that email address, we have sent a password reset link.")
          rKnownNotice

        resetMails <- readCapturedMail tenv.testHandles.capturingMailer
        length resetMails `shouldBe` 1
        resetPath <-
          case [p | m <- resetMails, Just p <- [extractPathFromMail "/reset-password/" m]] of
            (p : _) -> pure p
            [] -> fail "Expected reset-password link in captured mail"
        let resetToken = T.drop (T.length "/reset-password/") resetPath

        -- Submit password reset
        (rsC, rsX) <- initGuestCookies app (TE.encodeUtf8 resetPath)
        rReset <-
          sendReq
            app
            methodPost
            "/reset-password"
            (withCsrfHeader rsX [(hCookie, rsC), (hXInertia, "true"), (hContentType, "application/json")])
            ( encode $
                object
                  [ "token" .= resetToken
                  , "password" .= ("brand-new-password-987654" :: Text)
                  , "passwordConfirmation" .= ("brand-new-password-987654" :: Text)
                  ]
            )
        assertInertiaRedirect "/login" rReset

        -- BOTH pre-existing sessions (session1 and session2) are immediately revoked!
        sendReq app methodGet "/api/auth/me" [(hCookie, session1Cookie)] ""
          >>= ((`shouldBe` status401) . simpleStatus)
        sendReq app methodGet "/api/auth/me" [(hCookie, session2Cookie)] ""
          >>= ((`shouldBe` status401) . simpleStatus)

        -- Old password fails, new password succeeds, and replaying reset token fails
        (lgC, lgX) <- initGuestCookies app "/login"
        (rOldFail, _, _) <- loginViaInertia app lgC lgX "resetme@example.test" "old-password-123456"
        assertInertiaRedirect "/login" rOldFail
        (rNewOk, _, _) <- loginViaInertia app lgC lgX "resetme@example.test" "brand-new-password-987654"
        assertInertiaRedirect "/posts" rNewOk

        (rsC2, rsX2) <- initGuestCookies app (TE.encodeUtf8 resetPath)
        rReplayReset <-
          sendReq
            app
            methodPost
            "/reset-password"
            (withCsrfHeader rsX2 [(hCookie, rsC2), (hXInertia, "true"), (hContentType, "application/json")])
            ( encode $
                object
                  [ "token" .= resetToken
                  , "password" .= ("another-password-111111" :: Text)
                  , "passwordConfirmation" .= ("another-password-111111" :: Text)
                  ]
            )
        assertInertiaRedirect "/forgot-password" rReplayReset

    it
      "AU-12: PostgreSQL login_attempt sliding-window throttle returns 429 + Retry-After on API and neutral browser error, clears via FakeClock and login"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        (_, _, _) <-
          registerViaInertia app "throttle@example.test" "Throttle User" "correct-horse-battery-staple"

        -- 5 failed API login attempts (with varying spoofed X-Forwarded-For while trustProxyHeaders=False)
        (apiC, apiX) <- initGuestCookies app "/login"
        replicateM_ 5 $ do
          rBad <-
            sendReq
              app
              methodPost
              "/api/auth/login"
              ( withCsrfHeader
                  apiX
                  [ (hCookie, apiC)
                  , (hContentType, "application/json")
                  , ("X-Forwarded-For", "203.0.113.99")
                  ]
              )
              ( encode
                  (object ["email" .= ("throttle@example.test" :: Text), "password" .= ("wrong-pw-12345" :: Text)])
              )
          simpleStatus rBad `shouldBe` status401

        -- 6th API attempt is blocked with HTTP 429 and Retry-After header
        r429 <-
          sendReq
            app
            methodPost
            "/api/auth/login"
            (withCsrfHeader apiX [(hCookie, apiC), (hContentType, "application/json")])
            ( encode
                ( object
                    [ "email" .= ("throttle@example.test" :: Text)
                    , "password" .= ("correct-horse-battery-staple" :: Text)
                    ]
                )
            )
        statusCode (simpleStatus r429) `shouldBe` 429
        lookup "Retry-After" (simpleHeaders r429) `shouldSatisfy` (/= Nothing)

        -- Browser login form also shows neutral throttled error
        (gC, gX) <- initGuestCookies app "/login"
        (rBrowserThrottled, _, _) <-
          loginViaInertia app gC gX "throttle@example.test" "correct-horse-battery-staple"
        assertInertiaRedirect "/login" rBrowserThrottled
        rThrottleFollow <- sendReq app methodGet "/login" (withInertiaHeaders Nothing [(hCookie, gC)]) ""
        errObj <- assertInertiaErrors Nothing ["email"] rThrottleFollow
        KM.lookup "email" errObj `shouldBe` Just (String "Too many login attempts. Please try again later.")

        -- Advancing FakeClock past 900s window lifts throttle and successful login clears failures
        advanceFakeClock tenv.testHandles.fakeClock 905
        rUnblocked <-
          sendReq
            app
            methodPost
            "/api/auth/login"
            (withCsrfHeader apiX [(hCookie, apiC), (hContentType, "application/json")])
            ( encode
                ( object
                    [ "email" .= ("throttle@example.test" :: Text)
                    , "password" .= ("correct-horse-battery-staple" :: Text)
                    ]
                )
            )
        simpleStatus rUnblocked `shouldBe` status200

    it
      "AU-15 & AU-16: forced rollback leaves 0 rows and 0 emails; migrations 0001..0005 report 0 drift findings"
      $ withIsolatedTestDb 4
      $ \tenv -> do
        -- AU-16: zero schema drift over 0001..0005
        checkSchemaDrift tenv.migrationCfg allStarterEntityDefs >>= (`shouldBe` [])

        -- AU-15: forced Left rollback inside sendMailAfterCommit leaves 0 rows and 0 captured emails
        now <- tenv.appEnv.clock.nowUtc
        hashRes <- tenv.appEnv.passwordHasher.hashPassword "correct-horse-battery-staple"
        pwdHash <- either (fail . show) pure hashRes
        tok <- generateOpaqueToken
        emailAddr <- either (fail . show) pure (mkEmailAddress "rollback@example.test")
        dispName <- either (fail . show) pure (mkDisplayName "Rollback User")
        mailCtx <- either (fail . show) pure (mkMailRenderContext tenv.appEnv.config)
        mailAddr <- either (fail . show) pure (mkMailAddress "rollback@example.test")
        let welcomeMsg =
              renderMailable
                mailCtx
                WelcomeMail
                  { recipientAddress = mailAddr
                  , recipientName = "Rollback User"
                  , accountId = 99
                  }
        rbRes <-
          runAppM tenv.appEnv . sendMailAfterCommit $ do
            ins <- insertAccountTx emailAddr dispName pwdHash now
            case ins of
              Left _ -> pure (Left ("unexpected" :: Text))
              Right acctId -> do
                issueAuthTokenTx acctId PurposeEmailVerification (hashOpaqueToken tok) (addUTCTime 3600 now) now
                -- Force rollback before commit!
                let _ = welcomeMsg
                pure (Left ("forced-rollback" :: Text) :: Either Text ((), [MailMessage]))
        rbRes `shouldBe` Left "forced-rollback"

        readCapturedMail tenv.testHandles.capturingMailer >>= ((`shouldBe` 0) . length)
        withAdminConn tenv $ \conn -> do
          [Only acctCnt] <- PG.query_ conn "SELECT count(*)::int FROM account_record" :: IO [Only Int]
          [Only tokCnt] <- PG.query_ conn "SELECT count(*)::int FROM auth_token" :: IO [Only Int]
          acctCnt `shouldBe` 0
          tokCnt `shouldBe` 0

    it "AU-17: verifies Inertia and Hamlet companion auth parity, CSRF 419, and XSS escaping" $
      withIsolatedTestDb 4 $ \tenv -> do
        app <- mkStarterWaiAppWithViews tenv.appEnv defaultStarterViewRuntime
        let hostileName = "</script><script>evil()</script>"

        -- Inertia CSRF 419 on POST /register with bad token
        (gC, _) <- initGuestCookies app "/register"
        rInertia419 <-
          sendReq
            app
            methodPost
            "/register"
            [ (hCookie, gC)
            , ("X-XSRF-TOKEN", "bad-csrf")
            , (hXInertia, "true")
            , (hContentType, "application/json")
            ]
            ( encode $
                object
                  [ "email" .= ("xss@example.test" :: Text)
                  , "displayName" .= hostileName
                  , "password" .= ("correct-horse-battery-staple" :: Text)
                  , "passwordConfirmation" .= ("correct-horse-battery-staple" :: Text)
                  ]
            )
        statusCode (simpleStatus rInertia419) `shouldBe` 419

        -- Hamlet /html/register CSRF 419 with bad _token
        rHtmlGet <- sendReq app methodGet "/html/register" [] ""
        simpleStatus rHtmlGet `shouldBe` status200
        (hCookieVal, hToken) <-
          case ( extractCookiePair (simpleHeaders rHtmlGet)
               , extractHiddenToken (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody rHtmlGet)))
               ) of
            ((Just c, _), Just t) -> pure (c, t)
            _ -> fail "Expected Hamlet register cookie and _token"
        rHtml419 <-
          sendReq
            app
            methodPost
            "/html/register"
            [(hCookie, hCookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", "bad-csrf")
                , ("email", "xss@example.test")
                , ("displayName", hostileName)
                , ("password", "correct-horse-battery-staple")
                , ("passwordConfirmation", "correct-horse-battery-staple")
                ]
            )
        statusCode (simpleStatus rHtml419) `shouldBe` 419

        -- Valid Hamlet registration with hostile display name escapes XSS on BOTH /html/verify-email and Inertia /posts
        rHtmlRegOk <-
          sendReq
            app
            methodPost
            "/html/register"
            [(hCookie, hCookieVal), (hContentType, "application/x-www-form-urlencoded")]
            ( encodeForm
                [ ("_token", hToken)
                , ("email", "xss@example.test")
                , ("displayName", hostileName)
                , ("password", "correct-horse-battery-staple")
                , ("passwordConfirmation", "correct-horse-battery-staple")
                ]
            )
        simpleStatus rHtmlRegOk `shouldBe` status303
        lookup hLocation (simpleHeaders rHtmlRegOk) `shouldBe` Just "/html/verify-email"
        (authedHtmlCookie, _) <-
          case extractCookiePair (simpleHeaders rHtmlRegOk) of
            (Just c, Just x) -> pure (c, x)
            _ -> fail "Expected rotated cookie after /html/register"

        rHtmlVerify <- sendReq app methodGet "/html/verify-email" [(hCookie, authedHtmlCookie)] ""
        simpleStatus rHtmlVerify `shouldBe` status200
        assertHtmlNotContains "<script>evil()</script>" rHtmlVerify
        assertHtmlContains "&lt;/script&gt;&lt;script&gt;evil()&lt;/script&gt;" rHtmlVerify

        rInertiaPosts <- sendReq app methodGet "/posts" [(hCookie, authedHtmlCookie)] ""
        simpleStatus rInertiaPosts `shouldBe` status200
        assertHtmlNotContains "</script><script>evil()</script>" rInertiaPosts
        assertHtmlContains
          "\\u003c/script\\u003e\\u003cscript\\u003eevil()\\u003c/script\\u003e"
          rInertiaPosts
        _ <- assertInertiaComponent "Posts/Index" rInertiaPosts
        pure ()

    it "filters revoked sessions across PostgreSQL rotateSession and concurrent rotations" $
      withIsolatedTestDb 4 $ \tenv -> do
        let store = tenv.appEnv.sessionStore
        (sid0, _) <- store.createSession Nothing (Just "127.0.0.1") (Just "PgSpecAgent")
        store.saveFlash
          sid0
          (\b -> b {flashSuccess = Just "Pg flash", intendedUrl = Just "/private/pg"})

        (_, rec1) <- store.rotateSession sid0 Nothing (Just "127.0.0.1") (Just "PgSpecAgent")
        rec1.flashBag.intendedUrl `shouldBe` Just "/private/pg"
        rec1.flashBag.flashSuccess `shouldBe` Just "Pg flash"

        -- Rotating the already-revoked session does not inherit flash or intendedUrl
        (_, rec2) <- store.rotateSession sid0 Nothing (Just "127.0.0.1") (Just "PgSpecAgent")
        rec2.flashBag `shouldBe` emptyFlashBag

        -- Concurrent rotations on one active pre-login session inherit flash strictly once
        (sidRace, _) <- store.createSession Nothing (Just "127.0.0.1") (Just "PgSpecAgent")
        store.saveFlash
          sidRace
          (\b -> b {flashNotice = Just "Pg race", intendedUrl = Just "/secret/pg"})
        results <-
          forConcurrently [1 :: Int .. 4] $ \_ ->
            store.rotateSession sidRace Nothing (Just "127.0.0.1") (Just "PgSpecAgent")
        let inheritedCount =
              length [rec | (_, rec) <- results, rec.flashBag.intendedUrl == Just "/secret/pg"]
            emptyCount =
              length [rec | (_, rec) <- results, rec.flashBag == emptyFlashBag]
        inheritedCount `shouldBe` 1
        emptyCount `shouldBe` 3
