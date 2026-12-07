module Http.Controllers.Auth (
  -- * Inertia / Vue 3 WebM handlers
  showLogin,
  submitLogin,
  showRegister,
  submitRegister,
  submitLogout,
  showVerifyEmail,
  consumeVerifyEmail,
  resendVerifyEmail,
  showForgotPassword,
  submitForgotPassword,
  showResetPassword,
  submitResetPassword,

  -- * Server HTML / HTMX Companion WebM handlers
  htmlShowLogin,
  htmlSubmitLogin,
  htmlShowRegister,
  htmlSubmitRegister,
  htmlSubmitLogout,
  htmlShowVerifyEmail,
  htmlConsumeVerifyEmail,
  htmlResendVerifyEmail,
  htmlShowForgotPassword,
  htmlSubmitForgotPassword,
  htmlShowResetPassword,
  htmlSubmitResetPassword,

  -- * JSON API WebM handlers
  apiMe,
  apiLogin,
) where

import Control.Exception (throwIO)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, addUTCTime)
import Database.Persist (Entity (..), get)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Accounts (
  sanitizeIntendedUrl,
  unDisplayName,
  unEmailAddress,
  unPlainPassword,
 )
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Auth.Throttle (LoginThrottle (..), ThrottleDecision (..))
import Haskavel.Auth.Tokens (
  TokenHash (..),
  exposeOpaqueToken,
  generateOpaqueToken,
  hashOpaqueToken,
  hashTokenSha256,
 )
import Haskavel.Config (AuthConfig (..), CoreConfig (..))
import Haskavel.Contract (ViaContract (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  clearHistoryWeb,
  currentPrincipal,
  flashError,
  flashErrors,
  flashNotice,
  flashOldInput,
  flashSuccess,
  liftApp,
  requireAuthenticatedApi,
  requireAuthenticatedBrowser,
  requireAuthenticatedWeb,
  requireGuestBrowser,
  requireGuestWeb,
 )
import Haskavel.Data (runSql, transaction, transaction_)
import Haskavel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Haskavel.Mail (
  Mailable (..),
  mkMailAddress,
  mkMailRenderContext,
  sendMailAfterCommit,
 )
import Haskavel.Services (Clock (..))
import Haskavel.Views (
  HtmlResponse,
  PageLayout (..),
  emptyFlashBanner,
  flashBannerFromBag,
  htmxOrRedirectResponse,
  renderHtmlResponse,
  renderHtmxOrLayout,
 )
import Haskavel.Web.Security (effectiveSecureCookies)
import Haskavel.Web.Session (
  ActiveSessionState (..),
  FlashBag (..),
  SessionId (..),
  SessionStore (..),
  checkRequestOrFormCsrf,
  peekFlashBag,
  popFlashBag,
  popIntendedUrl,
  revokeHandleSession,
  rotateHandleSession,
  sessionSetCookieHeadersFromHandle,
 )
import Http.Controllers.Posts (StarterViewRuntime (..))
import Http.Requests.Auth (
  CurrentUserDto,
  EmptyBody,
  ForgotPasswordInput (..),
  ForgotPasswordProps (..),
  LoginInput (..),
  LoginProps (..),
  RegisterInput (..),
  RegisterProps (..),
  ResetPasswordInput (..),
  ResetPasswordProps (..),
  ValidatedLogin (..),
  ValidatedRegister (..),
  ValidatedReset (..),
  VerifyEmailProps (..),
  currentUserDtoFromPrincipal,
  decodeForgotPasswordForm,
  decodeLoginForm,
  decodeRegisterForm,
  decodeResetPasswordForm,
  validateForgotPasswordInput,
  validateLoginInput,
  validateRegisterInput,
  validateResetPasswordInput,
 )
import Http.Requests.StorePost (parseUrlEncodedForm)
import Mail.ResetPassword (ResetPasswordMail (..))
import Mail.VerifyEmail (VerifyEmailMail (..))
import Mail.Welcome (WelcomeMail (..))
import Models.Accounts (
  AccountRecord (..),
  AccountRecordId,
  AuthTokenPurpose (..),
  RegisterAccountError (..),
  accountRecordToPrincipal,
  consumeAuthTokenTx,
  findAccountByEmail,
  hasActiveAuthTokenTx,
  insertAccountTx,
  issueAuthTokenTx,
  markEmailVerifiedTx,
  revokeAccountSessionsTx,
  updatePasswordHashTx,
 )
import Network.HTTP.Types (Header, methodHead, mkStatus, status200, status405, status422)
import Network.Wai qualified as Wai
import Routes.Web (
  AuthWebRoutes (..),
  HtmlAuthRoutes (..),
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  webLinks,
 )
import Servant.API (Headers, addHeader, noHeader)
import Servant.API qualified as ServantApi
import Text.Blaze.Html5 qualified as H
import Views.Auth (
  ForgotPasswordViewModel (..),
  LoginViewModel (..),
  RegisterViewModel (..),
  ResetPasswordViewModel (..),
  VerifyEmailViewModel (..),
  renderForgotPasswordFragment,
  renderForgotPasswordPage,
  renderLoginFragment,
  renderLoginPage,
  renderRegisterFragment,
  renderRegisterPage,
  renderResetPasswordFragment,
  renderResetPasswordPage,
  renderVerifyEmailPage,
 )

neutralLoginErrorMessage :: Text
neutralLoginErrorMessage = "These credentials do not match our records."

neutralThrottleMessage :: Text
neutralThrottleMessage = "Too many login attempts. Please try again later."

neutralForgotNotice :: Text
neutralForgotNotice =
  "If an account matches that email address, we have sent a password reset link."

flatFieldErrors :: FlashBag -> Map Text Text
flatFieldErrors bag =
  Map.fromList
    [ (Key.toText k, msg)
    | (k, String msg) <- KM.toList bag.pendingErrors
    ]

currentCookieHeaders :: WebM [Header]
currentCookieHeaders = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let isSec = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest
  liftIO (sessionSetCookieHeadersFromHandle isSec reqCtx.sessionHandle)

htmlCsrfFailure :: [Header] -> HtmlResponse
htmlCsrfFailure cookieHdrs =
  renderHtmlResponse
    (mkStatus 419 "Page Expired")
    cookieHdrs
    (H.p "CSRF token mismatch (419 Page Expired).")

mkLayout :: Text -> StarterViewRuntime -> FlashBag -> PageLayout
mkLayout title viewRt bag =
  PageLayout
    { pageTitle = title
    , viteConfig = viewRt.viteConfig
    , viteManifest = viewRt.viteManifest
    , flashBanner = flashBannerFromBag bag
    }

data LoginOutcome
  = LoginThrottled !NominalDiffTime
  | LoginInvalidCredentials
  | LoginSucceeded !AccountRecordId !AccountRecord

executeLoginAttempt :: ValidatedLogin -> WebM LoginOutcome
executeLoginAttempt vl = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let normEmail = unEmailAddress vl.validEmail
  decision <- liftIO (env.loginThrottle.checkLoginThrottle normEmail reqCtx.clientIp)
  case decision of
    ThrottleBlocked retryAfter -> pure (LoginThrottled retryAfter)
    ThrottleAllowed -> do
      mAcct <- liftApp (transaction_ (runSql (findAccountByEmail normEmail)))
      let mStoredHash = fmap (\(Entity _ rec) -> accountRecordPasswordHash rec) mAcct
      verified <- liftIO (env.passwordHasher.verifyPasswordOrDummy vl.validRawPassword mStoredHash)
      case (mAcct, verified) of
        (Just (Entity acctKey acctRec), True) -> do
          liftIO (env.loginThrottle.clearLoginFailures normEmail reqCtx.clientIp)
          when (env.passwordHasher.checkNeedsRehash (accountRecordPasswordHash acctRec)) $ do
            rehashRes <- liftIO (env.passwordHasher.hashPassword vl.validRawPassword)
            case rehashRes of
              Right freshHash -> do
                now <- liftIO env.clock.nowUtc
                liftApp (transaction_ (updatePasswordHashTx acctKey freshHash now))
              Left _ -> pure ()
          pure (LoginSucceeded acctKey acctRec)
        _ -> do
          liftIO (env.loginThrottle.recordLoginAttempt normEmail reqCtx.clientIp False)
          pure LoginInvalidCredentials

executeRegistration ::
  ValidatedRegister -> WebM (Either RegisterAccountError AccountRecordId)
executeRegistration vr = do
  env <- askAppEnv
  mailCtx <- either (liftIO . throwIO) pure (mkMailRenderContext env.config)
  recipientAddr <- either (liftIO . throwIO) pure (mkMailAddress (unEmailAddress vr.validEmail))
  now <- liftIO env.clock.nowUtc
  hashRes <- liftIO (env.passwordHasher.hashPassword (unPlainPassword vr.validPassword))
  pwdHash <- case hashRes of
    Right h -> pure h
    Left err -> liftIO (ioError (userError ("Password hashing failed: " <> show err)))
  rawToken <- liftIO generateOpaqueToken
  let tokHash = hashOpaqueToken rawToken
      ttl = env.config.auth.verifyTokenTtl
      expiresAt = addUTCTime ttl now
      verifyMail =
        renderMailable
          mailCtx
          VerifyEmailMail
            { recipientAddress = recipientAddr
            , recipientName = unDisplayName vr.validDisplayName
            , verificationToken = exposeOpaqueToken rawToken
            , expiresAt = expiresAt
            , tokenId = tokHash.unTokenHash
            }
  liftApp . sendMailAfterCommit $ do
    insRes <- insertAccountTx vr.validEmail vr.validDisplayName pwdHash now
    case insRes of
      Left EmailAlreadyTaken -> pure (Left EmailAlreadyTaken)
      Right acctId -> do
        issueAuthTokenTx acctId PurposeEmailVerification tokHash expiresAt now
        let welcomeMail =
              renderMailable
                mailCtx
                WelcomeMail
                  { recipientAddress = recipientAddr
                  , recipientName = unDisplayName vr.validDisplayName
                  , accountId = fromSqlKey acctId
                  }
        pure (Right (acctId, [verifyMail, welcomeMail]))

executeForgotPassword :: Text -> WebM ()
executeForgotPassword normEmail = do
  env <- askAppEnv
  mailCtx <- either (liftIO . throwIO) pure (mkMailRenderContext env.config)
  now <- liftIO env.clock.nowUtc
  rawToken <- liftIO generateOpaqueToken
  let tokHash = hashOpaqueToken rawToken
      ttl = env.config.auth.resetTokenTtl
      expiresAt = addUTCTime ttl now
  _ <-
    liftApp . sendMailAfterCommit $ do
      mAcct <- runSql (findAccountByEmail normEmail)
      case mAcct of
        Nothing -> pure (Right @() ((), []))
        Just (Entity acctId acctRec) ->
          case mkMailAddress (accountRecordEmail acctRec) of
            Left _ -> pure (Right @() ((), []))
            Right recipientAddr -> do
              issueAuthTokenTx acctId PurposePasswordReset tokHash expiresAt now
              let mailMsg =
                    renderMailable
                      mailCtx
                      ResetPasswordMail
                        { recipientAddress = recipientAddr
                        , recipientName = accountRecordDisplayName acctRec
                        , resetToken = exposeOpaqueToken rawToken
                        , expiresAt = expiresAt
                        , requestId = tokHash.unTokenHash
                        }
              pure (Right ((), [mailMsg]))
  pure ()

executeResetPassword :: ValidatedReset -> WebM Bool
executeResetPassword vr = do
  env <- askAppEnv
  now <- liftIO env.clock.nowUtc
  let tokHash = hashTokenSha256 vr.validToken
  tokenActive <-
    liftApp . transaction_ $
      hasActiveAuthTokenTx PurposePasswordReset tokHash now
  if not tokenActive
    then pure False
    else do
      hashRes <- liftIO (env.passwordHasher.hashPassword (unPlainPassword vr.validPassword))
      newHash <- case hashRes of
        Right h -> pure h
        Left err -> liftIO (ioError (userError ("Password hashing failed: " <> show err)))
      res <-
        liftApp . transaction $ do
          mAcctId <- consumeAuthTokenTx PurposePasswordReset tokHash now
          case mAcctId of
            Nothing -> pure (Left ())
            Just acctId -> do
              updatePasswordHashTx acctId newHash now
              _ <- revokeAccountSessionsTx acctId Nothing now
              pure (Right acctId)
      case res of
        Left () -> pure False
        Right acctId -> do
          liftIO (void (env.sessionStore.revokeAccountSessions (fromSqlKey acctId) Nothing))
          pure True

executeResendVerification :: Principal -> WebM Bool
executeResendVerification principal =
  case principal.principalAccountId of
    Nothing -> pure False
    Just acctInt -> do
      env <- askAppEnv
      mailCtx <- either (liftIO . throwIO) pure (mkMailRenderContext env.config)
      now <- liftIO env.clock.nowUtc
      rawToken <- liftIO generateOpaqueToken
      let acctId :: AccountRecordId
          acctId = toSqlKey acctInt
          tokHash = hashOpaqueToken rawToken
          ttl = env.config.auth.verifyTokenTtl
          expiresAt = addUTCTime ttl now
      res <-
        liftApp . sendMailAfterCommit $ do
          mRec <- runSql (get acctId)
          case mRec of
            Nothing -> pure (Left ())
            Just rec ->
              case accountRecordEmailVerifiedAt rec of
                Just _ -> pure (Right (False, []))
                Nothing ->
                  case mkMailAddress (accountRecordEmail rec) of
                    Left _ -> pure (Left ())
                    Right recipientAddr -> do
                      issueAuthTokenTx acctId PurposeEmailVerification tokHash expiresAt now
                      let msg =
                            renderMailable
                              mailCtx
                              VerifyEmailMail
                                { recipientAddress = recipientAddr
                                , recipientName = accountRecordDisplayName rec
                                , verificationToken = exposeOpaqueToken rawToken
                                , expiresAt = expiresAt
                                , tokenId = tokHash.unTokenHash
                                }
                      pure (Right (True, [msg]))
      pure (either (const False) id res)

-- * Inertia / Vue 3 WebM handlers

showLogin :: WebM (Page "Auth/Login" LoginProps)
showLogin = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  pure $
    page
      LoginProps
        { submitUrl = webLinks.auth.loginSubmit
        , registerUrl = webLinks.auth.registerPage
        , forgotPasswordUrl = webLinks.auth.forgotPage
        }

submitLogin :: LoginInput -> WebM BrowserAction
submitLogin rawInput = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  case validateLoginInput rawInput of
    Left fieldErrs -> do
      flashErrors fieldErrs
      flashOldInput (Map.singleton "email" rawInput.email)
      redirectSeeOther webLinks.auth.loginPage
    Right vl -> do
      outcome <- executeLoginAttempt vl
      case outcome of
        LoginThrottled _ -> do
          flashErrors (Map.singleton "email" neutralThrottleMessage)
          flashOldInput (Map.singleton "email" rawInput.email)
          redirectSeeOther webLinks.auth.loginPage
        LoginInvalidCredentials -> do
          flashErrors (Map.singleton "email" neutralLoginErrorMessage)
          flashOldInput (Map.singleton "email" rawInput.email)
          redirectSeeOther webLinks.auth.loginPage
        LoginSucceeded acctKey _ -> do
          reqCtx <- askRequestContext
          mIntended <- liftIO (popIntendedUrl reqCtx.sessionHandle)
          _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctKey)))
          let target = fromMaybe (webLinks.posts.index Nothing Nothing) (mIntended >>= sanitizeIntendedUrl)
          redirectSeeOther target

showRegister :: WebM (Page "Auth/Register" RegisterProps)
showRegister = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  pure $
    page
      RegisterProps
        { submitUrl = webLinks.auth.registerSubmit
        , loginUrl = webLinks.auth.loginPage
        }

submitRegister :: RegisterInput -> WebM BrowserAction
submitRegister rawInput = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  case validateRegisterInput rawInput of
    Left fieldErrs -> do
      flashErrors fieldErrs
      flashOldInput
        ( Map.fromList
            [ ("email", rawInput.email)
            , ("displayName", rawInput.displayName)
            ]
        )
      redirectSeeOther webLinks.auth.registerPage
    Right vr -> do
      regRes <- executeRegistration vr
      case regRes of
        Left EmailAlreadyTaken -> do
          flashErrors (Map.singleton "email" "An account with this email already exists.")
          flashOldInput
            ( Map.fromList
                [ ("email", rawInput.email)
                , ("displayName", rawInput.displayName)
                ]
            )
          redirectSeeOther webLinks.auth.registerPage
        Right acctId -> do
          reqCtx <- askRequestContext
          _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctId)))
          flashNotice "Account created. Check your inbox to verify your email address."
          redirectSeeOther webLinks.auth.verifyNotice

submitLogout :: EmptyBody -> WebM BrowserAction
submitLogout _ = do
  reqCtx <- askRequestContext
  liftIO (revokeHandleSession reqCtx.sessionHandle)
  clearHistoryWeb
  redirectSeeOther webLinks.auth.loginPage

showVerifyEmail :: WebM (Page "Auth/VerifyEmail" VerifyEmailProps)
showVerifyEmail = do
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  pure $
    page
      VerifyEmailProps
        { email = fromMaybe "" principal.principalEmail
        , verified = principal.principalEmailVerified
        , resendUrl = webLinks.auth.verifyResend
        , logoutUrl = webLinks.auth.logout
        }

consumeVerifyEmail :: Text -> WebM BrowserAction
consumeVerifyEmail rawToken = do
  rawReq <- askWaiRequest
  if Wai.requestMethod rawReq == methodHead
    then redirectSeeOther webLinks.auth.loginPage
    else do
      env <- askAppEnv
      reqCtx <- askRequestContext
      now <- liftIO env.clock.nowUtc
      let tokHash = hashTokenSha256 rawToken
      mAcctId <-
        liftApp . transaction_ $ do
          mConsumed <- consumeAuthTokenTx PurposeEmailVerification tokHash now
          case mConsumed of
            Nothing -> pure Nothing
            Just acctId -> do
              markEmailVerifiedTx acctId now
              pure (Just acctId)
      case mAcctId of
        Nothing -> do
          flashError "Verification link is invalid or has expired."
          mPrincipal <- currentPrincipal
          case mPrincipal of
            Just _ -> redirectSeeOther webLinks.auth.verifyNotice
            Nothing -> redirectSeeOther webLinks.auth.loginPage
        Just acctId -> do
          let acctInt = fromSqlKey acctId
          case reqCtx.principal >>= (.principalAccountId) of
            Just currentAcct | currentAcct == acctInt -> do
              _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just acctInt))
              flashSuccess "Email address verified."
              redirectSeeOther (webLinks.posts.index Nothing Nothing)
            _ -> do
              flashSuccess "Email address verified. Please sign in."
              redirectSeeOther webLinks.auth.loginPage

resendVerifyEmail :: EmptyBody -> WebM BrowserAction
resendVerifyEmail _ = do
  principal <- requireAuthenticatedBrowser webLinks.auth.loginPage
  sent <- executeResendVerification principal
  if sent
    then do
      flashNotice "A fresh verification link has been sent to your email address."
      redirectSeeOther webLinks.auth.verifyNotice
    else do
      flashSuccess "Your email address is already verified."
      redirectSeeOther (webLinks.posts.index Nothing Nothing)

showForgotPassword :: WebM (Page "Auth/ForgotPassword" ForgotPasswordProps)
showForgotPassword = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  pure $
    page
      ForgotPasswordProps
        { submitUrl = webLinks.auth.forgotSubmit
        , loginUrl = webLinks.auth.loginPage
        }

submitForgotPassword :: ForgotPasswordInput -> WebM BrowserAction
submitForgotPassword rawInput = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  case validateForgotPasswordInput rawInput of
    Left fieldErrs -> do
      flashErrors fieldErrs
      flashOldInput (Map.singleton "email" rawInput.email)
      redirectSeeOther webLinks.auth.forgotPage
    Right validEmail -> do
      executeForgotPassword (unEmailAddress validEmail)
      flashNotice neutralForgotNotice
      redirectSeeOther webLinks.auth.forgotPage

showResetPassword :: Text -> WebM (Page "Auth/ResetPassword" ResetPasswordProps)
showResetPassword tokenParam = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  pure $
    page
      ResetPasswordProps
        { token = tokenParam
        , submitUrl = webLinks.auth.resetSubmit
        , loginUrl = webLinks.auth.loginPage
        }

submitResetPassword :: ResetPasswordInput -> WebM BrowserAction
submitResetPassword rawInput = do
  requireGuestBrowser (webLinks.posts.index Nothing Nothing)
  case validateResetPasswordInput rawInput of
    Left fieldErrs -> do
      flashErrors fieldErrs
      redirectSeeOther (webLinks.auth.resetPage rawInput.token)
    Right vr -> do
      ok <- executeResetPassword vr
      if ok
        then do
          reqCtx <- askRequestContext
          _ <- liftIO (rotateHandleSession reqCtx.sessionHandle Nothing)
          flashSuccess "Password updated. Please sign in."
          redirectSeeOther webLinks.auth.loginPage
        else do
          flashError "Password reset link is invalid or has expired."
          redirectSeeOther webLinks.auth.forgotPage

-- * Server HTML / HTMX Companion WebM handlers

readHtmlFlashBag :: RequestContext -> WebM (FlashBag, Text)
readHtmlFlashBag reqCtx =
  liftIO $
    if Wai.requestMethod reqCtx.rawRequest == methodHead
      then peekFlashBag reqCtx.sessionHandle
      else popFlashBag reqCtx.sessionHandle

htmlShowLogin :: StarterViewRuntime -> WebM HtmlResponse
htmlShowLogin viewRt = do
  reqCtx <- askRequestContext
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookies <- currentCookieHeaders
      let vm =
            LoginViewModel
              { emailText = fromMaybe "" (Map.lookup "email" bag.oldInput)
              , csrfToken = csrf
              , fieldErrors = flatFieldErrors bag
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookies
          (renderLoginPage (mkLayout "Sign in - Haskavel" viewRt bag) vm)
          (renderLoginFragment vm)

htmlSubmitLogin :: StarterViewRuntime -> WebM HtmlResponse
htmlSubmitLogin viewRt = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
          rawInput = decodeLoginForm form
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookies <- currentCookieHeaders
          pure (htmlCsrfFailure cookies)
        else case validateLoginInput rawInput of
          Left fieldErrs -> htmlLoginError viewRt rawInput.email fieldErrs
          Right vl -> do
            outcome <- executeLoginAttempt vl
            case outcome of
              LoginThrottled _ ->
                htmlLoginError viewRt rawInput.email (Map.singleton "email" neutralThrottleMessage)
              LoginInvalidCredentials ->
                htmlLoginError viewRt rawInput.email (Map.singleton "email" neutralLoginErrorMessage)
              LoginSucceeded acctKey _ -> do
                mIntended <- liftIO (popIntendedUrl reqCtx.sessionHandle)
                _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctKey)))
                cookies <- currentCookieHeaders
                let target =
                      fromMaybe
                        (webLinks.htmlPosts.index Nothing Nothing)
                        (mIntended >>= sanitizeIntendedUrl)
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies target)

htmlLoginError :: StarterViewRuntime -> Text -> Map Text Text -> WebM HtmlResponse
htmlLoginError viewRt emailVal fieldErrs = do
  reqCtx <- askRequestContext
  if reqCtx.isHtmxRequest
    then do
      cookies <- currentCookieHeaders
      let vm =
            LoginViewModel
              { emailText = emailVal
              , csrfToken = reqCtx.csrfToken
              , fieldErrors = fieldErrs
              , flashBanner = emptyFlashBanner
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure (renderHtmlResponse status422 cookies (renderLoginFragment vm))
    else do
      flashErrors fieldErrs
      flashOldInput (Map.singleton "email" emailVal)
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse False cookies webLinks.htmlAuth.loginPage)

htmlShowRegister :: StarterViewRuntime -> WebM HtmlResponse
htmlShowRegister viewRt = do
  reqCtx <- askRequestContext
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookies <- currentCookieHeaders
      let vm =
            RegisterViewModel
              { emailText = fromMaybe "" (Map.lookup "email" bag.oldInput)
              , displayNameText = fromMaybe "" (Map.lookup "displayName" bag.oldInput)
              , csrfToken = csrf
              , fieldErrors = flatFieldErrors bag
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookies
          (renderRegisterPage (mkLayout "Create account - Haskavel" viewRt bag) vm)
          (renderRegisterFragment vm)

htmlSubmitRegister :: StarterViewRuntime -> WebM HtmlResponse
htmlSubmitRegister viewRt = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
          rawInput = decodeRegisterForm form
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookies <- currentCookieHeaders
          pure (htmlCsrfFailure cookies)
        else case validateRegisterInput rawInput of
          Left fieldErrs -> htmlRegisterError viewRt rawInput fieldErrs
          Right vr -> do
            regRes <- executeRegistration vr
            case regRes of
              Left EmailAlreadyTaken ->
                htmlRegisterError
                  viewRt
                  rawInput
                  (Map.singleton "email" "An account with this email already exists.")
              Right acctId -> do
                _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctId)))
                flashNotice "Account created. Check your inbox to verify your email address."
                cookies <- currentCookieHeaders
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.verifyNotice)

htmlRegisterError :: StarterViewRuntime -> RegisterInput -> Map Text Text -> WebM HtmlResponse
htmlRegisterError viewRt rawInput fieldErrs = do
  reqCtx <- askRequestContext
  if reqCtx.isHtmxRequest
    then do
      cookies <- currentCookieHeaders
      let vm =
            RegisterViewModel
              { emailText = rawInput.email
              , displayNameText = rawInput.displayName
              , csrfToken = reqCtx.csrfToken
              , fieldErrors = fieldErrs
              , flashBanner = emptyFlashBanner
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure (renderHtmlResponse status422 cookies (renderRegisterFragment vm))
    else do
      flashErrors fieldErrs
      flashOldInput
        ( Map.fromList
            [ ("email", rawInput.email)
            , ("displayName", rawInput.displayName)
            ]
        )
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse False cookies webLinks.htmlAuth.registerPage)

htmlSubmitLogout :: WebM HtmlResponse
htmlSubmitLogout = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  rawBody <- liftIO (Wai.strictRequestBody rawReq)
  let form = parseUrlEncodedForm rawBody
  csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
  if not csrfOk
    then do
      cookies <- currentCookieHeaders
      pure (htmlCsrfFailure cookies)
    else do
      liftIO (revokeHandleSession reqCtx.sessionHandle)
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.loginPage)

htmlShowVerifyEmail :: StarterViewRuntime -> WebM HtmlResponse
htmlShowVerifyEmail viewRt = do
  reqCtx <- askRequestContext
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage webLinks.htmlAuth.verifyNotice
  case authChk of
    Left loginPath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies loginPath)
    Right principal -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookies <- currentCookieHeaders
      let vm =
            VerifyEmailViewModel
              { emailText = fromMaybe "" principal.principalEmail
              , displayNameText = fromMaybe "Author" principal.principalDisplayName
              , emailVerified = principal.principalEmailVerified
              , csrfToken = csrf
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmlResponse
          status200
          cookies
          (renderVerifyEmailPage (mkLayout "Verify email - Haskavel" viewRt bag) vm)

htmlConsumeVerifyEmail :: Text -> WebM HtmlResponse
htmlConsumeVerifyEmail rawToken = do
  rawReq <- askWaiRequest
  if Wai.requestMethod rawReq == methodHead
    then pure (renderHtmlResponse status405 [("Allow", "GET")] mempty)
    else do
      env <- askAppEnv
      reqCtx <- askRequestContext
      now <- liftIO env.clock.nowUtc
      let tokHash = hashTokenSha256 rawToken
      mAcctId <-
        liftApp . transaction_ $ do
          mConsumed <- consumeAuthTokenTx PurposeEmailVerification tokHash now
          case mConsumed of
            Nothing -> pure Nothing
            Just acctId -> do
              markEmailVerifiedTx acctId now
              pure (Just acctId)
      case mAcctId of
        Nothing -> do
          flashError "Verification link is invalid or has expired."
          cookies <- currentCookieHeaders
          mPrincipal <- currentPrincipal
          let target = maybe webLinks.htmlAuth.loginPage (const webLinks.htmlAuth.verifyNotice) mPrincipal
          pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies target)
        Just acctId -> do
          let acctInt = fromSqlKey acctId
          case reqCtx.principal >>= (.principalAccountId) of
            Just currentAcct | currentAcct == acctInt -> do
              _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just acctInt))
              flashSuccess "Email address verified."
              cookies <- currentCookieHeaders
              pure
                (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies (webLinks.htmlPosts.index Nothing Nothing))
            _ -> do
              flashSuccess "Email address verified. Please sign in."
              cookies <- currentCookieHeaders
              pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.loginPage)

htmlResendVerifyEmail :: WebM HtmlResponse
htmlResendVerifyEmail = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  authChk <- requireAuthenticatedWeb webLinks.htmlAuth.loginPage webLinks.htmlAuth.verifyNotice
  case authChk of
    Left loginPath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies loginPath)
    Right principal -> do
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookies <- currentCookieHeaders
          pure (htmlCsrfFailure cookies)
        else do
          sent <- executeResendVerification principal
          if sent
            then do
              flashNotice "A fresh verification link has been sent to your email address."
              cookies <- currentCookieHeaders
              pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.verifyNotice)
            else do
              flashSuccess "Your email address is already verified."
              cookies <- currentCookieHeaders
              pure
                (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies (webLinks.htmlPosts.index Nothing Nothing))

htmlShowForgotPassword :: StarterViewRuntime -> WebM HtmlResponse
htmlShowForgotPassword viewRt = do
  reqCtx <- askRequestContext
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookies <- currentCookieHeaders
      let vm =
            ForgotPasswordViewModel
              { emailText = fromMaybe "" (Map.lookup "email" bag.oldInput)
              , csrfToken = csrf
              , fieldErrors = flatFieldErrors bag
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookies
          (renderForgotPasswordPage (mkLayout "Forgot password - Haskavel" viewRt bag) vm)
          (renderForgotPasswordFragment vm)

htmlSubmitForgotPassword :: StarterViewRuntime -> WebM HtmlResponse
htmlSubmitForgotPassword viewRt = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
          rawInput = decodeForgotPasswordForm form
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookies <- currentCookieHeaders
          pure (htmlCsrfFailure cookies)
        else case validateForgotPasswordInput rawInput of
          Left fieldErrs ->
            if reqCtx.isHtmxRequest
              then do
                cookies <- currentCookieHeaders
                let vm =
                      ForgotPasswordViewModel
                        { emailText = rawInput.email
                        , csrfToken = reqCtx.csrfToken
                        , fieldErrors = fieldErrs
                        , flashBanner = emptyFlashBanner
                        , viteConfig = viewRt.viteConfig
                        , viteManifest = viewRt.viteManifest
                        }
                pure (renderHtmlResponse status422 cookies (renderForgotPasswordFragment vm))
              else do
                flashErrors fieldErrs
                flashOldInput (Map.singleton "email" rawInput.email)
                cookies <- currentCookieHeaders
                pure (htmxOrRedirectResponse False cookies webLinks.htmlAuth.forgotPage)
          Right validEmail -> do
            executeForgotPassword (unEmailAddress validEmail)
            flashNotice neutralForgotNotice
            cookies <- currentCookieHeaders
            pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.forgotPage)

htmlShowResetPassword :: StarterViewRuntime -> Text -> WebM HtmlResponse
htmlShowResetPassword viewRt tokenParam = do
  reqCtx <- askRequestContext
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      (bag, csrf) <- readHtmlFlashBag reqCtx
      cookies <- currentCookieHeaders
      let vm =
            ResetPasswordViewModel
              { tokenValue = tokenParam
              , csrfToken = csrf
              , fieldErrors = flatFieldErrors bag
              , flashBanner = flashBannerFromBag bag
              , viteConfig = viewRt.viteConfig
              , viteManifest = viewRt.viteManifest
              }
      pure $
        renderHtmxOrLayout
          reqCtx.isHtmxRequest
          status200
          cookies
          (renderResetPasswordPage (mkLayout "Reset password - Haskavel" viewRt bag) vm)
          (renderResetPasswordFragment vm)

htmlSubmitResetPassword :: StarterViewRuntime -> WebM HtmlResponse
htmlSubmitResetPassword viewRt = do
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  guestChk <- requireGuestWeb (webLinks.htmlPosts.index Nothing Nothing)
  case guestChk of
    Left homePath -> do
      cookies <- currentCookieHeaders
      pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies homePath)
    Right () -> do
      rawBody <- liftIO (Wai.strictRequestBody rawReq)
      let form = parseUrlEncodedForm rawBody
          rawInput = decodeResetPasswordForm form
      csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
      if not csrfOk
        then do
          cookies <- currentCookieHeaders
          pure (htmlCsrfFailure cookies)
        else case validateResetPasswordInput rawInput of
          Left fieldErrs ->
            if reqCtx.isHtmxRequest
              then do
                cookies <- currentCookieHeaders
                let vm =
                      ResetPasswordViewModel
                        { tokenValue = rawInput.token
                        , csrfToken = reqCtx.csrfToken
                        , fieldErrors = fieldErrs
                        , flashBanner = emptyFlashBanner
                        , viteConfig = viewRt.viteConfig
                        , viteManifest = viewRt.viteManifest
                        }
                pure (renderHtmlResponse status422 cookies (renderResetPasswordFragment vm))
              else do
                flashErrors fieldErrs
                cookies <- currentCookieHeaders
                pure (htmxOrRedirectResponse False cookies (webLinks.htmlAuth.resetPage rawInput.token))
          Right vr -> do
            ok <- executeResetPassword vr
            if ok
              then do
                _ <- liftIO (rotateHandleSession reqCtx.sessionHandle Nothing)
                flashSuccess "Password updated. Please sign in."
                cookies <- currentCookieHeaders
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.loginPage)
              else do
                flashError "Password reset link is invalid or has expired."
                cookies <- currentCookieHeaders
                pure (htmxOrRedirectResponse reqCtx.isHtmxRequest cookies webLinks.htmlAuth.forgotPage)

-- * JSON API WebM handlers

apiMe :: WebM (ViaContract CurrentUserDto)
apiMe = do
  principal <- requireAuthenticatedApi
  pure (ViaContract (currentUserDtoFromPrincipal principal))

apiLogin ::
  ViaContract LoginInput ->
  WebM
    ( Headers
        '[ ServantApi.Header "Set-Cookie" Text
         , ServantApi.Header "Set-Cookie" Text
         ]
        (ViaContract CurrentUserDto)
    )
apiLogin (ViaContract rawInput) =
  case validateLoginInput rawInput of
    Left fieldErrs -> liftIO (throwIO (ValidationError fieldErrs))
    Right vl -> do
      reqCtx <- askRequestContext
      outcome <- executeLoginAttempt vl
      case outcome of
        LoginThrottled retryAfter ->
          liftIO (throwIO (TooManyRequestsError retryAfter neutralThrottleMessage))
        LoginInvalidCredentials ->
          liftIO (throwIO (UnauthorizedError neutralLoginErrorMessage))
        LoginSucceeded acctKey acctRec -> do
          rotated <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctKey)))
          cookieHdrs <- currentCookieHeaders
          let principal =
                accountRecordToPrincipal acctKey acctRec (Just rotated.activeSessionId.unSessionId)
              body = ViaContract (currentUserDtoFromPrincipal principal)
              cookieTexts = [TE.decodeUtf8Lenient v | (_, v) <- cookieHdrs]
          pure $
            case cookieTexts of
              [c1, c2] -> addHeader c1 (addHeader c2 body)
              [c1] -> addHeader c1 (noHeader body)
              _ -> noHeader (noHeader body)
