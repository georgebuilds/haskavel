{-# LANGUAGE TemplateHaskell #-}

module Views.Auth (
  LoginViewModel (..),
  RegisterViewModel (..),
  ForgotPasswordViewModel (..),
  ResetPasswordViewModel (..),
  VerifyEmailViewModel (..),
  renderLoginPage,
  renderLoginFragment,
  renderRegisterPage,
  renderRegisterFragment,
  renderForgotPasswordPage,
  renderForgotPasswordFragment,
  renderResetPasswordPage,
  renderResetPasswordFragment,
  renderVerifyEmailPage,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Haskavel.Views (
  FieldSpec (..),
  FlashBanner,
  PageLayout (..),
  ViteConfig,
  ViteManifest,
  csrfHiddenInput,
 )
import Text.Blaze.Html (Html)
import Text.Hamlet (HtmlUrl, hamletFile)
import Views.Posts (fieldInputHamlet, layoutAppHamlet)
import Views.Routes (StarterRoute (..), renderStarterRoute)

data LoginViewModel = LoginViewModel
  { emailText :: !Text
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data RegisterViewModel = RegisterViewModel
  { emailText :: !Text
  , displayNameText :: !Text
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data ForgotPasswordViewModel = ForgotPasswordViewModel
  { emailText :: !Text
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data ResetPasswordViewModel = ResetPasswordViewModel
  { tokenValue :: !Text
  , csrfToken :: !Text
  , fieldErrors :: !(Map Text Text)
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

data VerifyEmailViewModel = VerifyEmailViewModel
  { emailText :: !Text
  , displayNameText :: !Text
  , emailVerified :: !Bool
  , csrfToken :: !Text
  , flashBanner :: !FlashBanner
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  }
  deriving stock (Eq, Show)

loginUrl :: LoginViewModel -> HtmlUrl StarterRoute
loginUrl viewModel =
  let emailField =
        FieldSpec
          { fieldId = "auth-login-email"
          , fieldName = "email"
          , fieldLabel = "Email address"
          , fieldValue = viewModel.emailText
          , fieldType = "email"
          , fieldError = Map.lookup "email" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
      passwordField =
        FieldSpec
          { fieldId = "auth-login-password"
          , fieldName = "password"
          , fieldLabel = "Password"
          , fieldValue = ""
          , fieldType = "password"
          , fieldError = Map.lookup "password" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
   in $(hamletFile "resources/views/auth/login.hamlet")

renderLoginFragment :: LoginViewModel -> Html
renderLoginFragment vm = loginUrl vm renderStarterRoute

renderLoginPage :: PageLayout -> LoginViewModel -> Html
renderLoginPage layout vm = layoutAppHamlet layout (loginUrl vm)

registerUrl :: RegisterViewModel -> HtmlUrl StarterRoute
registerUrl viewModel =
  let displayNameField =
        FieldSpec
          { fieldId = "auth-register-name"
          , fieldName = "displayName"
          , fieldLabel = "Display name"
          , fieldValue = viewModel.displayNameText
          , fieldType = "text"
          , fieldError = Map.lookup "displayName" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
      emailField =
        FieldSpec
          { fieldId = "auth-register-email"
          , fieldName = "email"
          , fieldLabel = "Email address"
          , fieldValue = viewModel.emailText
          , fieldType = "email"
          , fieldError = Map.lookup "email" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
      passwordField =
        FieldSpec
          { fieldId = "auth-register-password"
          , fieldName = "password"
          , fieldLabel = "Password"
          , fieldValue = ""
          , fieldType = "password"
          , fieldError = Map.lookup "password" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Just "Use at least 12 characters."
          }
      confirmField =
        FieldSpec
          { fieldId = "auth-register-confirm"
          , fieldName = "passwordConfirmation"
          , fieldLabel = "Confirm password"
          , fieldValue = ""
          , fieldType = "password"
          , fieldError = Map.lookup "passwordConfirmation" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
   in $(hamletFile "resources/views/auth/register.hamlet")

renderRegisterFragment :: RegisterViewModel -> Html
renderRegisterFragment vm = registerUrl vm renderStarterRoute

renderRegisterPage :: PageLayout -> RegisterViewModel -> Html
renderRegisterPage layout vm = layoutAppHamlet layout (registerUrl vm)

forgotPasswordUrl :: ForgotPasswordViewModel -> HtmlUrl StarterRoute
forgotPasswordUrl viewModel =
  let emailField =
        FieldSpec
          { fieldId = "auth-forgot-email"
          , fieldName = "email"
          , fieldLabel = "Email address"
          , fieldValue = viewModel.emailText
          , fieldType = "email"
          , fieldError = Map.lookup "email" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
   in $(hamletFile "resources/views/auth/forgot-password.hamlet")

renderForgotPasswordFragment :: ForgotPasswordViewModel -> Html
renderForgotPasswordFragment vm = forgotPasswordUrl vm renderStarterRoute

renderForgotPasswordPage :: PageLayout -> ForgotPasswordViewModel -> Html
renderForgotPasswordPage layout vm = layoutAppHamlet layout (forgotPasswordUrl vm)

resetPasswordUrl :: ResetPasswordViewModel -> HtmlUrl StarterRoute
resetPasswordUrl viewModel =
  let tokenError = Map.lookup "token" viewModel.fieldErrors
      passwordField =
        FieldSpec
          { fieldId = "auth-reset-password"
          , fieldName = "password"
          , fieldLabel = "New password"
          , fieldValue = ""
          , fieldType = "password"
          , fieldError = Map.lookup "password" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Just "Use at least 12 characters."
          }
      confirmField =
        FieldSpec
          { fieldId = "auth-reset-confirm"
          , fieldName = "passwordConfirmation"
          , fieldLabel = "Confirm new password"
          , fieldValue = ""
          , fieldType = "password"
          , fieldError = Map.lookup "passwordConfirmation" viewModel.fieldErrors
          , fieldRequired = True
          , fieldHelp = Nothing
          }
   in $(hamletFile "resources/views/auth/reset-password.hamlet")

renderResetPasswordFragment :: ResetPasswordViewModel -> Html
renderResetPasswordFragment vm = resetPasswordUrl vm renderStarterRoute

renderResetPasswordPage :: PageLayout -> ResetPasswordViewModel -> Html
renderResetPasswordPage layout vm = layoutAppHamlet layout (resetPasswordUrl vm)

verifyEmailUrl :: VerifyEmailViewModel -> HtmlUrl StarterRoute
verifyEmailUrl viewModel = $(hamletFile "resources/views/auth/verify-email.hamlet")

renderVerifyEmailPage :: PageLayout -> VerifyEmailViewModel -> Html
renderVerifyEmailPage layout vm = layoutAppHamlet layout (verifyEmailUrl vm)
