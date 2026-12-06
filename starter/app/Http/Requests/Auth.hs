{-# LANGUAGE DerivingVia #-}

module Http.Requests.Auth (
  EmptyBody (..),
  RegisterInput (..),
  LoginInput (..),
  ForgotPasswordInput (..),
  ResetPasswordInput (..),
  LoginProps (..),
  RegisterProps (..),
  ForgotPasswordProps (..),
  ResetPasswordProps (..),
  VerifyEmailProps (..),
  CurrentUserDto (..),
  ValidatedRegister (..),
  ValidatedLogin (..),
  ValidatedReset (..),
  validateRegisterInput,
  validateLoginInput,
  validateForgotPasswordInput,
  validateResetPasswordInput,
  decodeRegisterForm,
  decodeLoginForm,
  decodeForgotPasswordForm,
  decodeResetPasswordForm,
  currentUserDtoFromPrincipal,
  authExtraDecls,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Accounts (
  DisplayName,
  DisplayNameError (..),
  EmailAddress,
  EmailError (..),
  PasswordPolicyError (..),
  PlainPassword,
  maxPasswordBytes,
  minPasswordLength,
  mkDisplayName,
  mkEmailAddress,
  mkPlainPassword,
  unPlainPassword,
 )
import Haskavel.Auth (Principal (..))
import Haskavel.Contract (
  HasContract (..),
  TsDecl,
  ViaContract (..),
  boolContract,
  contractDeclsOf,
  listContract,
  nullableField,
  objectContract,
  reqField,
  textContract,
 )

data EmptyBody = EmptyBody
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract EmptyBody)

instance HasContract EmptyBody where
  contract = objectContract "EmptyBody" (pure EmptyBody)

data RegisterInput = RegisterInput
  { email :: !Text
  , displayName :: !Text
  , password :: !Text
  , passwordConfirmation :: !Text
  }
  deriving stock (Eq)
  deriving (ToJSON, FromJSON) via (ViaContract RegisterInput)

instance Show RegisterInput where
  showsPrec d inp =
    showParen (d > 10) $
      showString "RegisterInput {email = "
        . shows inp.email
        . showString ", displayName = "
        . shows inp.displayName
        . showString ", password = <REDACTED>, passwordConfirmation = <REDACTED>}"

instance HasContract RegisterInput where
  contract =
    objectContract "RegisterInput" $
      RegisterInput
        <$> reqField "email" (.email) textContract
        <*> reqField "displayName" (.displayName) textContract
        <*> reqField "password" (.password) textContract
        <*> reqField "passwordConfirmation" (.passwordConfirmation) textContract

data LoginInput = LoginInput
  { email :: !Text
  , password :: !Text
  }
  deriving stock (Eq)
  deriving (ToJSON, FromJSON) via (ViaContract LoginInput)

instance Show LoginInput where
  showsPrec d inp =
    showParen (d > 10) $
      showString "LoginInput {email = "
        . shows inp.email
        . showString ", password = <REDACTED>}"

instance HasContract LoginInput where
  contract =
    objectContract "LoginInput" $
      LoginInput
        <$> reqField "email" (.email) textContract
        <*> reqField "password" (.password) textContract

newtype ForgotPasswordInput = ForgotPasswordInput
  { email :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract ForgotPasswordInput)

instance HasContract ForgotPasswordInput where
  contract =
    objectContract "ForgotPasswordInput" $
      ForgotPasswordInput
        <$> reqField "email" (.email) textContract

data ResetPasswordInput = ResetPasswordInput
  { token :: !Text
  , password :: !Text
  , passwordConfirmation :: !Text
  }
  deriving stock (Eq)
  deriving (ToJSON, FromJSON) via (ViaContract ResetPasswordInput)

instance Show ResetPasswordInput where
  showsPrec _ _ =
    showString
      "ResetPasswordInput {token = <REDACTED>, password = <REDACTED>, passwordConfirmation = <REDACTED>}"

instance HasContract ResetPasswordInput where
  contract =
    objectContract "ResetPasswordInput" $
      ResetPasswordInput
        <$> reqField "token" (.token) textContract
        <*> reqField "password" (.password) textContract
        <*> reqField "passwordConfirmation" (.passwordConfirmation) textContract

data LoginProps = LoginProps
  { submitUrl :: !Text
  , registerUrl :: !Text
  , forgotPasswordUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract LoginProps)

instance HasContract LoginProps where
  contract =
    objectContract "LoginProps" $
      LoginProps
        <$> reqField "submitUrl" (.submitUrl) textContract
        <*> reqField "registerUrl" (.registerUrl) textContract
        <*> reqField "forgotPasswordUrl" (.forgotPasswordUrl) textContract

data RegisterProps = RegisterProps
  { submitUrl :: !Text
  , loginUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract RegisterProps)

instance HasContract RegisterProps where
  contract =
    objectContract "RegisterProps" $
      RegisterProps
        <$> reqField "submitUrl" (.submitUrl) textContract
        <*> reqField "loginUrl" (.loginUrl) textContract

data ForgotPasswordProps = ForgotPasswordProps
  { submitUrl :: !Text
  , loginUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract ForgotPasswordProps)

instance HasContract ForgotPasswordProps where
  contract =
    objectContract "ForgotPasswordProps" $
      ForgotPasswordProps
        <$> reqField "submitUrl" (.submitUrl) textContract
        <*> reqField "loginUrl" (.loginUrl) textContract

data ResetPasswordProps = ResetPasswordProps
  { token :: !Text
  , submitUrl :: !Text
  , loginUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract ResetPasswordProps)

instance HasContract ResetPasswordProps where
  contract =
    objectContract "ResetPasswordProps" $
      ResetPasswordProps
        <$> reqField "token" (.token) textContract
        <*> reqField "submitUrl" (.submitUrl) textContract
        <*> reqField "loginUrl" (.loginUrl) textContract

data VerifyEmailProps = VerifyEmailProps
  { email :: !Text
  , verified :: !Bool
  , resendUrl :: !Text
  , logoutUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract VerifyEmailProps)

instance HasContract VerifyEmailProps where
  contract =
    objectContract "VerifyEmailProps" $
      VerifyEmailProps
        <$> reqField "email" (.email) textContract
        <*> reqField "verified" (.verified) boolContract
        <*> reqField "resendUrl" (.resendUrl) textContract
        <*> reqField "logoutUrl" (.logoutUrl) textContract

data CurrentUserDto = CurrentUserDto
  { id :: !Text
  , email :: !(Maybe Text)
  , displayName :: !(Maybe Text)
  , roles :: ![Text]
  , emailVerified :: !Bool
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract CurrentUserDto)

instance HasContract CurrentUserDto where
  contract =
    objectContract "CurrentUserDto" $
      CurrentUserDto
        <$> reqField "id" (.id) textContract
        <*> nullableField "email" (.email) textContract
        <*> nullableField "displayName" (.displayName) textContract
        <*> reqField "roles" (.roles) (listContract textContract)
        <*> reqField "emailVerified" (.emailVerified) boolContract

currentUserDtoFromPrincipal :: Principal -> CurrentUserDto
currentUserDtoFromPrincipal p =
  CurrentUserDto
    { id = p.principalId
    , email = p.principalEmail
    , displayName = p.principalDisplayName
    , roles = p.principalRoles
    , emailVerified = p.principalEmailVerified
    }

data ValidatedRegister = ValidatedRegister
  { validEmail :: !EmailAddress
  , validDisplayName :: !DisplayName
  , validPassword :: !PlainPassword
  }
  deriving stock (Eq, Show)

data ValidatedLogin = ValidatedLogin
  { validEmail :: !EmailAddress
  , validRawPassword :: !Text
  }
  deriving stock (Eq)

instance Show ValidatedLogin where
  showsPrec d vl =
    showParen (d > 10) $
      showString "ValidatedLogin {validEmail = "
        . shows vl.validEmail
        . showString ", validRawPassword = <REDACTED>}"

data ValidatedReset = ValidatedReset
  { validToken :: !Text
  , validPassword :: !PlainPassword
  }
  deriving stock (Eq, Show)

validateEmailField :: Text -> Either (Text, Text) EmailAddress
validateEmailField raw =
  case mkEmailAddress raw of
    Right addr -> Right addr
    Left EmailBlank -> Left ("email", "Email address is required.")
    Left EmailInvalidFormat -> Left ("email", "Enter a valid email address.")
    Left (EmailTooLong _) -> Left ("email", "Email address must be 254 characters or fewer.")

validateDisplayNameField :: Text -> Either (Text, Text) DisplayName
validateDisplayNameField raw =
  case mkDisplayName raw of
    Right name -> Right name
    Left DisplayNameBlank -> Left ("displayName", "Display name is required.")
    Left (DisplayNameTooLong _) -> Left ("displayName", "Display name must be 100 characters or fewer.")

validateNewPasswordField :: Text -> Either (Text, Text) PlainPassword
validateNewPasswordField raw =
  case mkPlainPassword raw of
    Right pwd -> Right pwd
    Left (PasswordTooShort _) ->
      Left ("password", "Password must be at least " <> T.pack (show minPasswordLength) <> " characters.")
    Left (PasswordTooLongBytes _) ->
      Left ("password", "Password must be " <> T.pack (show maxPasswordBytes) <> " bytes or fewer.")

validateConfirmationField :: Text -> Text -> Either (Text, Text) ()
validateConfirmationField pwd confirm
  | pwd == confirm = Right ()
  | otherwise = Left ("passwordConfirmation", "Password confirmation does not match.")

validateRegisterInput :: RegisterInput -> Either (Map Text Text) ValidatedRegister
validateRegisterInput inp =
  let emailChk = validateEmailField inp.email
      nameChk = validateDisplayNameField inp.displayName
      pwdChk = validateNewPasswordField inp.password
      confChk = validateConfirmationField inp.password inp.passwordConfirmation
      errs =
        Map.fromList $
          [e | Left e <- [emailChk]]
            <> [e | Left e <- [nameChk]]
            <> [e | Left e <- [pwdChk]]
            <> [e | Left e <- [confChk]]
   in case (emailChk, nameChk, pwdChk, confChk) of
        (Right em, Right dn, Right pw, Right ()) ->
          Right
            ValidatedRegister
              { validEmail = em
              , validDisplayName = dn
              , validPassword = pw
              }
        _ -> Left errs

validateLoginInput :: LoginInput -> Either (Map Text Text) ValidatedLogin
validateLoginInput inp =
  let emailChk = validateEmailField inp.email
      pwdChk =
        if T.null inp.password
          then Left ("password", "Password is required.")
          else Right inp.password
      errs =
        Map.fromList $
          [e | Left e <- [emailChk]]
            <> [e | Left e <- [pwdChk]]
   in case (emailChk, pwdChk) of
        (Right em, Right pw) ->
          Right ValidatedLogin {validEmail = em, validRawPassword = pw}
        _ -> Left errs

validateForgotPasswordInput :: ForgotPasswordInput -> Either (Map Text Text) EmailAddress
validateForgotPasswordInput inp =
  case validateEmailField inp.email of
    Right em -> Right em
    Left (k, v) -> Left (Map.singleton k v)

validateResetPasswordInput :: ResetPasswordInput -> Either (Map Text Text) ValidatedReset
validateResetPasswordInput inp =
  let tokTrim = T.strip inp.token
      tokChk =
        if T.null tokTrim
          then Left ("token", "Password reset token is required.")
          else Right tokTrim
      pwdChk = validateNewPasswordField inp.password
      confChk = validateConfirmationField inp.password inp.passwordConfirmation
      errs =
        Map.fromList $
          [e | Left e <- [tokChk]]
            <> [e | Left e <- [pwdChk]]
            <> [e | Left e <- [confChk]]
   in case (tokChk, pwdChk, confChk) of
        (Right tok, Right pw, Right ()) ->
          let !_ = unPlainPassword pw
           in Right ValidatedReset {validToken = tok, validPassword = pw}
        _ -> Left errs

decodeRegisterForm :: Map Text Text -> RegisterInput
decodeRegisterForm form =
  RegisterInput
    { email = fromMaybe "" (Map.lookup "email" form)
    , displayName = fromMaybe "" (Map.lookup "displayName" form)
    , password = fromMaybe "" (Map.lookup "password" form)
    , passwordConfirmation = fromMaybe "" (Map.lookup "passwordConfirmation" form)
    }

decodeLoginForm :: Map Text Text -> LoginInput
decodeLoginForm form =
  LoginInput
    { email = fromMaybe "" (Map.lookup "email" form)
    , password = fromMaybe "" (Map.lookup "password" form)
    }

decodeForgotPasswordForm :: Map Text Text -> ForgotPasswordInput
decodeForgotPasswordForm form =
  ForgotPasswordInput
    { email = fromMaybe "" (Map.lookup "email" form)
    }

decodeResetPasswordForm :: Map Text Text -> ResetPasswordInput
decodeResetPasswordForm form =
  ResetPasswordInput
    { token = fromMaybe "" (Map.lookup "token" form)
    , password = fromMaybe "" (Map.lookup "password" form)
    , passwordConfirmation = fromMaybe "" (Map.lookup "passwordConfirmation" form)
    }

authExtraDecls :: [TsDecl]
authExtraDecls =
  concat
    [ contractDeclsOf (Proxy @EmptyBody)
    , contractDeclsOf (Proxy @RegisterInput)
    , contractDeclsOf (Proxy @LoginInput)
    , contractDeclsOf (Proxy @ForgotPasswordInput)
    , contractDeclsOf (Proxy @ResetPasswordInput)
    , contractDeclsOf (Proxy @CurrentUserDto)
    ]
