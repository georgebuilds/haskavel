module Domain.Accounts (
  EmailAddress,
  unEmailAddress,
  EmailError (..),
  maxEmailLength,
  mkEmailAddress,
  formatEmailError,
  validateEmailField,
  accountEmailUniqueRule,
  accountEmailUniqueRules,
  DisplayName,
  unDisplayName,
  DisplayNameError (..),
  mkDisplayName,
  PlainPassword,
  unPlainPassword,
  PasswordPolicyError (..),
  minPasswordLength,
  maxPasswordBytes,
  mkPlainPassword,
  sanitizeIntendedUrl,
) where

import Data.ByteString qualified as BS
import Data.Char (isAsciiLower, isControl, isDigit, isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Validation (
  ConstraintRule,
  FieldErrors,
  Validation,
  fromEitherField,
  uniqueConstraintRule,
 )
import Haskavel.Web.Session (sanitizeSafeRelativeUrl)

newtype EmailAddress = EmailAddress {unEmailAddress :: Text}
  deriving stock (Eq, Ord, Show)

unEmailAddress :: EmailAddress -> Text
unEmailAddress e = e.unEmailAddress

data EmailError
  = EmailBlank
  | EmailInvalidFormat
  | EmailTooLong !Int
  deriving stock (Eq, Show)

maxEmailLength :: Int
maxEmailLength = 254

{- | Canonicalizes to stripped lowercase, rejects whitespace/control characters,
and enforces local part 1..64 chars, valid dotted domain labels, and length <= 254.
-}
mkEmailAddress :: Text -> Either EmailError EmailAddress
mkEmailAddress raw =
  let normalized = T.toLower (T.strip raw)
      len = T.length normalized
   in if T.null normalized
        then Left EmailBlank
        else
          if len > maxEmailLength
            then Left (EmailTooLong len)
            else
              if T.any (\c -> isSpace c || isControl c) normalized
                then Left EmailInvalidFormat
                else case T.splitOn "@" normalized of
                  [localPart, domainPart]
                    | validLocalPart localPart
                    , validDomain domainPart ->
                        Right (EmailAddress normalized)
                  _ -> Left EmailInvalidFormat
  where
    validLocalPart lp =
      not (T.null lp)
        && T.length lp <= 64
        && not (T.isPrefixOf "." lp)
        && not (T.isSuffixOf "." lp)
        && not (".." `T.isInfixOf` lp)
        && T.all validLocalChar lp
    validLocalChar c =
      isAsciiLower c
        || isDigit c
        || c `elem` ("!#$%&'*+-/=?^_`{|}~." :: String)
    validDomain d =
      let labels = T.splitOn "." d
       in length labels >= 2
            && all (\lbl -> not (T.null lbl) && T.length lbl <= 63 && validLabel lbl) labels
    validLabel lbl =
      not (T.isPrefixOf "-" lbl)
        && not (T.isSuffixOf "-" lbl)
        && T.all (\c -> isAsciiLower c || isDigit c || c == '-') lbl

formatEmailError :: EmailError -> Text
formatEmailError EmailBlank = "Email address is required."
formatEmailError (EmailTooLong n) =
  "Email length ("
    <> T.pack (show n)
    <> ") exceeds maximum of "
    <> T.pack (show maxEmailLength)
    <> "."
formatEmailError EmailInvalidFormat = "Enter a valid email address."

validateEmailField :: Text -> Text -> Validation FieldErrors EmailAddress
validateEmailField fieldName = fromEitherField fieldName formatEmailError . mkEmailAddress

accountEmailUniqueRule :: ConstraintRule
accountEmailUniqueRule =
  uniqueConstraintRule
    "account_record_email_key"
    "email"
    "An account with this email address already exists."

accountEmailUniqueRules :: [ConstraintRule]
accountEmailUniqueRules =
  [ accountEmailUniqueRule
  , uniqueConstraintRule
      "account_record.email"
      "email"
      "An account with this email address already exists."
  ]

newtype DisplayName = DisplayName {unDisplayName :: Text}
  deriving stock (Eq, Ord, Show)

unDisplayName :: DisplayName -> Text
unDisplayName d = d.unDisplayName

data DisplayNameError
  = DisplayNameBlank
  | DisplayNameTooLong !Int
  deriving stock (Eq, Show)

mkDisplayName :: Text -> Either DisplayNameError DisplayName
mkDisplayName raw =
  let trimmed = T.strip raw
      len = T.length trimmed
   in if T.null trimmed
        then Left DisplayNameBlank
        else
          if len > 100
            then Left (DisplayNameTooLong len)
            else Right (DisplayName trimmed)

newtype PlainPassword = PlainPassword {unPlainPassword :: Text}
  deriving stock (Eq)

unPlainPassword :: PlainPassword -> Text
unPlainPassword p = p.unPlainPassword

instance Show PlainPassword where
  showsPrec _ _ = showString "<REDACTED:PlainPassword>"

data PasswordPolicyError
  = PasswordTooShort !Int
  | PasswordTooLongBytes !Int
  deriving stock (Eq, Show)

minPasswordLength :: Int
minPasswordLength = 12

-- | Bounds UTF-8 password length to 128 bytes to avoid Argon2 hashing DoS on giant payloads.
maxPasswordBytes :: Int
maxPasswordBytes = 128

mkPlainPassword :: Text -> Either PasswordPolicyError PlainPassword
mkPlainPassword raw
  | T.length raw < minPasswordLength = Left (PasswordTooShort (T.length raw))
  | BS.length (TE.encodeUtf8 raw) > maxPasswordBytes =
      Left (PasswordTooLongBytes (BS.length (TE.encodeUtf8 raw)))
  | otherwise = Right (PlainPassword raw)

{- | Accepts only safe relative paths starting with a single '/'.
Rejects protocol-relative URLs ("//evil.test"), backslashes ("/\\evil.test"),
control characters, and absolute origins ("https://evil.test").
-}
sanitizeIntendedUrl :: Text -> Maybe Text
sanitizeIntendedUrl = sanitizeSafeRelativeUrl
