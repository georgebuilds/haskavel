module Domain.Accounts (
  EmailAddress,
  unEmailAddress,
  EmailError (..),
  mkEmailAddress,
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
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Laravel.Web.Session (sanitizeSafeRelativeUrl)

newtype EmailAddress = EmailAddress {unEmailAddress :: Text}
  deriving stock (Eq, Ord, Show)

unEmailAddress :: EmailAddress -> Text
unEmailAddress e = e.unEmailAddress

data EmailError
  = EmailBlank
  | EmailInvalidFormat
  | EmailTooLong !Int
  deriving stock (Eq, Show)

-- | Canonicalizes to stripped lowercase, rejects whitespace/newlines, and checks local@domain.tld structure.
mkEmailAddress :: Text -> Either EmailError EmailAddress
mkEmailAddress raw =
  let norm = T.toLower (T.strip raw)
   in if T.null norm
        then Left EmailBlank
        else
          if T.length norm > 254
            then Left (EmailTooLong (T.length norm))
            else case T.splitOn "@" norm of
              [localPart, domainPart]
                | not (T.null localPart)
                , not (T.null domainPart)
                , not (T.any (<= ' ') norm)
                , "." `T.isInfixOf` domainPart
                , not ("." `T.isPrefixOf` domainPart)
                , not ("." `T.isSuffixOf` domainPart) ->
                    Right (EmailAddress norm)
              _ -> Left EmailInvalidFormat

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
