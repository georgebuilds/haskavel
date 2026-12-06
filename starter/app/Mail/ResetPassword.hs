{-# LANGUAGE TemplateHaskell #-}

module Mail.ResetPassword (
  ResetPasswordMail (..),
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Haskavel.Mail (
  MailAddress,
  MailMessage (..),
  MailRenderContext (..),
  Mailable (..),
  unMailAddress,
 )
import Mail.Layout (
  MailRoute (..),
  defaultSenderHeader,
  formatUtcIso8601,
  renderStarterMailHtml,
  renderStarterMailText,
 )
import Text.Hamlet (hamletFile)
import Text.Shakespeare.Text (textFile)

data ResetPasswordMail = ResetPasswordMail
  { recipientAddress :: !MailAddress
  , recipientName :: !Text
  , resetToken :: !Text
  , expiresAt :: !UTCTime
  , requestId :: !Text
  }
  deriving stock (Eq, Show)

instance Mailable ResetPasswordMail where
  renderMailable ctx m =
    let subject = "Reset your password"
        expiresIso = formatUtcIso8601 m.expiresAt
     in MailMessage
          { mailTo = [unMailAddress m.recipientAddress]
          , mailFrom = defaultSenderHeader ctx
          , mailSubject = subject
          , mailHtmlBody =
              renderStarterMailHtml ctx subject ($(hamletFile "resources/mail/reset-password.hamlet"))
          , mailTextBody =
              renderStarterMailText ctx ($(textFile "resources/mail/reset-password.txt"))
          , mailIdempotencyKey = Just ("auth.reset-password:" <> m.requestId)
          }
