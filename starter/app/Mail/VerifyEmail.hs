{-# LANGUAGE TemplateHaskell #-}

module Mail.VerifyEmail (
  VerifyEmailMail (..),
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

data VerifyEmailMail = VerifyEmailMail
  { recipientAddress :: !MailAddress
  , recipientName :: !Text
  , verificationToken :: !Text
  , expiresAt :: !UTCTime
  , tokenId :: !Text
  }
  deriving stock (Eq, Show)

instance Mailable VerifyEmailMail where
  renderMailable ctx m =
    let subject = "Verify your email address"
        expiresIso = formatUtcIso8601 m.expiresAt
     in MailMessage
          { mailTo = [unMailAddress m.recipientAddress]
          , mailFrom = defaultSenderHeader ctx
          , mailSubject = subject
          , mailHtmlBody =
              renderStarterMailHtml ctx subject ($(hamletFile "resources/mail/verify-email.hamlet"))
          , mailTextBody =
              renderStarterMailText ctx ($(textFile "resources/mail/verify-email.txt"))
          , mailIdempotencyKey = Just ("auth.verify-email:" <> m.tokenId)
          }
