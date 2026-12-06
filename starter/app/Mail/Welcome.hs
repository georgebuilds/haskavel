{-# LANGUAGE TemplateHaskell #-}

module Mail.Welcome (
  WelcomeMail (..),
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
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
  renderStarterMailHtml,
  renderStarterMailText,
 )
import Text.Hamlet (hamletFile)
import Text.Shakespeare.Text (textFile)

data WelcomeMail = WelcomeMail
  { recipientAddress :: !MailAddress
  , recipientName :: !Text
  , accountId :: !Int64
  }
  deriving stock (Eq, Show)

instance Mailable WelcomeMail where
  renderMailable ctx m =
    let subject = "Welcome to " <> ctx.appName
     in MailMessage
          { mailTo = [unMailAddress m.recipientAddress]
          , mailFrom = defaultSenderHeader ctx
          , mailSubject = subject
          , mailHtmlBody =
              renderStarterMailHtml ctx subject ($(hamletFile "resources/mail/welcome.hamlet"))
          , mailTextBody =
              renderStarterMailText ctx ($(textFile "resources/mail/welcome.txt"))
          , mailIdempotencyKey = Just ("auth.welcome:" <> T.pack (show m.accountId))
          }
