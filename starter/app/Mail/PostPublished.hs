{-# LANGUAGE TemplateHaskell #-}

module Mail.PostPublished (
  PostPublishedMail (..),
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Domain.Posts (PostId)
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

data PostPublishedMail = PostPublishedMail
  { recipientAddress :: !MailAddress
  , recipientName :: !Text
  , postId :: !PostId
  , postTitle :: !Text
  , postSubtitle :: !(Maybe Text)
  , publishedAt :: !UTCTime
  , idempotencyKey :: !Text
  }
  deriving stock (Eq, Show)

instance Mailable PostPublishedMail where
  renderMailable ctx m =
    let subject = "Published: " <> m.postTitle
        publishedIso = formatUtcIso8601 m.publishedAt
        subtitleLine = maybe "" (\s -> "Subtitle: " <> s <> "\n") m.postSubtitle
     in MailMessage
          { mailTo = [unMailAddress m.recipientAddress]
          , mailFrom = defaultSenderHeader ctx
          , mailSubject = subject
          , mailHtmlBody =
              renderStarterMailHtml ctx subject ($(hamletFile "resources/mail/post-published.hamlet"))
          , mailTextBody =
              renderStarterMailText ctx ($(textFile "resources/mail/post-published.txt"))
          , mailIdempotencyKey = Just m.idempotencyKey
          }
