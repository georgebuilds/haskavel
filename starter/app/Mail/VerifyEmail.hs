module Mail.VerifyEmail (
  VerifyEmailMail (..),
  renderVerifyEmailMail,
) where

import Data.Text (Text)
import Data.Text qualified as T
import Laravel.Services (MailMessage (..))
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

data VerifyEmailMail = VerifyEmailMail
  { recipientEmail :: !Text
  , recipientName :: !Text
  , verificationUrl :: !Text
  , expiresInMinutes :: !Int
  }
  deriving stock (Eq, Show)

renderVerifyEmailMail :: VerifyEmailMail -> MailMessage
renderVerifyEmailMail m =
  let htmlDoc = H.docTypeHtml $ do
        H.body $ do
          H.h1 "Verify your email address"
          H.p ("Hello " <> toHtml m.recipientName <> ",")
          H.p "Please confirm your email address by visiting the link below:"
          H.p $
            H.a H.! A.href (H.toValue m.verificationUrl) $
              toHtml m.verificationUrl
          H.p ("This verification link expires in " <> toHtml (show m.expiresInMinutes) <> " minutes.")
      textDoc =
        T.unlines
          [ "Hello " <> m.recipientName <> ","
          , ""
          , "Please confirm your email address by visiting:"
          , m.verificationUrl
          , ""
          , "This verification link expires in " <> T.pack (show m.expiresInMinutes) <> " minutes."
          ]
   in MailMessage
        { mailTo = [m.recipientEmail]
        , mailFrom = Nothing
        , mailSubject = "Verify your email address"
        , mailHtmlBody = renderHtml htmlDoc
        , mailTextBody = textDoc
        , mailIdempotencyKey = Nothing
        }
