module Mail.ResetPassword (
  ResetPasswordMail (..),
  renderResetPasswordMail,
) where

import Data.Text (Text)
import Data.Text qualified as T
import Laravel.Services (MailMessage (..))
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

data ResetPasswordMail = ResetPasswordMail
  { recipientEmail :: !Text
  , recipientName :: !Text
  , resetUrl :: !Text
  , expiresInMinutes :: !Int
  }
  deriving stock (Eq, Show)

renderResetPasswordMail :: ResetPasswordMail -> MailMessage
renderResetPasswordMail m =
  let htmlDoc = H.docTypeHtml $ do
        H.body $ do
          H.h1 "Reset your password"
          H.p ("Hello " <> toHtml m.recipientName <> ",")
          H.p "We received a request to reset your password. Use the single-use link below:"
          H.p $
            H.a H.! A.href (H.toValue m.resetUrl) $
              toHtml m.resetUrl
          H.p ("This reset link expires in " <> toHtml (show m.expiresInMinutes) <> " minutes.")
      textDoc =
        T.unlines
          [ "Hello " <> m.recipientName <> ","
          , ""
          , "We received a request to reset your password. Use the single-use link below:"
          , m.resetUrl
          , ""
          , "This reset link expires in " <> T.pack (show m.expiresInMinutes) <> " minutes."
          ]
   in MailMessage
        { mailTo = [m.recipientEmail]
        , mailFrom = Nothing
        , mailSubject = "Reset your password"
        , mailHtmlBody = renderHtml htmlDoc
        , mailTextBody = textDoc
        , mailIdempotencyKey = Nothing
        }
