module Mail.Welcome (
  WelcomeMail (..),
  renderWelcomeMail,
  sendMailAfterCommit,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as T
import Laravel.Core.App (AppEnv (..), AppM)
import Laravel.Data (TxM, transaction)
import Laravel.Services (MailMessage (..), Mailer (..))
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H

data WelcomeMail = WelcomeMail
  { recipientEmail :: !Text
  , recipientName :: !Text
  , appName :: !Text
  }
  deriving stock (Eq, Show)

renderWelcomeMail :: WelcomeMail -> MailMessage
renderWelcomeMail m =
  let htmlDoc = H.docTypeHtml $ do
        H.body $ do
          H.h1 ("Welcome to " <> toHtml m.appName)
          H.p ("Hello " <> toHtml m.recipientName <> ",")
          H.p ("Your account on " <> toHtml m.appName <> " is ready.")
      textDoc =
        T.unlines
          [ "Hello " <> m.recipientName <> ","
          , ""
          , "Welcome to " <> m.appName <> ". Your account is ready."
          ]
   in MailMessage
        { mailTo = [m.recipientEmail]
        , mailFrom = Nothing
        , mailSubject = "Welcome to " <> m.appName
        , mailHtmlBody = renderHtml htmlDoc
        , mailTextBody = textDoc
        , mailIdempotencyKey = Nothing
        }

{- | Executes a TxM transaction and delivers outbound mail strictly AFTER
the transaction commits. If the transaction returns Left or rolls back,
zero emails are sent.
-}
sendMailAfterCommit :: TxM (Either e (a, [MailMessage])) -> AppM (Either e a)
sendMailAfterCommit txAction = do
  res <- transaction txAction
  case res of
    Left err -> pure (Left err)
    Right (val, messages) -> do
      mailer <- asks (.mailer)
      liftIO (traverse_ mailer.sendMail messages)
      pure (Right val)
