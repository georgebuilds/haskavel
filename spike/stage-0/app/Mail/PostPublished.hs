module Mail.PostPublished
  ( PostPublishedMailView (..)
  , RenderedMail (..)
  , sanitizeHeaderLine
  , renderPostPublishedMail
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Domain.Posts (PostId (..), PostTitle, UserId, unPostTitle)
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

data PostPublishedMailView = PostPublishedMailView
  { postId            :: PostId
  , recipientUserId   :: UserId
  , publishedByUserId :: UserId
  , publishedAt       :: UTCTime
  , payloadVersion    :: Int
  , idempotencyKey    :: Text
  , recipientEmail    :: Text
  , recipientName     :: Text
  , postTitle         :: PostTitle
  , postSubtitle      :: Maybe Text
  , appBaseUrl        :: Text
  }
  deriving stock (Eq, Show)

data RenderedMail = RenderedMail
  { mailTo             :: Text
  , mailSubject        :: Text
  , mailHtmlBody       :: LazyByteString
  , mailTextBody       :: Text
  , mailIdempotencyKey :: Text
  }
  deriving stock (Eq, Show)

-- | Strips CR and LF characters from email header values so untrusted
-- display strings cannot inject SMTP headers.
sanitizeHeaderLine :: Text -> Text
sanitizeHeaderLine = T.filter (\c -> c /= '\r' && c /= '\n')

renderPostPublishedMail :: PostPublishedMailView -> RenderedMail
renderPostPublishedMail vm =
  let titleStr = unPostTitle vm.postTitle
      publishedIso = T.pack (iso8601Show vm.publishedAt)
      baseTrimmed = T.dropWhileEnd (== '/') vm.appBaseUrl
      editUrl = baseTrimmed <> "/posts/" <> T.pack (show vm.postId.unPostId) <> "/edit"
      htmlBytes = renderHtml $ H.docTypeHtml H.! A.lang "en" $ do
        H.head $ do
          H.meta H.! A.charset "utf-8"
          H.title $ "Published: " <> toHtml titleStr
        H.body H.! A.style "font-family: sans-serif; line-height: 1.5;" $ do
          H.p $ "Hello " <> toHtml vm.recipientName <> ","
          H.p $ do
            "Your post "
            H.strong (toHtml titleStr)
            " was published at " <> toHtml publishedIso <> "."
          maybe mempty (H.blockquote . toHtml) vm.postSubtitle
          H.p $ H.a H.! A.href (H.toValue editUrl) $ "Review published post in Editorial Console"
          H.hr
          H.p H.! A.style "font-size: 12px;" $
            "Notification reference: " <> toHtml vm.idempotencyKey <> " (schema v" <> toHtml (show vm.payloadVersion) <> ")"
      txtBody =
        T.unlines
          [ "Hello " <> vm.recipientName <> ","
          , ""
          , "Your post \"" <> titleStr <> "\" was published at " <> publishedIso <> "."
          , ""
          , "Review published post: " <> editUrl
          , "Notification reference: " <> vm.idempotencyKey <> " (schema v" <> T.pack (show vm.payloadVersion) <> ")"
          ]
   in RenderedMail
        { mailTo = sanitizeHeaderLine vm.recipientEmail
        , mailSubject = sanitizeHeaderLine ("Published: " <> titleStr)
        , mailHtmlBody = htmlBytes
        , mailTextBody = txtBody
        , mailIdempotencyKey = sanitizeHeaderLine vm.idempotencyKey
        }
