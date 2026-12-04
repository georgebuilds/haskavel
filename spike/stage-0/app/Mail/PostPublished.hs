{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Mail.PostPublished
  ( PostPublishedMailView (..)
  , RenderedMail (..)
  , sanitizeHeaderLine
  , renderPostPublishedMail
  , renderPostPublishedMailEngineB
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TB
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Domain.Posts (PostId, PostTitle, UserId, unPostTitle)
import Framework.Web.View (AppRoute (..), renderAbsoluteAppRoute)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Hamlet (hamletFile)
import Text.Shakespeare.Text (textFile)
#ifdef WITH_HSX
import IHP.HSX.QQ (hsx)
import IHP.HSX.ToHtml ()
#else
import Text.Blaze.Html (toHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
#endif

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

-- | Strips CR and LF characters from email header values (`To`, `Subject`, `X-Idempotency-Key`)
-- so untrusted display strings cannot inject extra SMTP headers.
sanitizeHeaderLine :: Text -> Text
sanitizeHeaderLine = T.filter (\c -> c /= '\r' && c /= '\n')

renderPostPublishedMail :: PostPublishedMailView -> RenderedMail
renderPostPublishedMail vm =
  let titleStr = unPostTitle vm.postTitle
      publishedIso = T.pack (iso8601Show vm.publishedAt)
      absRender = renderAbsoluteAppRoute vm.appBaseUrl
      htmlBytes = renderHtml ($(hamletFile "resources/views/mail/post-published.hamlet") absRender)
      txtBody = TL.toStrict (TB.toLazyText ($(textFile "resources/views/mail/post-published.txt") absRender))
   in RenderedMail
        { mailTo = sanitizeHeaderLine vm.recipientEmail
        , mailSubject = sanitizeHeaderLine ("Published: " <> titleStr)
        , mailHtmlBody = htmlBytes
        , mailTextBody = txtBody
        , mailIdempotencyKey = sanitizeHeaderLine vm.idempotencyKey
        }

renderPostPublishedMailEngineB :: PostPublishedMailView -> RenderedMail
renderPostPublishedMailEngineB vm =
  let baseMail = renderPostPublishedMail vm
      titleStr = unPostTitle vm.postTitle
      publishedIso = T.pack (iso8601Show vm.publishedAt)
      editUrl = renderAbsoluteAppRoute vm.appBaseUrl (RoutePostEdit vm.postId) []
#ifdef WITH_HSX
      renderSub s = [hsx|<blockquote>{s}</blockquote>|]
      htmlB =
        renderHtml
          [hsx|
            <!DOCTYPE html>
            <html lang="en">
              <head><meta charset="utf-8" /><title>Published: {titleStr}</title></head>
              <body style="font-family: sans-serif; line-height: 1.5;">
                <p>Hello {vm.recipientName},</p>
                <p>Your post <strong>{titleStr}</strong> was published at {publishedIso}.</p>
                {maybe mempty renderSub vm.postSubtitle}
                <p><a href={editUrl}>Review published post in Editorial Console</a></p>
                <hr />
                <p style="font-size: 12px;">Notification reference: {vm.idempotencyKey} (schema v{vm.payloadVersion})</p>
              </body>
            </html>
          |]
#else
      htmlB = renderHtml $ H.docTypeHtml H.! A.lang "en" $ do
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
#endif
   in baseMail { mailHtmlBody = htmlB }
