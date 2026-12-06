{-# LANGUAGE TemplateHaskell #-}

module Mail.Layout (
  MailRoute (..),
  starterMailRoutePath,
  defaultSenderHeader,
  formatUtcIso8601,
  renderStarterMailHtml,
  renderStarterMailText,
) where

import Data.ByteString.Lazy (LazyByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy.Builder qualified as TB
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Domain.Posts (PostId)
import Haskavel.Mail (
  MailRenderContext (..),
  formatNamedAddress,
  mailUrlRenderer,
  renderHtmlMail,
  renderTextUrlMail,
  unMailAddress,
 )
import Routes.Web (AuthWebRoutes (..), PostsWebRoutes (..), WebRoutes (..), webLinks)
import Text.Hamlet (HtmlUrl, hamletFile)
import Text.Shakespeare.Text (textFile)

{- | Closed set of typed application destinations reachable from starter emails.
Origins come from MailRenderContext.appBaseUrl rather than hard-coded localhost.
-}
data MailRoute
  = MailRoutePostsIndex
  | MailRoutePostEdit !PostId
  | MailRouteVerifyEmail !Text
  | MailRouteResetPassword !Text
  deriving stock (Eq, Show)

starterMailRoutePath :: MailRoute -> Text
starterMailRoutePath route =
  case route of
    MailRoutePostsIndex -> webLinks.posts.index Nothing Nothing
    MailRoutePostEdit pid -> webLinks.posts.edit pid
    MailRouteVerifyEmail token -> webLinks.auth.verifyConsume token
    MailRouteResetPassword token -> webLinks.auth.resetPage token

defaultSenderHeader :: MailRenderContext -> Maybe Text
defaultSenderHeader ctx =
  case formatNamedAddress ctx.defaultFromName ctx.defaultFromAddress of
    Right formatted -> Just formatted
    Left _ -> Just (unMailAddress ctx.defaultFromAddress)

formatUtcIso8601 :: UTCTime -> Text
formatUtcIso8601 = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

{- | Wraps an inner Hamlet HtmlUrl body inside starter/resources/mail/layout.hamlet
and renders UTF-8 HTML with automatic escaping on every #{...} interpolation.
-}
renderStarterMailHtml :: MailRenderContext -> Text -> HtmlUrl MailRoute -> LazyByteString
renderStarterMailHtml ctx heading innerBody =
  let appTitle = ctx.appName
      urlRender = mailUrlRenderer ctx starterMailRoutePath
   in renderHtmlMail ($(hamletFile "resources/mail/layout.hamlet")) urlRender

{- | Evaluates a Shakespeare plain-text template and wraps it with the shared
starter/resources/mail/layout.txt footer using the same typed URL renderer.
-}
renderStarterMailText ::
  MailRenderContext ->
  ((MailRoute -> [(Text, Text)] -> Text) -> TB.Builder) ->
  Text
renderStarterMailText ctx tpl =
  let appTitle = ctx.appName
      urlRender = mailUrlRenderer ctx starterMailRoutePath
      innerBodyText = renderTextUrlMail tpl urlRender
   in renderTextUrlMail ($(textFile "resources/mail/layout.txt")) urlRender
