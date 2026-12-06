{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

module Haskavel.Views (
  -- * Legacy compatibility wrapper
  HtmlView (..),

  -- * Generic Shakespeare route rendering
  renderRouteWithQuery,
  renderAbsoluteRouteWithQuery,

  -- * Reusable layout, flash, and form view types
  FlashBanner (..),
  emptyFlashBanner,
  flashBannerFromBag,
  PageLayout (..),
  FieldSpec (..),

  -- * Reusable Blaze HTML form and security helpers
  csrfHiddenInput,
  methodOverrideInput,
  renderFlashAlertsHtml,
  renderFieldErrorHtml,

  -- * WAI / Servant HTML and HTMX response helpers
  HTML,
  HtmlResponse (..),
  hHxRequest,
  hHxRedirect,
  hHxReswap,
  renderHtmlResponse,
  renderHtmxOrLayout,
  htmxOrRedirectResponse,
  renderNotFoundHtmlResponse,

  -- * Re-exported Vite integration
  module Haskavel.Views.Vite,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Routing (HasRouteInventory (..), RouteMeta (..))
import Haskavel.Views.Vite
import Haskavel.Web.Session (FlashBag (..))
import Network.HTTP.Media ((//), (/:))
import Network.HTTP.Types (
  Header,
  HeaderName,
  Status,
  hContentType,
  hLocation,
  methodGet,
  methodHead,
  status200,
  status303,
  status404,
 )
import Network.HTTP.Types.URI (renderQueryText)
import Network.Wai qualified as Wai
import Servant.API (Accept (..), MimeRender (..), ReflectMethod (..), Verb)
import Servant.Server (HasServer (..))
import Servant.Server.Internal.Delayed (addMethodCheck, runAction)
import Servant.Server.Internal.DelayedIO (DelayedIO, delayedFail)
import Servant.Server.Internal.RouteResult (RouteResult (..))
import Servant.Server.Internal.Router (leafRouter)
import Servant.Server.Internal.ServerError (err405)
import Text.Blaze.Html (Html, toHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (Render)

newtype HtmlView = HtmlView
  { renderHtmlView :: Html
  }

{- | Turns any pure (route -> Text) path function into Shakespeare's generic
Render route (`route -> [(Text, Text)] -> Text`), appending RFC 3986
percent-encoded query parameters when non-empty.
-}
renderRouteWithQuery :: (r -> Text) -> Render r
renderRouteWithQuery basePath r [] = basePath r
renderRouteWithQuery basePath r queryItems =
  let pairs = [(k, Just v) | (k, v) <- queryItems]
      queryBytes = LBS.toStrict (Builder.toLazyByteString (renderQueryText True pairs))
   in basePath r <> TE.decodeUtf8Lenient queryBytes

-- | Same as renderRouteWithQuery prefixed with an absolute origin (reused by mail).
renderAbsoluteRouteWithQuery :: Text -> (r -> Text) -> Render r
renderAbsoluteRouteWithQuery baseOrigin basePath r queryItems =
  T.dropWhileEnd (== '/') baseOrigin <> renderRouteWithQuery basePath r queryItems

data FlashBanner = FlashBanner
  { flashSuccessText :: !(Maybe Text)
  , flashNoticeText :: !(Maybe Text)
  , flashErrorText :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

emptyFlashBanner :: FlashBanner
emptyFlashBanner =
  FlashBanner
    { flashSuccessText = Nothing
    , flashNoticeText = Nothing
    , flashErrorText = Nothing
    }

flashBannerFromBag :: FlashBag -> FlashBanner
flashBannerFromBag bag =
  FlashBanner
    { flashSuccessText = bag.flashSuccess
    , flashNoticeText = bag.flashNotice
    , flashErrorText = bag.flashError
    }

data PageLayout = PageLayout
  { pageTitle :: !Text
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  , flashBanner :: !FlashBanner
  }
  deriving stock (Eq, Show)

data FieldSpec = FieldSpec
  { fieldId :: !Text
  , fieldName :: !Text
  , fieldLabel :: !Text
  , fieldValue :: !Text
  , fieldType :: !Text
  , fieldError :: !(Maybe Text)
  , fieldRequired :: !Bool
  , fieldHelp :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

csrfHiddenInput :: Text -> Html
csrfHiddenInput token =
  H.input H.! A.type_ "hidden" H.! A.name "_token" H.! A.value (H.toValue token)

methodOverrideInput :: Text -> Html
methodOverrideInput verb =
  H.input H.! A.type_ "hidden" H.! A.name "_method" H.! A.value (H.toValue verb)

renderFlashAlertsHtml :: FlashBanner -> Html
renderFlashAlertsHtml fb = do
  maybe
    mempty
    ( \msg ->
        H.div H.! A.class_ "lh-flash lh-flash-ok" H.! H.customAttribute "role" "status" $
          toHtml msg
    )
    fb.flashSuccessText
  maybe
    mempty
    ( \msg ->
        H.div H.! A.class_ "lh-flash lh-flash-notice" H.! H.customAttribute "role" "status" $
          toHtml msg
    )
    fb.flashNoticeText
  maybe
    mempty
    ( \msg ->
        H.div H.! A.class_ "lh-flash lh-flash-err" H.! H.customAttribute "role" "alert" $
          toHtml msg
    )
    fb.flashErrorText

renderFieldErrorHtml :: Text -> Maybe Text -> Html
renderFieldErrorHtml errId =
  maybe
    mempty
    ( \errTxt ->
        H.p
          H.! A.id (H.toValue errId)
          H.! A.class_ "lh-error"
          H.! H.customAttribute "role" "alert"
          $ toHtml errTxt
    )

data HTML

instance Accept HTML where
  contentType _ = "text" // "html" /: ("charset", "utf-8")

data HtmlResponse = HtmlResponse
  { htmlStatus :: !Status
  , htmlHeaders :: ![Header]
  , htmlBody :: !LazyByteString
  }
  deriving stock (Eq, Show)

instance MimeRender HTML HtmlResponse where
  mimeRender _ = (.htmlBody)

hHxRequest, hHxRedirect, hHxReswap :: HeaderName
hHxRequest = "HX-Request"
hHxRedirect = "HX-Redirect"
hHxReswap = "HX-Reswap"

renderHtmlResponse :: Status -> [Header] -> Html -> HtmlResponse
renderHtmlResponse st extraHdrs htmlDoc =
  HtmlResponse
    { htmlStatus = st
    , htmlHeaders = ensureHtmlContentType extraHdrs
    , htmlBody = renderHtml htmlDoc
    }

{- | Renders a full HTML document for ordinary browser requests, or a bare HTML
fragment without an outer layout when RequestContext.isHtmxRequest is True.
-}
renderHtmxOrLayout :: Bool -> Status -> [Header] -> Html -> Html -> HtmlResponse
renderHtmxOrLayout isHtmx st extraHdrs fullDoc bareFragment =
  renderHtmlResponse st extraHdrs (if isHtmx then bareFragment else fullDoc)

{- | On a valid mutation:
  * If isHtmxRequest is True: returns 200 OK with HX-Redirect and session cookies.
  * If isHtmxRequest is False: returns 303 See Other with Location and session cookies.
-}
htmxOrRedirectResponse :: Bool -> [Header] -> Text -> HtmlResponse
htmxOrRedirectResponse isHtmx cookieHdrs locationUrl =
  if isHtmx
    then
      HtmlResponse
        { htmlStatus = status200
        , htmlHeaders =
            (hContentType, "text/html; charset=utf-8")
              : (hHxRedirect, TE.encodeUtf8 locationUrl)
              : cookieHdrs
        , htmlBody = LBS.empty
        }
    else
      HtmlResponse
        { htmlStatus = status303
        , htmlHeaders = (hLocation, TE.encodeUtf8 locationUrl) : cookieHdrs
        , htmlBody = LBS.empty
        }

renderNotFoundHtmlResponse :: Bool -> [Header] -> Html -> Html -> HtmlResponse
renderNotFoundHtmlResponse isHtmx extraHdrs fullDoc bareFragment =
  renderHtmxOrLayout isHtmx status404 extraHdrs fullDoc bareFragment

ensureHtmlContentType :: [Header] -> [Header]
ensureHtmlContentType hdrs =
  case lookup hContentType hdrs of
    Just _ -> hdrs
    Nothing -> (hContentType, "text/html; charset=utf-8") : hdrs

-- | Non-orphan HasRouteInventory instance tagging HTML companion routes cleanly.
instance ReflectMethod method => HasRouteInventory (Verb method status '[HTML] HtmlResponse) where
  routeInventory _ =
    let m = TE.decodeUtf8Lenient (reflectMethod (Proxy @method))
        surface = if m == "GET" then "html:page" else "html:form"
     in [ RouteMeta
            { routeMethod = m
            , routeSegments = []
            , routeQueryParams = []
            , routeNameParts = []
            , routeSurface = surface
            , routeAccess = "undeclared"
            , inertiaComponent = Nothing
            , requestContract = Nothing
            , responseContract = Just "HtmlResponse"
            }
        ]

methodGate :: [ByteString] -> Wai.Request -> DelayedIO ()
methodGate allowed req =
  if Wai.requestMethod req `elem` allowed then pure () else delayedFail err405

{- | Non-orphan overlapping HasServer instance for HTML companion endpoints that
preserves custom HTTP statuses (200, 303, 404, 419, 422) and response headers
(Set-Cookie, Location, HX-Redirect).
-}
instance
  {-# OVERLAPPING #-}
  ReflectMethod method =>
  HasServer (Verb method status '[HTML] HtmlResponse) ctx
  where
  type ServerT (Verb method status '[HTML] HtmlResponse) m = m HtmlResponse
  hoistServerWithContext _ _ nt action = nt action
  route Proxy _ delayed = leafRouter $ \env req respond ->
    let declaredMethod = reflectMethod (Proxy @method)
        allowed =
          if declaredMethod == methodGet
            then [methodGet, methodHead]
            else [declaredMethod]
        checked = addMethodCheck delayed (methodGate allowed req)
        toWai resp =
          let body = if Wai.requestMethod req == methodHead then LBS.empty else resp.htmlBody
           in Wai.responseLBS resp.htmlStatus resp.htmlHeaders body
     in runAction (fmap (fmap toWai) checked) env req respond Route
