{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Framework.Web.View
  ( AppRoute (..)
  , renderAppRoute
  , renderAbsoluteAppRoute
  , AssetEnv (..)
  , FlashBanner (..)
  , PageLayout (..)
  , FieldSpec (..)
  , viteHeadTags
  , csrfHiddenInput
  , methodOverrideInput
  , layoutAppHamlet
  , layoutAppEngineB
  , fieldInputHamlet
  , fieldInputEngineB
  , fieldTextareaHamlet
  , fieldTextareaEngineB
  , engineBLabel
  ) where

import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Domain.Posts (PostId (..))
import Network.HTTP.Types.URI (renderQueryText)
import Routes.Web (PostsWebRoutes (..), WebRoutes (..), webLinks)
import Text.Blaze.Html (Html)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (HtmlUrl, Render, hamletFile)
#ifdef WITH_HSX
import IHP.HSX.QQ (hsx)
import IHP.HSX.ToHtml ()
#else
import Text.Blaze.Html (toHtml)
#endif

-- | Application routes addressable from server-HTML templates and HTML emails.
-- Delegates path construction to Servant's `Routes.Web.webLinks` without Yesod.
data AppRoute
  = RoutePostsIndex
  | RoutePostEdit PostId
  | RoutePostUpdate PostId
  | RouteHtmlPostEdit PostId
  | RouteAsset Text
  deriving stock (Eq, Show)

baseRoutePath :: AppRoute -> Text
baseRoutePath route =
  case route of
    RoutePostsIndex        -> webLinks.posts.index
    RoutePostEdit postId   -> webLinks.posts.edit postId
    RoutePostUpdate postId -> webLinks.posts.update postId
    RouteHtmlPostEdit pid  -> "/html" <> webLinks.posts.edit pid
    RouteAsset relPath     -> "/assets/" <> T.dropWhile (== '/') relPath

-- | Generic Shakespeare `Render AppRoute` (`AppRoute -> [(Text, Text)] -> Text`).
-- Appends RFC 3986 percent-encoded query parameters when `@?{(route, params)}` is used.
renderAppRoute :: Render AppRoute
renderAppRoute route [] = baseRoutePath route
renderAppRoute route queryItems =
  let pairs = [(k, Just v) | (k, v) <- queryItems]
      queryBytes = LBS.toStrict (Builder.toLazyByteString (renderQueryText True pairs))
   in baseRoutePath route <> decodeUtf8 queryBytes

-- | Produces absolute URLs (e.g. "https://app.example.test/posts/42/edit") for HTML emails.
renderAbsoluteAppRoute :: Text -> Render AppRoute
renderAbsoluteAppRoute baseOrigin route queryItems =
  T.dropWhileEnd (== '/') baseOrigin <> renderAppRoute route queryItems

data AssetEnv
  = ViteDevServer Text
  | ViteManifest (Map Text (Text, [Text]))
  deriving stock (Eq, Show)

data FlashBanner = FlashBanner
  { flashSuccessText :: Maybe Text
  , flashErrorText   :: Maybe Text
  }
  deriving stock (Eq, Show)

data PageLayout = PageLayout
  { pageTitle   :: Text
  , assetEnv    :: AssetEnv
  , flashBanner :: FlashBanner
  }
  deriving stock (Eq, Show)

data FieldSpec = FieldSpec
  { fieldId       :: Text
  , fieldName     :: Text
  , fieldLabel    :: Text
  , fieldValue    :: Text
  , fieldType     :: Text
  , fieldError    :: Maybe Text
  , fieldRequired :: Bool
  , fieldHelp     :: Maybe Text
  }
  deriving stock (Eq, Show)

viteHeadTags :: AssetEnv -> Html
viteHeadTags env =
  case env of
    ViteDevServer origin -> do
      let base = T.dropWhileEnd (== '/') origin
      H.script H.! A.type_ "module" H.! A.src (H.toValue (base <> "/@vite/client")) $ mempty
      H.script H.! A.type_ "module" H.! A.src (H.toValue (base <> "/resources/js/app.ts")) $ mempty
    ViteManifest manifest ->
      case Map.lookup "resources/js/app.ts" manifest of
        Nothing -> mempty
        Just (jsFile, cssFiles) -> do
          mapM_ (\css -> H.link H.! A.rel "stylesheet" H.! A.href (H.toValue ("/build/" <> css))) cssFiles
          H.script H.! A.type_ "module" H.! A.src (H.toValue ("/build/" <> jsFile)) $ mempty

csrfHiddenInput :: Text -> Html
csrfHiddenInput token =
  H.input H.! A.type_ "hidden" H.! A.name "_token" H.! A.value (H.toValue token)

methodOverrideInput :: Text -> Html
methodOverrideInput verb =
  H.input H.! A.type_ "hidden" H.! A.name "_method" H.! A.value (H.toValue verb)

layoutAppHamlet :: PageLayout -> HtmlUrl AppRoute -> Html
layoutAppHamlet layout bodyUrl =
  let assetsHtml = viteHeadTags layout.assetEnv
   in $(hamletFile "resources/views/layouts/app.hamlet") renderAppRoute

fieldInputHamlet :: FieldSpec -> HtmlUrl AppRoute
fieldInputHamlet field =
  let hasError = isJust field.fieldError
      errId = field.fieldId <> "-error"
   in $(hamletFile "resources/views/partials/field-input.hamlet")

fieldTextareaHamlet :: Int -> FieldSpec -> HtmlUrl AppRoute
fieldTextareaHamlet rowsCount field =
  let hasError = isJust field.fieldError
      errId = field.fieldId <> "-error"
   in $(hamletFile "resources/views/partials/field-textarea.hamlet")

engineBLabel :: Text
#ifdef WITH_HSX
engineBLabel = "ihp-hsx"
#else
engineBLabel = "blaze-html"
#endif

layoutAppEngineB :: PageLayout -> Html -> Html
#ifdef WITH_HSX
layoutAppEngineB layout bodyHtml =
  [hsx|
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <meta charset="utf-8" />
        <meta name="viewport" content="width=device-width, initial-scale=1" />
        <title>{layout.pageTitle}</title>
        {viteHeadTags layout.assetEnv}
      </head>
      <body class="lh-shell">
        <header class="lh-topbar">
          <a class="lh-brand" href={renderAppRoute RoutePostsIndex []}>Editorial Console</a>
        </header>
        {renderFlashHsx layout.flashBanner}
        <main class="lh-main" id="main-content">{bodyHtml}</main>
      </body>
    </html>
  |]
  where
    renderFlashHsx :: FlashBanner -> Html
    renderFlashHsx fb =
      let renderOk msg = [hsx|<div class="lh-flash lh-flash-ok" role="status">{msg}</div>|]
          renderErr msg = [hsx|<div class="lh-flash lh-flash-err" role="alert">{msg}</div>|]
       in [hsx|
            {maybe mempty renderOk fb.flashSuccessText}
            {maybe mempty renderErr fb.flashErrorText}
          |]
#else
layoutAppEngineB layout bodyHtml = H.docTypeHtml H.! A.lang "en" $ do
  H.head $ do
    H.meta H.! A.charset "utf-8"
    H.meta H.! A.name "viewport" H.! A.content "width=device-width, initial-scale=1"
    H.title (toHtml layout.pageTitle)
    viteHeadTags layout.assetEnv
  H.body H.! A.class_ "lh-shell" $ do
    H.header H.! A.class_ "lh-topbar" $
      H.a H.! A.class_ "lh-brand" H.! A.href (H.toValue (renderAppRoute RoutePostsIndex [])) $ "Editorial Console"
    maybe mempty (\msg -> H.div H.! A.class_ "lh-flash lh-flash-ok" H.! H.customAttribute "role" "status" $ toHtml msg) layout.flashBanner.flashSuccessText
    maybe mempty (\msg -> H.div H.! A.class_ "lh-flash lh-flash-err" H.! H.customAttribute "role" "alert" $ toHtml msg) layout.flashBanner.flashErrorText
    H.main H.! A.class_ "lh-main" H.! A.id "main-content" $ bodyHtml
#endif

fieldInputEngineB :: FieldSpec -> Html
#ifdef WITH_HSX
fieldInputEngineB field =
  let errId = field.fieldId <> "-error"
      ariaInvalid :: Text
      ariaInvalid = if isJust field.fieldError then "true" else "false"
      ariaDesc :: Maybe Text
      ariaDesc = if isJust field.fieldError then Just errId else Nothing
      renderHelp h = [hsx|<p class="lh-help">{h}</p>|]
      renderErr e = [hsx|<p id={errId} class="lh-error" role="alert">{e}</p>|]
   in [hsx|
        <div class="lh-field">
          <label class="lh-label" for={field.fieldId}>{field.fieldLabel}</label>
          <input
            id={field.fieldId}
            name={field.fieldName}
            type={field.fieldType}
            value={field.fieldValue}
            required={field.fieldRequired}
            aria-invalid={ariaInvalid}
            aria-describedby={ariaDesc}
          />
          {maybe mempty renderHelp field.fieldHelp}
          {maybe mempty renderErr field.fieldError}
        </div>
      |]
#else
fieldInputEngineB field =
  let errId = field.fieldId <> "-error"
      applyReq el = if field.fieldRequired then el H.! A.required "required" else el
      applyErr el =
        if isJust field.fieldError
          then el H.! H.customAttribute "aria-invalid" "true" H.! H.customAttribute "aria-describedby" (H.toValue errId)
          else el H.! H.customAttribute "aria-invalid" "false"
   in H.div H.! A.class_ "lh-field" $ do
        H.label H.! A.class_ "lh-label" H.! A.for (H.toValue field.fieldId) $ toHtml field.fieldLabel
        applyErr . applyReq $
          H.input
            H.! A.id (H.toValue field.fieldId)
            H.! A.name (H.toValue field.fieldName)
            H.! A.type_ (H.toValue field.fieldType)
            H.! A.value (H.toValue field.fieldValue)
        maybe mempty (\h -> H.p H.! A.class_ "lh-help" $ toHtml h) field.fieldHelp
        maybe mempty (\e -> H.p H.! A.id (H.toValue errId) H.! A.class_ "lh-error" H.! H.customAttribute "role" "alert" $ toHtml e) field.fieldError
#endif

fieldTextareaEngineB :: Int -> FieldSpec -> Html
#ifdef WITH_HSX
fieldTextareaEngineB rowsCount field =
  let errId = field.fieldId <> "-error"
      rowsTxt = T.pack (show rowsCount)
      ariaInvalid :: Text
      ariaInvalid = if isJust field.fieldError then "true" else "false"
      ariaDesc :: Maybe Text
      ariaDesc = if isJust field.fieldError then Just errId else Nothing
      renderErr e = [hsx|<p id={errId} class="lh-error" role="alert">{e}</p>|]
   in [hsx|
        <div class="lh-field">
          <label class="lh-label" for={field.fieldId}>{field.fieldLabel}</label>
          <textarea
            id={field.fieldId}
            name={field.fieldName}
            rows={rowsTxt}
            required={field.fieldRequired}
            aria-invalid={ariaInvalid}
            aria-describedby={ariaDesc}
          >{field.fieldValue}</textarea>
          {maybe mempty renderErr field.fieldError}
        </div>
      |]
#else
fieldTextareaEngineB rowsCount field =
  let errId = field.fieldId <> "-error"
      applyReq el = if field.fieldRequired then el H.! A.required "required" else el
      applyErr el =
        if isJust field.fieldError
          then el H.! H.customAttribute "aria-invalid" "true" H.! H.customAttribute "aria-describedby" (H.toValue errId)
          else el H.! H.customAttribute "aria-invalid" "false"
   in H.div H.! A.class_ "lh-field" $ do
        H.label H.! A.class_ "lh-label" H.! A.for (H.toValue field.fieldId) $ toHtml field.fieldLabel
        applyErr . applyReq $
          H.textarea (toHtml field.fieldValue)
            H.! A.id (H.toValue field.fieldId)
            H.! A.name (H.toValue field.fieldName)
            H.! A.rows (H.toValue (show rowsCount))
        maybe mempty (\e -> H.p H.! A.id (H.toValue errId) H.! A.class_ "lh-error" H.! H.customAttribute "role" "alert" $ toHtml e) field.fieldError
#endif
