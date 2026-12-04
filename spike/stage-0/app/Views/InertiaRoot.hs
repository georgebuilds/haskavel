{-# LANGUAGE CPP #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Views.InertiaRoot
  ( InertiaRootViewModel (..)
  , renderInertiaRoot
  , renderInertiaRootEngineB
  ) where

import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Framework.Web.Inertia (escapeJsonForScriptTag)
import Framework.Web.View (AssetEnv, renderAppRoute, viteHeadTags)
import Text.Blaze.Html (preEscapedToHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A
import Text.Hamlet (hamletFile)
#ifdef WITH_HSX
import IHP.HSX.QQ (hsx)
import IHP.HSX.ToHtml ()
#else
import Text.Blaze.Html (toHtml)
import Text.Blaze.Internal (customParent)
#endif

data InertiaRootViewModel = InertiaRootViewModel
  { pageTitle       :: Text
  , assetEnv        :: AssetEnv
  , encodedPageJson :: LazyByteString
  , companionHtml   :: Maybe LazyByteString
  }
  deriving stock (Eq, Show)

renderInertiaRoot :: InertiaRootViewModel -> LazyByteString
renderInertiaRoot vm =
  let assetsHtml = viteHeadTags vm.assetEnv
      companionHtmlMarkup = preEscapedToHtml . TE.decodeUtf8Lenient . LBS.toStrict <$> vm.companionHtml
      safeJsonHtml = preEscapedToHtml (TE.decodeUtf8Lenient (LBS.toStrict (escapeJsonForScriptTag vm.encodedPageJson)))
   in renderHtml ($(hamletFile "resources/views/layouts/inertia-root.hamlet") renderAppRoute)

renderInertiaRootEngineB :: InertiaRootViewModel -> LazyByteString
renderInertiaRootEngineB vm =
  let safeJsonHtml = preEscapedToHtml (TE.decodeUtf8Lenient (LBS.toStrict (escapeJsonForScriptTag vm.encodedPageJson)))
      companionHtmlMarkup = preEscapedToHtml . TE.decodeUtf8Lenient . LBS.toStrict <$> vm.companionHtml
#ifdef WITH_HSX
      renderCompanion c = [hsx|<template id="stage0-hamlet-preview">{c}</template>|]
      -- ihp-hsx disables `{...}` Haskell interpolation inside <script>...</script> bodies
      -- (treating script contents as raw JavaScript), so Inertia v3's JSON script element
      -- must be constructed with blaze-html and spliced into the surrounding [hsx|...|] shell.
      pageScriptTag = H.script H.! A.type_ "application/json" H.! H.customAttribute "data-page" "app" $ safeJsonHtml
   in renderHtml
        [hsx|
          <!DOCTYPE html>
          <html lang="en">
            <head>
              <meta charset="utf-8" />
              <meta name="viewport" content="width=device-width, initial-scale=1" />
              <title data-inertia="true">{vm.pageTitle}</title>
              {viteHeadTags vm.assetEnv}
            </head>
            <body>
              <div id="app"></div>
              {maybe mempty renderCompanion companionHtmlMarkup}
              {pageScriptTag}
            </body>
          </html>
        |]
#else
   in renderHtml $ H.docTypeHtml H.! A.lang "en" $ do
        H.head $ do
          H.meta H.! A.charset "utf-8"
          H.meta H.! A.name "viewport" H.! A.content "width=device-width, initial-scale=1"
          H.title H.! H.customAttribute "data-inertia" "" $ toHtml vm.pageTitle
          viteHeadTags vm.assetEnv
        H.body $ do
          H.div H.! A.id "app" $ mempty
          maybe mempty (\c -> customParent (H.textTag "template") H.! A.id "stage0-hamlet-preview" $ c) companionHtmlMarkup
          H.script H.! A.type_ "application/json" H.! H.customAttribute "data-page" "app" $ safeJsonHtml
#endif
