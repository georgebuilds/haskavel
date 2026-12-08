{-# LANGUAGE TemplateHaskell #-}

module Views.InertiaRoot (
  InertiaRootViewModel (..),
  renderInertiaRoot,
) where

import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Haskavel.Inertia (
  RootShellContext (..),
  escapeJsonForScriptTag,
  extractHeadTitle,
  renderHeadNodesText,
 )
import Haskavel.Views (ViteConfig, ViteManifest, renderViteTags)
import Text.Blaze.Html (preEscapedToHtml)
import Text.Blaze.Html.Renderer.Utf8 (renderHtml)
import Text.Hamlet (hamletFile)
import Views.Routes (renderStarterRoute)

data InertiaRootViewModel = InertiaRootViewModel
  { pageTitle :: !Text
  , rootShellContext :: !RootShellContext
  , viteConfig :: !ViteConfig
  , viteManifest :: !(Maybe ViteManifest)
  , encodedPageJson :: !LazyByteString
  , companionHtml :: !(Maybe LazyByteString)
  }
  deriving stock (Eq, Show)

renderInertiaRoot :: InertiaRootViewModel -> LazyByteString
renderInertiaRoot vm =
  let assetsHtml = renderViteTags vm.viteConfig vm.viteManifest
      (mHeadTitle, otherHeadNodes) = extractHeadTitle vm.rootShellContext.shellHead
      effectivePageTitle = fromMaybe vm.pageTitle mHeadTitle
      extraHeadHtml = preEscapedToHtml (renderHeadNodesText otherHeadNodes)
      bodyClass = fromMaybe "" vm.rootShellContext.shellBodyClass
      hasBodyClass = isJust vm.rootShellContext.shellBodyClass
      companionHtmlMarkup =
        preEscapedToHtml . TE.decodeUtf8Lenient . LBS.toStrict <$> vm.companionHtml
      safeJsonHtml =
        preEscapedToHtml
          (TE.decodeUtf8Lenient (LBS.toStrict (escapeJsonForScriptTag vm.encodedPageJson)))
   in renderHtml ($(hamletFile "resources/views/layouts/inertia-root.hamlet") renderStarterRoute)
