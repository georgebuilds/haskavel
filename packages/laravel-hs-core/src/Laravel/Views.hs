module Laravel.Views (
  HtmlView (..),
) where

import Text.Blaze.Html (Html)

newtype HtmlView = HtmlView
  { renderHtmlView :: Html
  }
