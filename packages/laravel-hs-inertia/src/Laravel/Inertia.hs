module Laravel.Inertia (
  Page (..),
  mkPage,
  module Laravel.Inertia.Protocol,
) where

import Data.Aeson (ToJSON (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Text (Text)
import Laravel.Inertia.Protocol

data Page props = Page
  { pageComponent :: !Text
  , pageProps :: !props
  , pageUrl :: !Text
  , pageVersion :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Functor)

instance ToJSON props => ToJSON (Page props) where
  toJSON page =
    Aeson.object
      [ "component" .= page.pageComponent
      , "props" .= page.pageProps
      , "url" .= page.pageUrl
      , "version" .= page.pageVersion
      ]

mkPage :: Text -> props -> Text -> Maybe Text -> Page props
mkPage component props url version =
  Page
    { pageComponent = component
    , pageProps = props
    , pageUrl = url
    , pageVersion = version
    }
