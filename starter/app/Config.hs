module Config (
  StarterConfig (..),
  defaultStarterConfig,
) where

import Data.Text (Text)
import Laravel.Config (CoreConfig, defaultCoreConfig)

data StarterConfig = StarterConfig
  { coreConfig :: !CoreConfig
  , appName :: !Text
  }
  deriving stock (Eq, Show)

defaultStarterConfig :: StarterConfig
defaultStarterConfig =
  StarterConfig
    { coreConfig = defaultCoreConfig
    , appName = "Laravel Haskell Starter"
    }
