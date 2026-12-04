module Laravel.Contract (
  Patch (..),
  ManualContractMeta (..),
) where

import Data.Text (Text)

data Patch a
  = Keep
  | Clear
  | Set !a
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

data ManualContractMeta = ManualContractMeta
  { contractName :: !Text
  , contractReason :: !Text
  }
  deriving stock (Eq, Show)
