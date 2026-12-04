module Http.Requests.StorePost (
  StorePostInput (..),
) where

import Data.Text (Text)
import Laravel.Contract (Patch)

data StorePostInput = StorePostInput
  { inputTitle :: !Text
  , inputSubtitle :: !(Patch Text)
  }
  deriving stock (Eq, Show)
