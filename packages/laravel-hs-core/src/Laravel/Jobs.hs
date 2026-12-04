module Laravel.Jobs (
  JobId (..),
) where

import Data.Text (Text)

newtype JobId = JobId {unJobId :: Text}
  deriving stock (Eq, Ord, Show)
