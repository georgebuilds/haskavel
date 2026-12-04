module Models.Publishing (
  PostRecord (..),
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)

data PostRecord = PostRecord
  { postRecordId :: !Int64
  , postRecordAuthorId :: !Int64
  , postRecordTitle :: !Text
  , postRecordCreatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
