module Models.Accounts (
  AccountRecord (..),
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (UTCTime)

data AccountRecord = AccountRecord
  { accountId :: !Int64
  , accountEmail :: !Text
  , accountCreatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
