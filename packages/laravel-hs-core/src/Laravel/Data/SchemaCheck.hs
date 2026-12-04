module Laravel.Data.SchemaCheck (
  SchemaDriftStatus (..),
) where

import Data.Text (Text)

data SchemaDriftStatus
  = SchemaInSync
  | SchemaDriftDetected ![Text]
  deriving stock (Eq, Show)
