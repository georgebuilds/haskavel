module Laravel.Data.Migrations (
  MigrationSource (..),
  MigrationState (..),
) where

import Laravel.Extension (MigrationSource (..))

data MigrationState
  = MigrationPending
  | MigrationApplied
  | MigrationFailedDirty
  deriving stock (Eq, Show)
