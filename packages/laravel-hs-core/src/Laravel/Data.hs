module Laravel.Data (
  PaginationMeta (..),
) where

data PaginationMeta = PaginationMeta
  { pageSize :: !Int
  , totalCount :: !(Maybe Int)
  }
  deriving stock (Eq, Show)
