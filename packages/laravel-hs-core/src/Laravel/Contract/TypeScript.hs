module Laravel.Contract.TypeScript (
  TsDecl (..),
) where

import Data.Text (Text)

data TsDecl = TsDecl
  { tsDeclName :: !Text
  , tsDeclBody :: !Text
  }
  deriving stock (Eq, Show)
