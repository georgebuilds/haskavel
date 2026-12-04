module Laravel.Auth (
  Principal (..),
  anonymousPrincipal,
) where

import Data.Text (Text)

data Principal = Principal
  { principalId :: !Text
  , principalRoles :: ![Text]
  }
  deriving stock (Eq, Show)

anonymousPrincipal :: Principal
anonymousPrincipal =
  Principal
    { principalId = "anonymous"
    , principalRoles = []
    }
