module Haskavel.Auth (
  Principal (..),
  anonymousPrincipal,
  isAuthenticated,
  hasRole,
) where

import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)

data Principal = Principal
  { principalId :: !Text
  , principalAccountId :: !(Maybe Int64)
  , principalEmail :: !(Maybe Text)
  , principalDisplayName :: !(Maybe Text)
  , principalRoles :: ![Text]
  , principalEmailVerified :: !Bool
  , principalSessionId :: !(Maybe Text)
  }
  deriving stock (Eq)

-- | Redacts principalSessionId in Show output so debug logs do not expose session identifiers.
instance Show Principal where
  showsPrec d p =
    showParen (d > 10) $
      showString "Principal {principalId = "
        . shows p.principalId
        . showString ", principalAccountId = "
        . shows p.principalAccountId
        . showString ", principalEmail = "
        . shows p.principalEmail
        . showString ", principalDisplayName = "
        . shows p.principalDisplayName
        . showString ", principalRoles = "
        . shows p.principalRoles
        . showString ", principalEmailVerified = "
        . shows p.principalEmailVerified
        . showString ", principalSessionId = "
        . showString (maybe "Nothing" (const "Just \"<REDACTED>\"") p.principalSessionId)
        . showString "}"

anonymousPrincipal :: Principal
anonymousPrincipal =
  Principal
    { principalId = "anonymous"
    , principalAccountId = Nothing
    , principalEmail = Nothing
    , principalDisplayName = Nothing
    , principalRoles = []
    , principalEmailVerified = False
    , principalSessionId = Nothing
    }

isAuthenticated :: Principal -> Bool
isAuthenticated p = isJust p.principalAccountId

hasRole :: Text -> Principal -> Bool
hasRole role p = isAuthenticated p && role `elem` p.principalRoles
