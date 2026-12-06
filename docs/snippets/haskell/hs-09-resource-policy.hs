module Snippet_hs_09_resource_policy where

import Haskavel.Auth (Principal (..), hasRole, isAuthenticated)
import Haskavel.Auth.Policy (PolicyError (..))

data DomainPost = DomainPost

isPostAuthor :: Principal -> DomainPost -> Bool
isPostAuthor _ _ = True

isEditorOrAdmin :: Principal -> Bool
isEditorOrAdmin p = hasRole "editor" p || hasRole "admin" p

-- @SNIPPET_BODY@
