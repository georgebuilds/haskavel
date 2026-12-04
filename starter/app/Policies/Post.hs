module Policies.Post (
  canPublishPost,
) where

import Laravel.Auth (Principal (..))

canPublishPost :: Principal -> Bool
canPublishPost principal =
  "editor" `elem` principal.principalRoles || "admin" `elem` principal.principalRoles
