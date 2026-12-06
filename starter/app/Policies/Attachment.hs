module Policies.Attachment (
  canDownloadAttachment,
  canUploadAttachment,
  canDeleteAttachment,
) where

import Domain.Posts (DomainPost)
import Haskavel.Auth (Principal)
import Haskavel.Auth.Policy (PolicyError)
import Policies.Post (canDownloadAttachment, canEditPost)

canUploadAttachment :: Principal -> DomainPost -> Either PolicyError ()
canUploadAttachment = canEditPost

canDeleteAttachment :: Principal -> DomainPost -> Either PolicyError ()
canDeleteAttachment = canEditPost
