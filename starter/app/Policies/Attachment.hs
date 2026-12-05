module Policies.Attachment (
  canDownloadAttachment,
  canUploadAttachment,
  canDeleteAttachment,
) where

import Domain.Posts (DomainPost)
import Laravel.Auth (Principal)
import Laravel.Auth.Policy (PolicyError)
import Policies.Post (canDownloadAttachment, canEditPost)

canUploadAttachment :: Principal -> DomainPost -> Either PolicyError ()
canUploadAttachment = canEditPost

canDeleteAttachment :: Principal -> DomainPost -> Either PolicyError ()
canDeleteAttachment = canEditPost
