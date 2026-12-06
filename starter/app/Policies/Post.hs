module Policies.Post (
  canViewPost,
  canCreatePost,
  canEditPost,
  canDeletePost,
  canPublishPost,
  canDownloadAttachment,
) where

import Domain.Posts (DomainPost (..), PostStatus (..), UserId (..))
import Haskavel.Auth (Principal (..), hasRole, isAuthenticated)
import Haskavel.Auth.Policy (PolicyError (..))

isPostAuthor :: Principal -> DomainPost -> Bool
isPostAuthor p post = p.principalAccountId == Just post.authorId.unUserId

isEditorOrAdmin :: Principal -> Bool
isEditorOrAdmin p = hasRole "editor" p || hasRole "admin" p

isPublishedPost :: DomainPost -> Bool
isPublishedPost post =
  case post.status of
    Published _ _ -> True
    _ -> False

canViewPost :: Principal -> DomainPost -> Either PolicyError ()
canViewPost p post
  | isPublishedPost post = Right ()
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.view")
  | isPostAuthor p post || isEditorOrAdmin p = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "posts.view"
            "Only the author, an editor, or an admin may view unpublished posts."
        )

canCreatePost :: Principal -> Either PolicyError ()
canCreatePost p
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.create")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "posts.create" "Verify your email address before creating posts.")
  | hasRole "author" p || isEditorOrAdmin p = Right ()
  | otherwise =
      Left (PolicyForbidden "posts.create" "Your account role does not allow creating posts.")

canEditPost :: Principal -> DomainPost -> Either PolicyError ()
canEditPost p post
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.edit")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "posts.edit" "Verify your email address before editing posts.")
  | isPostAuthor p post || isEditorOrAdmin p = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "posts.edit"
            "Only the post author, an editor, or an admin may edit this post."
        )

canDeletePost :: Principal -> DomainPost -> Either PolicyError ()
canDeletePost p post
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.delete")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "posts.delete" "Verify your email address before deleting posts.")
  | hasRole "admin" p = Right ()
  | isPostAuthor p post && post.status == Draft = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "posts.delete"
            "Only an admin or the author of an unpublished draft may delete this post."
        )

canPublishPost :: Principal -> DomainPost -> Either PolicyError ()
canPublishPost p _post
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "posts.publish")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "posts.publish" "Verify your email address before publishing posts.")
  | isEditorOrAdmin p = Right ()
  | otherwise =
      Left (PolicyForbidden "posts.publish" "Only an editor or admin may publish posts.")

-- | Shared directly with attachment download authorization.
canDownloadAttachment :: Principal -> DomainPost -> Either PolicyError ()
canDownloadAttachment p post
  | isPublishedPost post = Right ()
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "attachments.download")
  | isPostAuthor p post || isEditorOrAdmin p = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "attachments.download"
            "Only authorized viewers of this post may download its attachments."
        )
