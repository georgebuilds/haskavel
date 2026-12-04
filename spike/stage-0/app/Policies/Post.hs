module Policies.Post
  ( Role (..)
  , Principal (..)
  , canEditPost
  , canPublishPost
  , principalFromAccountRecord
  , postRecordBelongsTo
  ) where

import Domain.Posts (DomainPost (..), UserId)
import Models.Accounts (AccountRecord (..), AccountRecordId, toDomainUserId)
import Models.Publishing (PostRecord (..))

data Role
  = AuthorRole
  | EditorRole
  | AdminRole
  deriving stock (Eq, Show)

data Principal = Principal
  { userId :: UserId
  , role   :: Role
  }
  deriving stock (Eq, Show)

canEditPost :: Principal -> DomainPost -> Bool
canEditPost principal post =
  case principal.role of
    AdminRole  -> True
    EditorRole -> True
    AuthorRole -> principal.userId == post.authorId

canPublishPost :: Principal -> DomainPost -> Bool
canPublishPost principal _ =
  case principal.role of
    AdminRole  -> True
    EditorRole -> True
    AuthorRole -> False

principalFromAccountRecord :: AccountRecordId -> AccountRecord -> Principal
principalFromAccountRecord key acc =
  let parsedRole =
        case accountRecordRoleTag acc of
          "admin"  -> AdminRole
          "editor" -> EditorRole
          _        -> AuthorRole
   in Principal
        { userId = toDomainUserId key
        , role = parsedRole
        }

postRecordBelongsTo :: AccountRecordId -> PostRecord -> Bool
postRecordBelongsTo accountKey postRec =
  postRecordAuthorId postRec == accountKey
