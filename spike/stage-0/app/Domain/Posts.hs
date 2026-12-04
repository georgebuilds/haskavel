{-# LANGUAGE FieldSelectors #-}

module Domain.Posts
  ( PostId (..)
  , UserId (..)
  , TeamSlug (..)
  , PostTitle
  , unPostTitle
  , TitleError (..)
  , mkPostTitle
  , maxPostTitleLength
  , PostStatus (..)
  , DomainPost (..)
  , PublishError (..)
  , publishPost
  , applyPostEdits
  ) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Web.HttpApiData (FromHttpApiData, ToHttpApiData)

newtype PostId = PostId { unPostId :: Int64 }
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)

newtype UserId = UserId { unUserId :: Int64 }
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)

newtype TeamSlug = TeamSlug { unTeamSlug :: Text }
  deriving stock (Eq, Ord, Show)
  deriving newtype (FromHttpApiData, ToHttpApiData)

newtype PostTitle = PostTitle Text
  deriving stock (Eq, Ord, Show)

unPostTitle :: PostTitle -> Text
unPostTitle (PostTitle t) = t

data TitleError
  = TitleBlank
  | TitleTooLong Int
  deriving stock (Eq, Show)

maxPostTitleLength :: Int
maxPostTitleLength = 140

mkPostTitle :: Text -> Either TitleError PostTitle
mkPostTitle raw =
  let trimmed = T.strip raw
      len     = T.length trimmed
   in if T.null trimmed
        then Left TitleBlank
        else if len > maxPostTitleLength
          then Left (TitleTooLong len)
          else Right (PostTitle trimmed)

data PostStatus
  = Draft
  | Scheduled UTCTime
  | Published UTCTime UserId
  deriving stock (Eq, Show)

data DomainPost = DomainPost
  { postId   :: PostId
  , authorId :: UserId
  , title    :: PostTitle
  , subtitle :: Maybe Text
  , body     :: Text
  , status   :: PostStatus
  }
  deriving stock (Eq, Show)

data PublishError
  = AlreadyPublished UTCTime
  | EmptyBodyCannotPublish
  deriving stock (Eq, Show)

-- | Applies already-validated edits; keeping the record update here avoids
-- ambiguous DuplicateRecordFields updates in controllers.
applyPostEdits :: PostTitle -> Maybe Text -> Text -> DomainPost -> DomainPost
applyPostEdits newTitle newSubtitle newBody post =
  post { title = newTitle, subtitle = newSubtitle, body = newBody }

publishPost :: UserId -> UTCTime -> DomainPost -> Either PublishError DomainPost
publishPost reviewerId publishedAt post =
  case post.status of
    Published existingAt _ ->
      Left (AlreadyPublished existingAt)
    _
      | T.null (T.strip post.body) ->
          Left EmptyBodyCannotPublish
      | otherwise ->
          Right post { status = Published publishedAt reviewerId }
