module Domain.Posts (
  PostId (..),
  PostTitle,
  mkPostTitle,
  unPostTitle,
  PostStatus (..),
  Post (..),
  publishPost,
) where

import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T

newtype PostId = PostId {unPostId :: Int64}
  deriving stock (Eq, Ord, Show)

newtype PostTitle = PostTitle {unPostTitle :: Text}
  deriving stock (Eq, Ord, Show)

unPostTitle :: PostTitle -> Text
unPostTitle (PostTitle title) = title

mkPostTitle :: Text -> Either Text PostTitle
mkPostTitle raw
  | T.null trimmed = Left "Post title must not be empty"
  | T.length trimmed > 140 = Left "Post title must be at most 140 characters"
  | otherwise = Right (PostTitle trimmed)
  where
    trimmed = T.strip raw

data PostStatus
  = Draft
  | Published
  deriving stock (Eq, Show)

data Post = Post
  { postId :: !PostId
  , postTitle :: !PostTitle
  , postStatus :: !PostStatus
  }
  deriving stock (Eq, Show)

publishPost :: Post -> Post
publishPost post = post {postStatus = Published}
