module Factories.Publishing (
  accountFactory,
  accountFactoryWithHash,
  unverifiedAccountFactory,
  draftPostFactory,
  publishedPostFactory,
) where

import Data.Text qualified as T
import Data.Time (UTCTime)
import Haskavel.Auth.Password (PasswordHash, emptyPasswordHash)
import Haskavel.Test (Factory, mkFactory)
import Models.Accounts (AccountRecord (..), AccountRecordId)
import Models.Publishing (PostRecord (..))

accountFactory :: UTCTime -> Factory AccountRecord
accountFactory = accountFactoryWithHash emptyPasswordHash

accountFactoryWithHash :: PasswordHash -> UTCTime -> Factory AccountRecord
accountFactoryWithHash pwdHash now =
  mkFactory $ \n ->
    AccountRecord
      { accountRecordEmail = "user-" <> T.pack (show n) <> "@example.test"
      , accountRecordDisplayName = "User " <> T.pack (show n)
      , accountRecordRoleTag = "author"
      , accountRecordPasswordHash = pwdHash
      , accountRecordEmailVerifiedAt = Just now
      , accountRecordUpdatedAt = now
      , accountRecordCreatedAt = now
      }

unverifiedAccountFactory :: PasswordHash -> UTCTime -> Factory AccountRecord
unverifiedAccountFactory pwdHash now =
  mkFactory $ \n ->
    AccountRecord
      { accountRecordEmail = "unverified-" <> T.pack (show n) <> "@example.test"
      , accountRecordDisplayName = "Unverified User " <> T.pack (show n)
      , accountRecordRoleTag = "author"
      , accountRecordPasswordHash = pwdHash
      , accountRecordEmailVerifiedAt = Nothing
      , accountRecordUpdatedAt = now
      , accountRecordCreatedAt = now
      }

draftPostFactory :: AccountRecordId -> UTCTime -> Factory PostRecord
draftPostFactory authorKey now =
  mkFactory $ \n ->
    PostRecord
      { postRecordAuthorId = authorKey
      , postRecordSlug = "draft-post-" <> T.pack (show n)
      , postRecordTitle = "Draft Post " <> T.pack (show n)
      , postRecordSubtitle = Nothing
      , postRecordEditorId = Nothing
      , postRecordBody = "Draft body copy for post " <> T.pack (show n)
      , postRecordStatusTag = "Draft"
      , postRecordScheduledFor = Nothing
      , postRecordPublishedAt = Nothing
      , postRecordReviewerId = Nothing
      , postRecordEmbargoDate = Nothing
      , postRecordWordBudget = 1000
      , postRecordVersion = 1
      , postRecordUpdatedAt = now
      }

publishedPostFactory :: AccountRecordId -> AccountRecordId -> UTCTime -> Factory PostRecord
publishedPostFactory authorKey reviewerKey now =
  mkFactory $ \n ->
    PostRecord
      { postRecordAuthorId = authorKey
      , postRecordSlug = "published-post-" <> T.pack (show n)
      , postRecordTitle = "Published Post " <> T.pack (show n)
      , postRecordSubtitle = Just ("Subtitle " <> T.pack (show n))
      , postRecordEditorId = Just reviewerKey
      , postRecordBody = "Published body copy for post " <> T.pack (show n)
      , postRecordStatusTag = "Published"
      , postRecordScheduledFor = Nothing
      , postRecordPublishedAt = Just now
      , postRecordReviewerId = Just reviewerKey
      , postRecordEmbargoDate = Nothing
      , postRecordWordBudget = 1500
      , postRecordVersion = 1
      , postRecordUpdatedAt = now
      }
