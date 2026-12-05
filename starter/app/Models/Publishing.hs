{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Models.Publishing (
  PostRecord (..),
  PostRecordId,
  EntityField (..),
  Key (..),
  entityDefs,
  PostWithAuthor (..),
  loadAuthorsForPosts,
  publishedPostsScope,
  postsByAuthorScope,
  postsWithStatusScope,
  postsWithMinWordBudgetScope,
  postsSearchTitleScope,
  listPostsCursor,
  listPostsOffset,
  postRecordToDomain,
  loadDomainPost,
  persistPublishedState,
) where

import Control.Monad.IO.Class (MonadIO)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Database.Esqueleto.Experimental (
  Entity (..),
  SqlPersistT,
  desc,
  like,
  lower_,
  val,
  (%),
  (++.),
  (==.),
  (>=.),
  (^.),
 )
import Database.Persist (EntityDef, entityDef, get, update, (=.))
import Database.Persist.Sql (EntityField, Key, fromSqlKey, toSqlKey)
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  TitleError,
  UserId (..),
  mkPostTitle,
 )
import Laravel.Core.App (AppHttpError (..))
import Laravel.Data (
  CursorError,
  CursorPage,
  CursorParams,
  CursorSigningKey,
  OffsetPage,
  OffsetParams,
  QueryScope (..),
  SortDirection (SortDesc),
  TxM,
  batchLoadEntitiesByKey,
  paginateCursor,
  paginateOffset,
  whereScopes,
 )
import Models.Accounts (
  AccountRecord,
  AccountRecordId,
  EntityField (AccountRecordId),
  toDomainUserId,
 )

-- mkPersistWith receives AccountRecord's EntityDef so the cross-module
-- AccountRecordId foreign references resolve without a mutual import.
share
  [mkPersistWith sqlSettings [entityDef (Proxy :: Proxy AccountRecord)]]
  [persistLowerCase|
PostRecord sql=post_record
  authorId AccountRecordId sql=author_id OnDeleteRestrict
  title Text
  subtitle Text Maybe
  editorId AccountRecordId Maybe sql=editor_id OnDeleteSetNull
  body Text
  statusTag Text sql=status_tag
  scheduledFor UTCTime Maybe sql=scheduled_for
  publishedAt UTCTime Maybe sql=published_at
  reviewerId AccountRecordId Maybe sql=reviewer_id OnDeleteSetNull
  embargoDate Day Maybe sql=embargo_date
  wordBudget Int64 sql=word_budget default=1000
  updatedAt UTCTime sql=updated_at default=now()
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy PostRecord)]

data PostWithAuthor = PostWithAuthor
  { postEntity :: !(Entity PostRecord)
  , postAuthor :: !(Entity AccountRecord)
  , postEditor :: !(Maybe (Entity AccountRecord))
  }
  deriving stock (Eq, Show)

publishedPostsScope :: QueryScope PostRecord
publishedPostsScope = QueryScope $ \p -> p ^. PostRecordStatusTag ==. val "Published"

postsByAuthorScope :: AccountRecordId -> QueryScope PostRecord
postsByAuthorScope authorKey = QueryScope $ \p -> p ^. PostRecordAuthorId ==. val authorKey

postsWithStatusScope :: Text -> QueryScope PostRecord
postsWithStatusScope tag = QueryScope $ \p -> p ^. PostRecordStatusTag ==. val tag

postsWithMinWordBudgetScope :: Int64 -> QueryScope PostRecord
postsWithMinWordBudgetScope minWords = QueryScope $ \p -> p ^. PostRecordWordBudget >=. val minWords

postsSearchTitleScope :: Text -> QueryScope PostRecord
postsSearchTitleScope needle =
  QueryScope $ \p ->
    lower_ (p ^. PostRecordTitle) `like` ((%) ++. val (T.toLower needle) ++. (%))

{- | Loads authors and optional editors for a batch of posts in at most 1 SQL query.
Fails explicitly with Left (NotFoundError ...) if a required author row is missing.
-}
loadAuthorsForPosts :: [Entity PostRecord] -> TxM (Either AppHttpError [PostWithAuthor])
loadAuthorsForPosts [] = pure (Right [])
loadAuthorsForPosts posts = do
  let authorKeys = map (postRecordAuthorId . entityVal) posts
      editorKeys = mapMaybe (postRecordEditorId . entityVal) posts
  accountsById <- batchLoadEntitiesByKey AccountRecordId (authorKeys <> editorKeys)
  pure (traverse (attachAccount accountsById) posts)
  where
    attachAccount acctMap postEnt@(Entity _ rec) =
      case Map.lookup (postRecordAuthorId rec) acctMap of
        Nothing ->
          Left (NotFoundError ("Author account missing for post: " <> postRecordTitle rec))
        Just authorEnt ->
          Right
            PostWithAuthor
              { postEntity = postEnt
              , postAuthor = authorEnt
              , postEditor = postRecordEditorId rec >>= (`Map.lookup` acctMap)
              }

listPostsCursor ::
  CursorSigningKey ->
  [QueryScope PostRecord] ->
  CursorParams ->
  TxM (Either CursorError (CursorPage (Entity PostRecord)))
listPostsCursor signingKey scopes params =
  paginateCursor
    signingKey
    SortDesc
    PostRecordUpdatedAt
    PostRecordId
    postRecordUpdatedAt
    params
    (whereScopes scopes)

listPostsOffset ::
  [QueryScope PostRecord] ->
  OffsetParams ->
  TxM (OffsetPage (Entity PostRecord))
listPostsOffset scopes params =
  paginateOffset
    params
    (whereScopes scopes)
    (\p -> [desc (p ^. PostRecordUpdatedAt), desc (p ^. PostRecordId)])

postRecordToDomain :: PostRecordId -> PostRecord -> Either TitleError DomainPost
postRecordToDomain key rec = do
  validTitle <- mkPostTitle (postRecordTitle rec)
  let domStatus =
        case ( postRecordStatusTag rec
             , postRecordScheduledFor rec
             , postRecordPublishedAt rec
             , postRecordReviewerId rec
             ) of
          ("Published", _, Just pubAt, Just revId) -> Published pubAt (toDomainUserId revId)
          ("published", _, Just pubAt, Just revId) -> Published pubAt (toDomainUserId revId)
          ("Scheduled", Just schedAt, _, _) -> Scheduled schedAt
          ("scheduled", Just schedAt, _, _) -> Scheduled schedAt
          _ -> Draft
  pure
    DomainPost
      { postId = PostId (fromSqlKey key)
      , authorId = toDomainUserId (postRecordAuthorId rec)
      , title = validTitle
      , subtitle = postRecordSubtitle rec
      , body = postRecordBody rec
      , status = domStatus
      }

loadDomainPost :: MonadIO m => PostId -> SqlPersistT m (Maybe DomainPost)
loadDomainPost pid = do
  let key = toSqlKey pid.unPostId
  mRec <- get key
  pure $ case mRec of
    Nothing -> Nothing
    Just rec -> either (const Nothing) Just (postRecordToDomain key rec)

persistPublishedState :: MonadIO m => DomainPost -> SqlPersistT m ()
persistPublishedState post = do
  let key = toSqlKey post.postId.unPostId
  case post.status of
    Published pubAt revId ->
      update
        key
        [ PostRecordStatusTag =. "Published"
        , PostRecordPublishedAt =. Just pubAt
        , PostRecordReviewerId =. Just (toSqlKey revId.unUserId)
        , PostRecordUpdatedAt =. pubAt
        ]
    Scheduled schedAt ->
      update
        key
        [ PostRecordStatusTag =. "Scheduled"
        , PostRecordScheduledFor =. Just schedAt
        ]
    Draft ->
      update
        key
        [ PostRecordStatusTag =. "Draft"
        , PostRecordPublishedAt =. Nothing
        , PostRecordReviewerId =. Nothing
        ]
