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
  Unique (..),
  entityDefs,
  PostWithAuthor (..),
  PostPersistenceError (..),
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
  updatePostWithVersion,
) where

import Control.Monad.IO.Class (MonadIO)
import Data.Bifunctor (first)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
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
import Database.Persist (
  EntityDef,
  PersistValue,
  Unique,
  entityDef,
  get,
  toPersistValue,
  update,
  (=.),
 )
import Database.Persist.Sql (
  EntityField,
  Key,
  Single (..),
  fromSqlKey,
  rawExecuteCount,
  rawSql,
  toSqlKey,
 )
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  ValidatedPostPatch (..),
  formatSlugError,
  formatSubtitleError,
  formatTitleError,
  formatWordBudgetError,
  mkPostSlug,
  mkPostSubtitle,
  mkPostTitle,
  mkWordBudget,
  postSlugUniqueRules,
  unExpectedVersion,
  unPostSlug,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
 )
import Haskavel.Contract (Patch (..))
import Haskavel.Core.App (AppHttpError (..))
import Haskavel.Data (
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
  runSql,
  tryConstraint,
  whereScopes,
 )
import Haskavel.Validation (FieldErrors, mapConstraintToFieldErrors)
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
  slug Text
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
  version Int64 sql=version default=1
  updatedAt UTCTime sql=updated_at default=now()
  UniquePostSlug slug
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

data PostPersistenceError
  = PostPersistValidation !FieldErrors
  | PostPersistStaleVersion !Int64
  | PostPersistNotFound
  | PostPersistConflict !Text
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

postRecordToDomain :: PostRecordId -> PostRecord -> Either Text DomainPost
postRecordToDomain key rec = do
  validSlug <- first formatSlugError (mkPostSlug (postRecordSlug rec))
  validTitle <- first formatTitleError (mkPostTitle (postRecordTitle rec))
  validSub <-
    case postRecordSubtitle rec of
      Nothing -> Right Nothing
      Just rawSub -> Just <$> first formatSubtitleError (mkPostSubtitle rawSub)
  validBudget <- first formatWordBudgetError (mkWordBudget (postRecordWordBudget rec))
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
      , slug = validSlug
      , title = validTitle
      , subtitle = validSub
      , body = postRecordBody rec
      , status = domStatus
      , embargoDate = postRecordEmbargoDate rec
      , wordBudget = validBudget
      , version = postRecordVersion rec
      , updatedAt = postRecordUpdatedAt rec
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

statusToColumns :: PostStatus -> (Text, Maybe UTCTime, Maybe UTCTime, Maybe AccountRecordId)
statusToColumns st =
  case st of
    Draft -> ("Draft", Nothing, Nothing, Nothing)
    Scheduled schedAt -> ("Scheduled", Just schedAt, Nothing, Nothing)
    Published pubAt revId -> ("Published", Nothing, Just pubAt, Just (toSqlKey revId.unUserId))

{- | Atomically updates post_record when version matches expectedVersion, incrementing
version = version + 1 in the same statement on both PostgreSQL 16 and SQLite 3.

Untouched Patch columns (Keep) are omitted from the SQL SET clause so live database
values are preserved; Clear writes SQL NULL; Set writes the validated domain value.
-}
updatePostWithVersion ::
  PostId ->
  ValidatedPostPatch ->
  UTCTime ->
  TxM (Either PostPersistenceError (Entity PostRecord))
updatePostWithVersion pid vp now = do
  let key :: PostRecordId
      key = toSqlKey pid.unPostId
      (stTag, schedFor, pubAt, revId) = statusToColumns vp.validStatus
      baseClauses :: [(Text, Maybe PersistValue)]
      baseClauses =
        [ ("slug = ?", Just (toPersistValue (unPostSlug vp.validSlug)))
        , ("title = ?", Just (toPersistValue (unPostTitle vp.validTitle)))
        , ("status_tag = ?", Just (toPersistValue stTag))
        , ("scheduled_for = ?", Just (toPersistValue schedFor))
        , ("published_at = ?", Just (toPersistValue pubAt))
        , ("reviewer_id = ?", Just (toPersistValue revId))
        , ("word_budget = ?", Just (toPersistValue (unWordBudget vp.validWordBudget)))
        , ("updated_at = ?", Just (toPersistValue now))
        , ("version = version + 1", Nothing)
        ]
      subtitleClause :: [(Text, Maybe PersistValue)]
      subtitleClause =
        case vp.validSubtitle of
          Keep -> []
          Clear -> [("subtitle = NULL", Nothing)]
          Set s -> [("subtitle = ?", Just (toPersistValue (unPostSubtitle s)))]
      embargoClause :: [(Text, Maybe PersistValue)]
      embargoClause =
        case vp.validEmbargoDate of
          Keep -> []
          Clear -> [("embargo_date = NULL", Nothing)]
          Set d -> [("embargo_date = ?", Just (toPersistValue d))]
      bodyClause :: [(Text, Maybe PersistValue)]
      bodyClause =
        case vp.validBody of
          Keep -> []
          Clear -> [("body = ?", Just (toPersistValue ("" :: Text)))]
          Set b -> [("body = ?", Just (toPersistValue b))]
      allClauses = baseClauses <> subtitleClause <> embargoClause <> bodyClause
      setSql = T.intercalate ", " (map fst allClauses)
      sqlStmt = "UPDATE post_record SET " <> setSql <> " WHERE id = ? AND version = ?"
      params =
        catMaybes (map snd allClauses)
          <> [ toPersistValue pid.unPostId
             , toPersistValue (unExpectedVersion vp.validExpectedVersion)
             ]
  updateRes <- tryConstraint (runSql (rawExecuteCount sqlStmt params))
  case updateRes of
    Left dbErr ->
      case mapConstraintToFieldErrors postSlugUniqueRules dbErr of
        Just fe -> pure (Left (PostPersistValidation fe))
        Nothing -> pure (Left (PostPersistConflict "Post update conflicted with a database constraint."))
    Right affected
      | affected >= 1 -> do
          mReloaded <- runSql (get key)
          case mReloaded of
            Nothing -> pure (Left PostPersistNotFound)
            Just rec -> pure (Right (Entity key rec))
      | otherwise -> do
          rows <-
            runSql
              ( rawSql
                  "SELECT version FROM post_record WHERE id = ?"
                  [toPersistValue pid.unPostId] ::
                  SqlPersistT IO [Single Int64]
              )
          case rows of
            [] -> pure (Left PostPersistNotFound)
            (Single curVer : _) -> pure (Left (PostPersistStaleVersion curVer))
