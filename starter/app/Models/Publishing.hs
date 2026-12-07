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
  postsVisibleToPrincipalScope,
  escapeLikePattern,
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
  SqlExpr,
  SqlPersistT,
  Value,
  desc,
  lower_,
  val,
  (==.),
  (>=.),
  (^.),
  (||.),
 )
import Database.Esqueleto.Internal.Internal (
  NeedParens (..),
  SqlExpr (ERaw),
  noMeta,
  parensM,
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
import Haskavel.Auth (Principal (..), hasRole)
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

escapeLikePattern :: Text -> Text
escapeLikePattern =
  T.concatMap $ \c ->
    case c of
      '\\' -> "\\\\"
      '%' -> "\\%"
      '_' -> "\\_"
      _ -> T.singleton c

likeEscapeBackslash :: SqlExpr (Value Text) -> SqlExpr (Value Text) -> SqlExpr (Value Bool)
likeEscapeBackslash (ERaw _ f1) (ERaw _ f2) =
  ERaw noMeta $ \p info ->
    let (b1, vals1) = f1 Parens info
        (b2, vals2) = f2 Parens info
     in (parensM p (b1 <> " LIKE " <> b2 <> " ESCAPE '\\'"), vals1 <> vals2)

postsSearchTitleScope :: Text -> QueryScope PostRecord
postsSearchTitleScope needle =
  QueryScope $ \p ->
    lower_ (p ^. PostRecordTitle)
      `likeEscapeBackslash` val ("%" <> escapeLikePattern (T.toLower needle) <> "%")

{- | Mirrors 'Policies.Post.canViewPost' at the SQL query level: editors and
admins see all posts; authors see Published posts and their own unpublished
drafts/scheduled posts.
-}
postsVisibleToPrincipalScope :: Principal -> QueryScope PostRecord
postsVisibleToPrincipalScope principal
  | hasRole "editor" principal || hasRole "admin" principal =
      QueryScope (const (val True))
  | Just acctId <- principal.principalAccountId =
      QueryScope $ \p ->
        p ^. PostRecordStatusTag ==. val "Published"
          ||. p ^. PostRecordStatusTag ==. val "published"
          ||. p ^. PostRecordAuthorId ==. val (toSqlKey acctId)
  | otherwise =
      QueryScope $ \p ->
        p ^. PostRecordStatusTag ==. val "Published"
          ||. p ^. PostRecordStatusTag ==. val "published"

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
  domStatus <-
    case ( postRecordStatusTag rec
         , postRecordScheduledFor rec
         , postRecordPublishedAt rec
         , postRecordReviewerId rec
         ) of
      ("Published", _, Just pubAt, mRevId) ->
        Right (Published pubAt (fmap toDomainUserId mRevId))
      ("published", _, Just pubAt, mRevId) ->
        Right (Published pubAt (fmap toDomainUserId mRevId))
      ("Scheduled", Just schedAt, _, _) ->
        Right (Scheduled schedAt)
      ("scheduled", Just schedAt, _, _) ->
        Right (Scheduled schedAt)
      ("Draft", _, _, _) ->
        Right Draft
      ("draft", _, _, _) ->
        Right Draft
      (tag, _, _, _) ->
        Left ("Invalid post status row for post " <> T.pack (show (fromSqlKey key)) <> ": " <> tag)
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

persistPublishedState :: MonadIO m => DomainPost -> SqlPersistT m Bool
persistPublishedState post = do
  let key = toSqlKey post.postId.unPostId
  case post.status of
    Published pubAt mRevId -> do
      let mRevKey :: Maybe AccountRecordId
          mRevKey = fmap (toSqlKey . (.unUserId)) mRevId
      affected <-
        rawExecuteCount
          "UPDATE post_record \
          \SET status_tag = 'Published', published_at = ?, reviewer_id = ?, updated_at = ?, version = version + 1 \
          \WHERE id = ? AND version = ? AND status_tag <> 'Published'"
          [ toPersistValue pubAt
          , toPersistValue mRevKey
          , toPersistValue pubAt
          , toPersistValue post.postId.unPostId
          , toPersistValue post.version
          ]
      pure (affected == 1)
    Scheduled schedAt -> do
      update
        key
        [ PostRecordStatusTag =. "Scheduled"
        , PostRecordScheduledFor =. Just schedAt
        ]
      pure True
    Draft -> do
      update
        key
        [ PostRecordStatusTag =. "Draft"
        , PostRecordPublishedAt =. Nothing
        , PostRecordReviewerId =. Nothing
        ]
      pure True

{- | Atomically updates post_record when version matches expectedVersion, incrementing
version = version + 1 in the same statement on both PostgreSQL 16 and SQLite 3.

Preserves stored PostStatus columns (status_tag, scheduled_for, published_at,
reviewer_id) so publication transitions pass exclusively through publishPostAction.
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
      baseClauses :: [(Text, Maybe PersistValue)]
      baseClauses =
        [ ("slug = ?", Just (toPersistValue (unPostSlug vp.validSlug)))
        , ("title = ?", Just (toPersistValue (unPostTitle vp.validTitle)))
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
