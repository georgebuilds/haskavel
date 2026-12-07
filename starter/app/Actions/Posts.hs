module Actions.Posts (
  ActionError (..),
  actionErrorToAppHttpError,
  createPostAction,
  updatePostAction,
  publishPostAction,
  publishPostActionWithCorrelation,
  deletePostAction,
) where

import Control.Monad (forM_, replicateM, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isAsciiLower, isDigit)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist (Entity (..), delete, get, insert, toPersistValue)
import Database.Persist.Sql (Single (..), SqlPersistT, fromSqlKey, rawSql, toSqlKey)
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  PublishError (..),
  UserId (..),
  ValidatedPostPatch,
  publishPost,
  unPostSubtitle,
  unPostTitle,
  unWordBudget,
 )
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Auth.Tokens (TokenHash (..), generateOpaqueToken, hashOpaqueToken)
import Haskavel.Config (CoreConfig (..), DbDialect (..), detectDatabaseDialect)
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  AppM,
  policyErrorToAppHttpError,
 )
import Haskavel.Data (DbConstraintError (..), runSql, transaction, tryConstraint)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobDefinition (..),
  defaultEnqueueOptions,
  enqueueRawJobTx,
 )
import Haskavel.Services (Clock (..), LogLevel (..), Storage (..), logWithLevel, mkObjectKey)
import Haskavel.Validation (FieldErrors)
import Http.Requests.StorePost (PostDto (..), ValidatedCreatePost (..), toPostDto)
import Jobs.NotifyPostPublished (NotifyPostPublishedPayload (..), notifyPostPublishedJob)
import Models.Accounts (AccountRecordId)
import Models.Attachments (PostAttachmentRecord (..), listAttachmentsForPost)
import Models.Publishing (
  PostPersistenceError (..),
  PostRecord (..),
  PostRecordId,
  loadDomainPost,
  persistPublishedState,
  postRecordToDomain,
  updatePostWithVersion,
 )
import Policies.Post (canCreatePost, canDeletePost, canEditPost, canPublishPost)

data ActionError
  = ActionPolicyError !PolicyError
  | ActionNotFound !Text
  | ActionValidationError !(Map Text Text)
  | ActionFieldErrors !FieldErrors
  | ActionStaleVersion !Int64
  | ActionDomainError !PublishError
  | ActionConflict !Text
  deriving stock (Eq, Show)

actionErrorToAppHttpError :: ActionError -> AppHttpError
actionErrorToAppHttpError err =
  case err of
    ActionPolicyError pErr -> policyErrorToAppHttpError pErr
    ActionNotFound msg -> NotFoundError msg
    ActionValidationError fields -> ValidationError fields
    ActionFieldErrors fe -> FieldValidationError fe
    ActionStaleVersion curVer ->
      StaleVersionConflict
        ( "This post was updated by another session (current version "
            <> T.pack (show curVer)
            <> "). Review the latest changes before saving again."
        )
        curVer
    ActionDomainError AlreadyPublished {} -> ConflictError "Post is already published."
    ActionDomainError EmptyBodyCannotPublish ->
      ValidationError (Map.singleton "body" "Post body cannot be empty when publishing.")
    ActionConflict msg -> ConflictError msg

postEntityToDto :: Entity PostRecord -> PostDto
postEntityToDto (Entity key rec) =
  case postRecordToDomain key rec of
    Right dom -> toPostDto dom
    Left _ ->
      PostDto
        { id = PostId (fromSqlKey key)
        , authorId = UserId (fromSqlKey (postRecordAuthorId rec))
        , slug = postRecordSlug rec
        , title = postRecordTitle rec
        , subtitle = postRecordSubtitle rec
        , embargoDate = postRecordEmbargoDate rec
        , body = postRecordBody rec
        , status = Draft
        , wordBudget = postRecordWordBudget rec
        , version = postRecordVersion rec
        , updatedAt = postRecordUpdatedAt rec
        }

generateRandomSlugSuffix :: IO Text
generateRandomSlugSuffix =
  T.take 12 . (.unTokenHash) . hashOpaqueToken <$> generateOpaqueToken

buildAutoSlug :: Text -> Text -> Text
buildAutoSlug rawTitle suffixTxt =
  let lower = T.toLower (T.strip rawTitle)
      mapped = T.map (\c -> if isAsciiLower c || isDigit c then c else '-') lower
      collapsed = T.intercalate "-" (filter (not . T.null) (T.splitOn "-" mapped))
      base = T.take 80 (if T.null collapsed then "post" else collapsed)
      trimmedBase = T.dropWhileEnd (== '-') (T.dropWhile (== '-') base)
      prefix = if T.null trimmedBase then "post" else trimmedBase
      candidate = prefix <> "-" <> suffixTxt
   in if T.length candidate < 3 then "post-" <> suffixTxt else candidate

createPostAction :: Principal -> ValidatedCreatePost -> AppM (Either ActionError PostDto)
createPostAction actor validInput =
  case (canCreatePost actor, actor.principalAccountId) of
    (Left pErr, _) -> pure (Left (ActionPolicyError pErr))
    (Right (), Nothing) -> pure (Left (ActionPolicyError (PolicyUnauthenticated "posts.create")))
    (Right (), Just acctId) -> do
      clk <- asks (.clock)
      now <- liftIO clk.nowUtc
      suffixes <- liftIO (replicateM 5 generateRandomSlugSuffix)
      let authorKey :: AccountRecordId
          authorKey = toSqlKey acctId
          mkRec slugVal =
            PostRecord
              { postRecordAuthorId = authorKey
              , postRecordSlug = slugVal
              , postRecordTitle = unPostTitle validInput.validTitle
              , postRecordSubtitle = fmap unPostSubtitle validInput.validSubtitle
              , postRecordEditorId = Nothing
              , postRecordBody = validInput.validBody
              , postRecordStatusTag = "Draft"
              , postRecordScheduledFor = Nothing
              , postRecordPublishedAt = Nothing
              , postRecordReviewerId = Nothing
              , postRecordEmbargoDate = validInput.validEmbargoDate
              , postRecordWordBudget = unWordBudget validInput.validWordBudget
              , postRecordVersion = 1
              , postRecordUpdatedAt = now
              }
          insertWithRetry [] =
            pure (Left (Right (ActionConflict "Could not allocate a unique post slug. Please try again.")))
          insertWithRetry (sfx : rest) = do
            let newRec = mkRec (buildAutoSlug (unPostTitle validInput.validTitle) sfx)
            insRes <- tryConstraint (runSql (insert newRec))
            case insRes of
              Right newKey -> pure (Right (postEntityToDto (Entity newKey newRec)))
              Left UniqueConstraintViolation {} -> insertWithRetry rest
              Left otherErr -> pure (Left (Left otherErr))
      txRes <- transaction (insertWithRetry suffixes)
      case txRes of
        Right dto -> pure (Right dto)
        Left (Right actionErr) -> pure (Left actionErr)
        Left (Left dbErr) -> do
          logger <- asks (.logger)
          liftIO $
            logWithLevel
              logger
              LogWarn
              Nothing
              "posts.create.constraint_error"
              (Map.singleton "error" (Aeson.toJSON (T.pack (show dbErr))))
          pure (Left (ActionConflict "Post could not be created due to a database constraint."))

updatePostAction :: Principal -> PostId -> ValidatedPostPatch -> AppM (Either ActionError PostDto)
updatePostAction actor pid validPatch = do
  now <- asks (.clock) >>= liftIO . (.nowUtc)
  transaction $ do
    mDom <- runSql (loadDomainPost pid)
    case mDom of
      Nothing -> pure (Left (ActionNotFound "Post not found."))
      Just domPost ->
        case canEditPost actor domPost of
          Left pErr -> pure (Left (ActionPolicyError pErr))
          Right () -> do
            res <- updatePostWithVersion pid validPatch now
            case res of
              Left (PostPersistValidation fe) -> pure (Left (ActionFieldErrors fe))
              Left (PostPersistStaleVersion curVer) -> pure (Left (ActionStaleVersion curVer))
              Left PostPersistNotFound -> pure (Left (ActionNotFound "Post not found."))
              Left (PostPersistConflict msg) -> pure (Left (ActionConflict msg))
              Right ent -> pure (Right (postEntityToDto ent))

publishPostAction :: Principal -> PostId -> AppM (Either ActionError PostDto)
publishPostAction actor pid = publishPostActionWithCorrelation actor pid Nothing Nothing

publishPostActionWithCorrelation ::
  Principal ->
  PostId ->
  Maybe Text ->
  Maybe Text ->
  AppM (Either ActionError PostDto)
publishPostActionWithCorrelation actor pid mCorrelationId mTraceparent = do
  now <- asks (.clock) >>= liftIO . (.nowUtc)
  transaction $ do
    mDom <- runSql (loadDomainPost pid)
    case mDom of
      Nothing -> pure (Left (ActionNotFound "Post not found."))
      Just domPost ->
        case (canPublishPost actor domPost, actor.principalAccountId) of
          (Left pErr, _) -> pure (Left (ActionPolicyError pErr))
          (Right (), Nothing) ->
            pure (Left (ActionPolicyError (PolicyUnauthenticated "posts.publish")))
          (Right (), Just acctId) ->
            case publishPost (UserId acctId) now domPost of
              Left pubErr -> pure (Left (ActionDomainError pubErr))
              Right publishedDom -> do
                updated <- runSql (persistPublishedState publishedDom)
                if not updated
                  then do
                    mLatest <- runSql (loadDomainPost pid)
                    case mLatest of
                      Nothing -> pure (Left (ActionNotFound "Post not found."))
                      Just latest ->
                        case latest.status of
                          Published existingAt _ ->
                            pure (Left (ActionDomainError (AlreadyPublished existingAt)))
                          _ ->
                            pure (Left (ActionStaleVersion latest.version))
                  else do
                    let basePayload =
                          notifyPostPublishedJob.jobEncodePayload
                            NotifyPostPublishedPayload
                              { nppPostId = pid
                              , nppRecipientAccountId = publishedDom.authorId.unUserId
                              , nppNotifyChannel = "email"
                              }
                        jobPayload =
                          case (basePayload, mTraceparent) of
                            (Object obj, Just tp) -> Object (KM.insert "traceparent" (String tp) obj)
                            _ -> basePayload
                        enqOpts =
                          defaultEnqueueOptions
                            { enqCorrelationId = mCorrelationId
                            , enqIdempotencyKey = Just ("publish-post:" <> T.pack (show pid.unPostId))
                            }
                    enqRes <-
                      enqueueRawJobTx
                        notifyPostPublishedJob.jobDefaultQueue
                        notifyPostPublishedJob.jobTypeName
                        notifyPostPublishedJob.jobPayloadVersion
                        jobPayload
                        enqOpts
                        notifyPostPublishedJob.jobDefaultMaxAttempts
                        (max 1 (ceiling notifyPostPublishedJob.jobDefaultTimeout))
                    case enqRes of
                      Left _jobErr ->
                        pure (Left (ActionConflict "Failed to enqueue post publication notification job."))
                      Right _ -> do
                        let key :: PostRecordId
                            key = toSqlKey pid.unPostId
                        mReloaded <- runSql (get key)
                        case mReloaded of
                          Just rec -> pure (Right (postEntityToDto (Entity key rec)))
                          Nothing ->
                            let dto = toPostDto publishedDom
                             in pure
                                  ( Right
                                      PostDto
                                        { id = dto.id
                                        , authorId = dto.authorId
                                        , slug = dto.slug
                                        , title = dto.title
                                        , subtitle = dto.subtitle
                                        , embargoDate = dto.embargoDate
                                        , body = dto.body
                                        , status = dto.status
                                        , wordBudget = dto.wordBudget
                                        , version = dto.version + 1
                                        , updatedAt = now
                                        }
                                  )

deletePostAction :: Principal -> PostId -> AppM (Either ActionError ())
deletePostAction actor pid = do
  cfg <- asks (.config)
  let isPg = detectDatabaseDialect cfg.databaseUrl == DbPostgres
  txRes <- transaction $ do
    when isPg $
      void
        ( runSql
            ( rawSql
                "SELECT id FROM post_record WHERE id = ? FOR UPDATE"
                [toPersistValue pid.unPostId] ::
                SqlPersistT IO [Single Int64]
            )
        )
    mDom <- runSql (loadDomainPost pid)
    case mDom of
      Nothing -> pure (Left (ActionNotFound "Post not found."))
      Just domPost ->
        case canDeletePost actor domPost of
          Left pErr -> pure (Left (ActionPolicyError pErr))
          Right () -> do
            atts <- listAttachmentsForPost pid
            let objectKeys = [postAttachmentRecordObjectKey rec | Entity _ rec <- atts]
                key :: PostRecordId
                key = toSqlKey pid.unPostId
            runSql (delete key)
            pure (Right objectKeys)
  case txRes of
    Left err -> pure (Left err)
    Right rawKeys -> do
      env <- asks id
      forM_ rawKeys $ \rawKey ->
        case mkObjectKey rawKey of
          Left _ -> pure ()
          Right objKey -> do
            delRes <- liftIO (env.storage.storageDelete objKey)
            case delRes of
              Right () -> pure ()
              Left stErr ->
                liftIO $
                  logWithLevel
                    env.logger
                    LogWarn
                    Nothing
                    "storage.post_delete_cleanup_failed"
                    ( Map.fromList
                        [ ("postId", Aeson.toJSON pid.unPostId)
                        , ("error", Aeson.toJSON (T.pack (show stErr)))
                        ]
                    )
      pure (Right ())
