module Actions.Attachments (
  AttachmentActionError (..),
  AuthorizedDownload (..),
  generateAttachmentKey,
  attachmentEntityToDto,
  listPostAttachments,
  attachFileToPost,
  authorizeAttachmentDownload,
  deleteAttachment,
) where

import Control.Exception (
  SomeAsyncException,
  SomeException,
  fromException,
  mask,
  onException,
  throwIO,
  try,
  uninterruptibleMask_,
 )
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson qualified as Aeson
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Database.Persist (Entity (..))
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Posts (PostId (..), UserId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Policy (PolicyError)
import Haskavel.Core.App (AppEnv (..), AppM, runAppM)
import Haskavel.Data (TxInfrastructureError (..), runSql, transaction)
import Haskavel.Services (
  Clock (..),
  LogLevel (..),
  ObjectKey,
  Storage (..),
  logWithLevel,
  mkObjectKey,
  unObjectKey,
 )
import Haskavel.Storage.Upload (
  ParsedMultipartUpload (..),
  UploadError (..),
  UploadPolicy (..),
  UploadedFile (..),
  generateObjectKey,
  parseStreamingUpload,
 )
import Http.Requests.Attachment (AttachmentDto (..), AttachmentId (..), toAttachmentDto)
import Models.Attachments (
  PostAttachmentRecord (..),
  deletePostAttachmentById,
  findAttachmentForPost,
  insertPostAttachment,
  listAttachmentsForPost,
 )
import Models.Publishing (loadDomainPost)
import Network.Wai qualified as Wai
import Policies.Attachment (canDeleteAttachment, canDownloadAttachment, canUploadAttachment)

data AttachmentActionError
  = AttachmentPostNotFound
  | AttachmentNotFound
  | AttachmentForbidden !PolicyError
  | AttachmentCsrfInvalid
  | AttachmentUploadRejected !UploadError
  | AttachmentPersistenceFailed !Text
  deriving stock (Eq, Show)

-- | Server-internal download descriptor. Never exported to Inertia props or JSON.
data AuthorizedDownload = AuthorizedDownload
  { dlObjectKey :: !ObjectKey
  , dlOriginalFilename :: !Text
  , dlContentType :: !Text
  , dlByteSize :: !Int64
  }
  deriving stock (Eq, Show)

generateAttachmentKey :: PostId -> Text -> IO ObjectKey
generateAttachmentKey pid verifiedMime =
  generateObjectKey ("attachments/" <> T.pack (show pid.unPostId)) verifiedMime

attachmentEntityToDto ::
  (PostId -> AttachmentId -> Text) ->
  Entity PostAttachmentRecord ->
  AttachmentDto
attachmentEntityToDto mkDownloadUrl (Entity attKey rec) =
  let attId = AttachmentId (fromSqlKey attKey)
      pid = PostId (fromSqlKey (postAttachmentRecordPostId rec))
   in toAttachmentDto
        attId
        pid
        (postAttachmentRecordOriginalFilename rec)
        (postAttachmentRecordContentType rec)
        (postAttachmentRecordByteSize rec)
        (mkDownloadUrl pid attId)
        (postAttachmentRecordCreatedAt rec)

listPostAttachments :: PostId -> (PostId -> AttachmentId -> Text) -> AppM [AttachmentDto]
listPostAttachments pid mkDownloadUrl = do
  mPool <- asks (.dbPool)
  case mPool of
    Nothing -> pure []
    Just _ -> do
      res <- transaction (Right @() <$> listAttachmentsForPost pid)
      case res of
        Left () -> pure []
        Right entities -> pure (map (attachmentEntityToDto mkDownloadUrl) entities)

{- | Verifies post existence and edit permission before streaming bytes to storage.
Runs storagePutStream strictly outside TxM, inserts metadata inside TxM,
and executes compensating storageDelete outside TxM if the database write fails.
-}
attachFileToPost ::
  Principal ->
  UserId ->
  PostId ->
  UploadPolicy ->
  (PostId -> AttachmentId -> Text) ->
  (Map Text Text -> IO Bool) ->
  Wai.Request ->
  AppM (Either AttachmentActionError AttachmentDto)
attachFileToPost principal uploaderId pid policy mkDownloadUrl verifyMultipartCsrf req = do
  mPool <- asks (.dbPool)
  case mPool of
    Nothing -> pure (Left (AttachmentPersistenceFailed "Database pool is not configured."))
    Just _ -> do
      authCheck <- transaction $ do
        mPost <- runSql (loadDomainPost pid)
        pure $ case mPost of
          Nothing -> Left AttachmentPostNotFound
          Just post ->
            case canUploadAttachment principal post of
              Left polErr -> Left (AttachmentForbidden polErr)
              Right () -> Right post
      case authCheck of
        Left err -> pure (Left err)
        Right _post -> do
          env <- asks id
          parsed <-
            liftIO (parseStreamingUpload env.storage policy "attachment" (generateAttachmentKey pid) req)
          case parsed of
            Left uploadErr -> pure (Left (AttachmentUploadRejected uploadErr))
            Right ParsedMultipartUpload {multipartParams, multipartFile = uf} ->
              liftIO $
                mask $ \restore -> do
                  let cleanupOnFail reason =
                        uninterruptibleMask_ (runAppM env (compensatingDelete env uf.uploadedObjectKey reason))
                      runPostUpload = do
                        csrfOk <- verifyMultipartCsrf multipartParams
                        if not csrfOk
                          then do
                            cleanupOnFail "csrf_rejected"
                            pure (Left AttachmentCsrfInvalid)
                          else do
                            now <- env.clock.nowUtc
                            let rec =
                                  PostAttachmentRecord
                                    { postAttachmentRecordPostId = toSqlKey pid.unPostId
                                    , postAttachmentRecordUploaderId = toSqlKey uploaderId.unUserId
                                    , postAttachmentRecordObjectKey = unObjectKey uf.uploadedObjectKey
                                    , postAttachmentRecordOriginalFilename = uf.uploadedOriginalFilename
                                    , postAttachmentRecordContentType = uf.uploadedContentType
                                    , postAttachmentRecordByteSize = uf.uploadedByteSize
                                    , postAttachmentRecordSha256Hex = uf.uploadedSha256Hex
                                    , postAttachmentRecordCreatedAt = now
                                    }
                            dbRes <-
                              try @SomeException . runAppM env . transaction $
                                Right @AttachmentActionError <$> insertPostAttachment rec
                            case dbRes of
                              Left ex
                                | Just (_ :: SomeAsyncException) <- fromException ex ->
                                    throwIO ex
                                | Just (TxCommitOutcomeUnknown _) <- fromException @TxInfrastructureError ex -> do
                                    logWithLevel
                                      env.logger
                                      LogWarn
                                      Nothing
                                      "storage.upload_commit_outcome_unknown"
                                      ( Map.fromList
                                          [ ("objectKey", Aeson.toJSON (unObjectKey uf.uploadedObjectKey))
                                          , ("error", Aeson.toJSON (T.pack (show ex)))
                                          ]
                                      )
                                    pure (Left (AttachmentPersistenceFailed "Attachment commit outcome is unknown."))
                                | otherwise -> do
                                    cleanupOnFail "db_insert_failed"
                                    pure (Left (AttachmentPersistenceFailed "Failed to persist uploaded attachment."))
                              Right (Left err) -> do
                                cleanupOnFail "tx_rejected"
                                pure (Left err)
                              Right (Right savedEntity) ->
                                pure (Right (attachmentEntityToDto mkDownloadUrl savedEntity))
                  restore runPostUpload `onException` cleanupOnFail "post_upload_exception"

authorizeAttachmentDownload ::
  Principal ->
  PostId ->
  AttachmentId ->
  AppM (Either AttachmentActionError AuthorizedDownload)
authorizeAttachmentDownload principal pid attId = do
  mPool <- asks (.dbPool)
  case mPool of
    Nothing -> pure (Left AttachmentNotFound)
    Just _ ->
      transaction $ do
        mPost <- runSql (loadDomainPost pid)
        case mPost of
          Nothing -> pure (Left AttachmentPostNotFound)
          Just post ->
            case canDownloadAttachment principal post of
              Left polErr -> pure (Left (AttachmentForbidden polErr))
              Right () -> do
                mAtt <- findAttachmentForPost pid attId.unAttachmentId
                case mAtt of
                  Nothing -> pure (Left AttachmentNotFound)
                  Just (Entity _ rec) ->
                    case mkObjectKey (postAttachmentRecordObjectKey rec) of
                      Left _ -> pure (Left AttachmentNotFound)
                      Right objKey ->
                        pure . Right $
                          AuthorizedDownload
                            { dlObjectKey = objKey
                            , dlOriginalFilename = postAttachmentRecordOriginalFilename rec
                            , dlContentType = postAttachmentRecordContentType rec
                            , dlByteSize = postAttachmentRecordByteSize rec
                            }

deleteAttachment ::
  Principal ->
  PostId ->
  AttachmentId ->
  AppM (Either AttachmentActionError ())
deleteAttachment principal pid attId = do
  mPool <- asks (.dbPool)
  case mPool of
    Nothing -> pure (Left AttachmentNotFound)
    Just _ -> do
      txRes <- transaction $ do
        mPost <- runSql (loadDomainPost pid)
        case mPost of
          Nothing -> pure (Left AttachmentPostNotFound)
          Just post ->
            case canDeleteAttachment principal post of
              Left polErr -> pure (Left (AttachmentForbidden polErr))
              Right () -> do
                mAtt <- findAttachmentForPost pid attId.unAttachmentId
                case mAtt of
                  Nothing -> pure (Left AttachmentNotFound)
                  Just (Entity attKey rec) -> do
                    deletePostAttachmentById attKey
                    pure (Right (postAttachmentRecordObjectKey rec))
      case txRes of
        Left err -> pure (Left err)
        Right rawKey -> do
          env <- asks id
          case mkObjectKey rawKey of
            Right objKey -> compensatingDelete env objKey "attachment_deleted"
            Left _ -> pure ()
          pure (Right ())

compensatingDelete :: AppEnv -> ObjectKey -> Text -> AppM ()
compensatingDelete env key reason = do
  delRes <- liftIO (env.storage.storageDelete key)
  case delRes of
    Right () -> pure ()
    Left stErr ->
      liftIO $
        logWithLevel
          env.logger
          LogWarn
          Nothing
          "storage.compensating_delete_failed"
          ( Map.fromList
              [ ("reason", Aeson.toJSON reason)
              , ("error", Aeson.toJSON (T.pack (show stErr)))
              ]
          )
