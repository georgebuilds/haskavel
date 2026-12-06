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

module Models.Attachments (
  PostAttachmentRecord (..),
  PostAttachmentRecordId,
  EntityField (..),
  Key (..),
  Unique (..),
  entityDefs,
  insertPostAttachment,
  listAttachmentsForPost,
  loadAttachmentsForPosts,
  findAttachmentForPost,
  deletePostAttachmentById,
) where

import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Esqueleto.Experimental (
  Entity (..),
  desc,
  from,
  orderBy,
  select,
  table,
  val,
  where_,
  (==.),
  (^.),
 )
import Database.Persist (EntityDef, Unique, delete, entityDef, get, insert)
import Database.Persist.Sql (EntityField, Key, toSqlKey)
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Domain.Posts (PostId (..))
import Haskavel.Data (TxM, batchLoadHasMany, runSql, runSqlStrictList)
import Models.Accounts (AccountRecord, AccountRecordId)
import Models.Publishing (PostRecord, PostRecordId)

share
  [ mkPersistWith
      sqlSettings
      [ entityDef (Proxy :: Proxy PostRecord)
      , entityDef (Proxy :: Proxy AccountRecord)
      ]
  ]
  [persistLowerCase|
PostAttachmentRecord sql=post_attachment
  postId PostRecordId sql=post_id OnDeleteCascade
  uploaderId AccountRecordId sql=uploader_id OnDeleteRestrict
  objectKey Text sql=object_key
  originalFilename Text sql=original_filename
  contentType Text sql=content_type
  byteSize Int64 sql=byte_size
  sha256Hex Text sql=sha256_hex
  createdAt UTCTime sql=created_at default=now()
  UniqueAttachmentObjectKey objectKey
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy PostAttachmentRecord)]

insertPostAttachment :: PostAttachmentRecord -> TxM (Entity PostAttachmentRecord)
insertPostAttachment rec = do
  key <- runSql (insert rec)
  pure (Entity key rec)

listAttachmentsForPost :: PostId -> TxM [Entity PostAttachmentRecord]
listAttachmentsForPost pid =
  runSqlStrictList . select $ do
    att <- from $ table @PostAttachmentRecord
    where_ (att ^. PostAttachmentRecordPostId ==. val (toSqlKey pid.unPostId))
    orderBy [desc (att ^. PostAttachmentRecordCreatedAt), desc (att ^. PostAttachmentRecordId)]
    pure att

-- | Explicit batch loader preventing N+1 queries when rendering post lists with attachments.
loadAttachmentsForPosts :: [PostRecordId] -> TxM (Map PostRecordId [Entity PostAttachmentRecord])
loadAttachmentsForPosts =
  batchLoadHasMany PostAttachmentRecordPostId postAttachmentRecordPostId

-- | Looks up an attachment strictly scoped to its owning postId so cross-post IDOR fails closed.
findAttachmentForPost :: PostId -> Int64 -> TxM (Maybe (Entity PostAttachmentRecord))
findAttachmentForPost pid rawAttId = do
  let attKey = toSqlKey rawAttId :: PostAttachmentRecordId
      expectedPostKey = toSqlKey pid.unPostId :: PostRecordId
  mRec <- runSql (get attKey)
  pure $ case mRec of
    Just rec | postAttachmentRecordPostId rec == expectedPostKey -> Just (Entity attKey rec)
    _ -> Nothing

deletePostAttachmentById :: PostAttachmentRecordId -> TxM ()
deletePostAttachmentById attKey = runSql (delete attKey)
