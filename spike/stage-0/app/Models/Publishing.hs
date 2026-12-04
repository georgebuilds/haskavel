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

module Models.Publishing
  ( PostRecord (..)
  , PostRecordId
  , EntityField (..)
  , Key (..)
  , entityDefs
  , selectPostsByAuthor
  , postRecordToDomain
  ) where

import Control.Monad.IO.Class (MonadIO)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Esqueleto.Experimental
  ( Entity (..)
  , SqlPersistT
  , from
  , select
  , table
  , val
  , where_
  , (==.)
  , (^.)
  )
import Database.Persist (EntityDef, entityDef)
import Database.Persist.Sql (EntityField, Key, fromSqlKey)
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , TitleError
  , mkPostTitle
  )
import Models.Accounts (AccountRecord, AccountRecordId, toDomainUserId)

-- mkPersistWith receives AccountRecord's EntityDef so the cross-module
-- AccountRecordId foreign references resolve without a mutual import.
share
  [mkPersistWith sqlSettings [entityDef (Proxy :: Proxy AccountRecord)]]
  [persistLowerCase|
PostRecord sql=posts
  authorId AccountRecordId
  title Text
  subtitle Text Maybe
  body Text
  statusTag Text
  scheduledAt UTCTime Maybe
  publishedAt UTCTime Maybe
  publishedById AccountRecordId Maybe
  updatedAt UTCTime
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy PostRecord)]

selectPostsByAuthor :: MonadIO m => AccountRecordId -> SqlPersistT m [Entity PostRecord]
selectPostsByAuthor authorKey =
  select $ do
    post <- from $ table @PostRecord
    where_ (post ^. PostRecordAuthorId ==. val authorKey)
    pure post

postRecordToDomain :: PostRecordId -> PostRecord -> Either TitleError DomainPost
postRecordToDomain key rec = do
  validTitle <- mkPostTitle (postRecordTitle rec)
  let domStatus =
        case (postRecordStatusTag rec, postRecordScheduledAt rec, postRecordPublishedAt rec, postRecordPublishedById rec) of
          ("published", _, Just pubAt, Just pubBy) -> Published pubAt (toDomainUserId pubBy)
          ("scheduled", Just schedAt, _, _)        -> Scheduled schedAt
          _                                        -> Draft
  pure
    DomainPost
      { postId = PostId (fromSqlKey key)
      , authorId = toDomainUserId (postRecordAuthorId rec)
      , title = validTitle
      , subtitle = postRecordSubtitle rec
      , body = postRecordBody rec
      , status = domStatus
      }
