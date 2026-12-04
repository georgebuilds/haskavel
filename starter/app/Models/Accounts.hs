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

module Models.Accounts (
  AccountRecord (..),
  AccountRecordId,
  EntityField (..),
  Key (..),
  Unique (..),
  entityDefs,
  toDomainUserId,
  loadAccountById,
  findAccountByEmail,
) where

import Control.Monad.IO.Class (MonadIO)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (Entity, EntityDef, Unique, entityDef, get, getBy)
import Database.Persist.Sql (EntityField, Key, SqlPersistT, fromSqlKey, toSqlKey)
import Database.Persist.TH (mkPersist, persistLowerCase, share, sqlSettings)
import Domain.Posts (UserId (..))

share
  [mkPersist sqlSettings]
  [persistLowerCase|
AccountRecord sql=account_record
  email Text
  displayName Text sql=display_name
  roleTag Text sql=role_tag default='author'
  createdAt UTCTime sql=created_at default=now()
  UniqueAccountEmail email
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy AccountRecord)]

toDomainUserId :: AccountRecordId -> UserId
toDomainUserId key = UserId (fromSqlKey key)

loadAccountById :: MonadIO m => UserId -> SqlPersistT m (Maybe AccountRecord)
loadAccountById uid = get (toSqlKey uid.unUserId)

findAccountByEmail :: MonadIO m => Text -> SqlPersistT m (Maybe (Entity AccountRecord))
findAccountByEmail = getBy . UniqueAccountEmail
