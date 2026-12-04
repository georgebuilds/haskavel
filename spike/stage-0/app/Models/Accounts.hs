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

module Models.Accounts
  ( AccountRecord (..)
  , AccountRecordId
  , EntityField (..)
  , Key (..)
  , entityDefs
  , toDomainUserId
  ) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (EntityDef, entityDef)
import Database.Persist.Sql (EntityField, Key, fromSqlKey)
import Database.Persist.TH (mkPersist, persistLowerCase, share, sqlSettings)
import Domain.Posts (UserId (..))

share
  [mkPersist sqlSettings]
  [persistLowerCase|
AccountRecord sql=accounts
  email Text
  displayName Text
  roleTag Text
  createdAt UTCTime
  UniqueAccountEmail email
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy AccountRecord)]

toDomainUserId :: AccountRecordId -> UserId
toDomainUserId key = UserId (fromSqlKey key)
