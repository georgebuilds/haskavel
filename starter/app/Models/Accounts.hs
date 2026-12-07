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
  AuthTokenPurpose (..),
  authTokenPurposeText,
  RegisterAccountError (..),
  insertAccountTx,
  issueAuthTokenTx,
  hasActiveAuthTokenTx,
  consumeAuthTokenTx,
  markEmailVerifiedTx,
  updatePasswordHashTx,
  revokeAccountSessionsTx,
  deleteAccountTx,
  accountRecordToPrincipal,
  loadPrincipalByAccountIdTx,
) where

import Control.Monad.IO.Class (MonadIO)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Database.Persist (
  Entity (..),
  EntityDef,
  Unique,
  delete,
  entityDef,
  get,
  getBy,
  insert,
  update,
  (=.),
 )
import Database.Persist.Sql (
  EntityField,
  Key,
  Single (..),
  SqlPersistT,
  fromSqlKey,
  rawExecute,
  rawExecuteCount,
  rawSql,
  toPersistValue,
  toSqlKey,
 )
import Database.Persist.TH (mkPersist, persistLowerCase, share, sqlSettings)
import Domain.Accounts (DisplayName, EmailAddress, unDisplayName, unEmailAddress)
import Domain.Posts (UserId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (PasswordHash)
import Haskavel.Auth.Tokens (TokenHash (..))
import Haskavel.Data.Tx (DbConstraintError (..), TxM, runSql, tryConstraint)

share
  [mkPersist sqlSettings]
  [persistLowerCase|
AccountRecord sql=account_record
  email Text
  displayName Text sql=display_name
  roleTag Text sql=role_tag default='author'
  passwordHash PasswordHash sql=password_hash default=''
  emailVerifiedAt UTCTime Maybe sql=email_verified_at
  updatedAt UTCTime sql=updated_at default=now()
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
findAccountByEmail = getBy . UniqueAccountEmail . T.toLower . T.strip

data AuthTokenPurpose
  = PurposeEmailVerification
  | PurposePasswordReset
  deriving stock (Eq, Show)

authTokenPurposeText :: AuthTokenPurpose -> Text
authTokenPurposeText purpose =
  case purpose of
    PurposeEmailVerification -> "email_verification"
    PurposePasswordReset -> "password_reset"

data RegisterAccountError
  = EmailAlreadyTaken
  deriving stock (Eq, Show)

-- | Inserts a new account_record inside TxM, mapping PostgreSQL 23505 via tryConstraint.
insertAccountTx ::
  EmailAddress ->
  DisplayName ->
  PasswordHash ->
  UTCTime ->
  TxM (Either RegisterAccountError AccountRecordId)
insertAccountTx emailAddr displayNm pwdHash now = do
  res <-
    tryConstraint . runSql . insert $
      AccountRecord
        { accountRecordEmail = unEmailAddress emailAddr
        , accountRecordDisplayName = unDisplayName displayNm
        , accountRecordRoleTag = "author"
        , accountRecordPasswordHash = pwdHash
        , accountRecordEmailVerifiedAt = Nothing
        , accountRecordUpdatedAt = now
        , accountRecordCreatedAt = now
        }
  pure $ case res of
    Right key -> Right key
    Left (UniqueConstraintViolation _ _) -> Left EmailAlreadyTaken
    Left _ -> Left EmailAlreadyTaken

-- | Invalidates previous unconsumed tokens for (account_id, purpose) and inserts a fresh SHA-256 TokenHash.
issueAuthTokenTx ::
  AccountRecordId ->
  AuthTokenPurpose ->
  TokenHash ->
  UTCTime ->
  UTCTime ->
  TxM ()
issueAuthTokenTx acctId purpose tokHash expiresAt now =
  runSql $ do
    let acctInt = fromSqlKey acctId
        purposeTxt = authTokenPurposeText purpose
    rawExecute
      "UPDATE auth_token SET consumed_at = ? WHERE account_id = ? AND purpose = ? AND consumed_at IS NULL"
      [toPersistValue now, toPersistValue acctInt, toPersistValue purposeTxt]
    rawExecute
      "INSERT INTO auth_token (account_id, purpose, token_hash, expires_at, created_at) VALUES (?, ?, ?, ?, ?)"
      [ toPersistValue acctInt
      , toPersistValue purposeTxt
      , toPersistValue tokHash.unTokenHash
      , toPersistValue expiresAt
      , toPersistValue now
      ]

hasActiveAuthTokenTx ::
  AuthTokenPurpose ->
  TokenHash ->
  UTCTime ->
  TxM Bool
hasActiveAuthTokenTx purpose tokHash now =
  runSql $ do
    rows <-
      rawSql
        "SELECT 1 FROM auth_token \
        \WHERE token_hash = ? AND purpose = ? AND consumed_at IS NULL AND expires_at > ? \
        \LIMIT 1"
        [ toPersistValue tokHash.unTokenHash
        , toPersistValue (authTokenPurposeText purpose)
        , toPersistValue now
        ] ::
        SqlPersistT IO [Single Int]
    pure (not (null rows))

{- | Atomically consumes a matching unconsumed, unexpired token via
UPDATE auth_token SET consumed_at = ? WHERE token_hash = ? AND purpose = ?
  AND consumed_at IS NULL AND expires_at > ? RETURNING account_id.
-}
consumeAuthTokenTx ::
  AuthTokenPurpose ->
  TokenHash ->
  UTCTime ->
  TxM (Maybe AccountRecordId)
consumeAuthTokenTx purpose tokHash now =
  runSql $ do
    rows <-
      rawSql
        "UPDATE auth_token SET consumed_at = ? \
        \WHERE token_hash = ? AND purpose = ? AND consumed_at IS NULL AND expires_at > ? \
        \RETURNING account_id"
        [ toPersistValue now
        , toPersistValue tokHash.unTokenHash
        , toPersistValue (authTokenPurposeText purpose)
        , toPersistValue now
        ] ::
        SqlPersistT IO [Single Int64]
    pure $ case rows of
      [Single acctInt] -> Just (toSqlKey acctInt)
      _ -> Nothing

markEmailVerifiedTx :: AccountRecordId -> UTCTime -> TxM ()
markEmailVerifiedTx acctId now =
  runSql $
    update
      acctId
      [ AccountRecordEmailVerifiedAt =. Just now
      , AccountRecordUpdatedAt =. now
      ]

updatePasswordHashTx :: AccountRecordId -> PasswordHash -> UTCTime -> TxM ()
updatePasswordHashTx acctId newHash now =
  runSql $
    update
      acctId
      [ AccountRecordPasswordHash =. newHash
      , AccountRecordUpdatedAt =. now
      ]

-- | Revokes active sessions for an account atomically inside the caller's TxM transaction.
revokeAccountSessionsTx :: AccountRecordId -> Maybe TokenHash -> UTCTime -> TxM Int64
revokeAccountSessionsTx acctId mKeepHash now =
  runSql $
    case mKeepHash of
      Nothing ->
        rawExecuteCount
          "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL"
          [toPersistValue now, toPersistValue (fromSqlKey acctId)]
      Just keepHash ->
        rawExecuteCount
          "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL AND session_hash <> ?"
          [toPersistValue now, toPersistValue (fromSqlKey acctId), toPersistValue keepHash.unTokenHash]

-- | Deletes an account record inside TxM, returning True when a row existed and was deleted.
deleteAccountTx :: AccountRecordId -> TxM Bool
deleteAccountTx acctId =
  runSql $ do
    mExisting <- get acctId
    case mExisting of
      Nothing -> pure False
      Just _ -> do
        delete acctId
        pure True

accountRecordToPrincipal :: AccountRecordId -> AccountRecord -> Maybe Text -> Principal
accountRecordToPrincipal acctKey rec mSessionId =
  let acctInt = fromSqlKey acctKey
   in Principal
        { principalId = T.pack (show acctInt)
        , principalAccountId = Just acctInt
        , principalEmail = Just (accountRecordEmail rec)
        , principalDisplayName = Just (accountRecordDisplayName rec)
        , principalRoles = [accountRecordRoleTag rec]
        , principalEmailVerified = isJust (accountRecordEmailVerifiedAt rec)
        , principalSessionId = mSessionId
        }

loadPrincipalByAccountIdTx :: Int64 -> TxM (Maybe Principal)
loadPrincipalByAccountIdTx acctInt = do
  let key :: AccountRecordId
      key = toSqlKey acctInt
  mRec <- runSql (get key)
  pure (fmap (\rec -> accountRecordToPrincipal key rec Nothing) mRec)
