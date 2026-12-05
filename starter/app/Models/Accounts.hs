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
  consumeAuthTokenTx,
  markEmailVerifiedTx,
  updatePasswordHashTx,
  revokeAccountSessionsTx,
  accountRecordToPrincipal,
  loadPrincipalByAccountIdTx,
) where

import Control.Monad (void)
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
  entityDef,
  get,
  getBy,
  insert,
  update,
  (=.),
 )
import Database.Persist.Sql (EntityField, Key, SqlPersistT, fromSqlKey, toSqlKey)
import Database.Persist.TH (mkPersist, persistLowerCase, share, sqlSettings)
import Database.PostgreSQL.Simple qualified as PG
import Domain.Accounts (DisplayName, EmailAddress, unDisplayName, unEmailAddress)
import Domain.Posts (UserId (..))
import Laravel.Auth (Principal (..))
import Laravel.Auth.Password (PasswordHash)
import Laravel.Auth.Tokens (TokenHash (..))
import Laravel.Data.Tx (DbConstraintError (..), TxM, runSql, tryConstraint, withTxPgConn)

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
  withTxPgConn $ \conn -> do
    let acctInt = fromSqlKey acctId
        purposeTxt = authTokenPurposeText purpose
    void $
      PG.execute
        conn
        "UPDATE auth_token SET consumed_at = ? WHERE account_id = ? AND purpose = ? AND consumed_at IS NULL"
        (now, acctInt, purposeTxt)
    void $
      PG.execute
        conn
        "INSERT INTO auth_token (account_id, purpose, token_hash, expires_at, created_at) VALUES (?, ?, ?, ?, ?)"
        (acctInt, purposeTxt, tokHash.unTokenHash, expiresAt, now)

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
  withTxPgConn $ \conn -> do
    rows <-
      PG.query
        conn
        "UPDATE auth_token SET consumed_at = ? \
        \WHERE token_hash = ? AND purpose = ? AND consumed_at IS NULL AND expires_at > ? \
        \RETURNING account_id"
        (now, tokHash.unTokenHash, authTokenPurposeText purpose, now) ::
        IO [PG.Only Int64]
    pure $ case rows of
      [PG.Only acctInt] -> Just (toSqlKey acctInt)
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
  withTxPgConn $ \conn ->
    case mKeepHash of
      Nothing ->
        PG.execute
          conn
          "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL"
          (now, fromSqlKey acctId)
      Just keepHash ->
        PG.execute
          conn
          "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL AND session_hash <> ?"
          (now, fromSqlKey acctId, keepHash.unTokenHash)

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
