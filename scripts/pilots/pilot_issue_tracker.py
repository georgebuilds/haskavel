#!/usr/bin/env python3
"""Pilot A (pilot-issue-tracker): external SQLite + Inertia v3 + Vue 3 verification harness."""

from __future__ import annotations

import argparse
import json
import os
import sys
import tempfile
import time
from pathlib import Path
from typing import Any

from common import (
    REPO_ROOT,
    install_and_build_frontend,
    parse_json_stdout,
    resolve_cli_bin,
    run_cmd,
    run_fourmolu_check,
    scan_no_starter_references,
    write_file,
    write_json,
    write_pilot_cabal_local,
)


MIGRATION_0010_PG = """\
CREATE TABLE issue_record (
  id BIGSERIAL PRIMARY KEY,
  issue_key TEXT NOT NULL UNIQUE,
  title TEXT NOT NULL,
  description TEXT NOT NULL,
  status_tag TEXT NOT NULL DEFAULT 'Open' CHECK (status_tag IN ('Open', 'InProgress', 'Closed')),
  due_date DATE NULL,
  reporter_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  assignee_id BIGINT NULL REFERENCES account_record(id) ON DELETE SET NULL,
  version BIGINT NOT NULL DEFAULT 1 CHECK (version >= 1),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_issue_record_reporter ON issue_record (reporter_id, updated_at DESC);
"""

MIGRATION_0010_SQLITE = """\
CREATE TABLE issue_record (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  issue_key TEXT NOT NULL UNIQUE,
  title TEXT NOT NULL,
  description TEXT NOT NULL,
  status_tag TEXT NOT NULL DEFAULT 'Open' CHECK (status_tag IN ('Open', 'InProgress', 'Closed')),
  due_date DATE NULL,
  reporter_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  assignee_id INTEGER NULL REFERENCES account_record(id) ON DELETE SET NULL,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_issue_record_reporter ON issue_record (reporter_id, updated_at DESC);
"""

MIGRATION_0011_PG = """\
CREATE TABLE issue_attachment (
  id BIGSERIAL PRIMARY KEY,
  issue_id BIGINT NOT NULL REFERENCES issue_record(id) ON DELETE CASCADE,
  uploader_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  object_key TEXT NOT NULL UNIQUE,
  original_filename TEXT NOT NULL,
  content_type TEXT NOT NULL,
  byte_size BIGINT NOT NULL CHECK (byte_size > 0),
  sha256_hex TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_issue_attachment_issue_id ON issue_attachment (issue_id, created_at DESC);
"""

MIGRATION_0011_SQLITE = """\
CREATE TABLE issue_attachment (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  issue_id INTEGER NOT NULL REFERENCES issue_record(id) ON DELETE CASCADE,
  uploader_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  object_key TEXT NOT NULL UNIQUE,
  original_filename TEXT NOT NULL,
  content_type TEXT NOT NULL,
  byte_size INTEGER NOT NULL CHECK (byte_size > 0),
  sha256_hex TEXT NOT NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_issue_attachment_issue_id ON issue_attachment (issue_id, created_at DESC);
"""

DOMAIN_ISSUES_HS = """\
{-# LANGUAGE DerivingVia #-}

module Domain.Issues (
  IssueId (..),
  IssueAttachmentId (..),
  IssueKey,
  mkIssueKey,
  unIssueKey,
  IssueTitle,
  mkIssueTitle,
  unIssueTitle,
  ExpectedIssueVersion,
  mkExpectedIssueVersion,
  unExpectedIssueVersion,
  IssueStatus (..),
  issueStatusToText,
  parseIssueStatus,
  DomainIssue (..),
  issueIdContract,
  issueAttachmentIdContract,
  issueStatusContract,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAsciiUpper, isDigit)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Haskavel.Contract (
  HasContract (..),
  ValueContract,
  ViaContract (..),
  emptyVariant,
  idContract,
  taggedSumContract,
 )
import Haskavel.Routing (HasParamTsType (..))
import Servant.API (FromHttpApiData (..), ToHttpApiData (..))
import Text.Read (readMaybe)

newtype IssueId = IssueId {unIssueId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueId)

instance HasParamTsType IssueId where
  paramHaskellType _ = "IssueId"
  paramTsType _ = "IssueId"

instance HasContract IssueId where
  contract = issueIdContract

issueIdContract :: ValueContract IssueId
issueIdContract =
  idContract
    "IssueId"
    (\\(IssueId n) -> T.pack (show n))
    ( \\t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | n > 0 -> Right (IssueId n)
          _ -> Left ("Invalid IssueId: " <> t)
    )

instance ToHttpApiData IssueId where
  toUrlPiece (IssueId n) = T.pack (show n)

instance FromHttpApiData IssueId where
  parseUrlPiece raw =
    case readMaybe (T.unpack raw) of
      Just n | n > 0 -> Right (IssueId n)
      _ -> Left "Invalid issue identifier"

newtype IssueAttachmentId = IssueAttachmentId {unIssueAttachmentId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueAttachmentId)

instance HasParamTsType IssueAttachmentId where
  paramHaskellType _ = "IssueAttachmentId"
  paramTsType _ = "IssueAttachmentId"

instance HasContract IssueAttachmentId where
  contract = issueAttachmentIdContract

issueAttachmentIdContract :: ValueContract IssueAttachmentId
issueAttachmentIdContract =
  idContract
    "IssueAttachmentId"
    (\\(IssueAttachmentId n) -> T.pack (show n))
    ( \\t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | n > 0 -> Right (IssueAttachmentId n)
          _ -> Left ("Invalid IssueAttachmentId: " <> t)
    )

instance ToHttpApiData IssueAttachmentId where
  toUrlPiece (IssueAttachmentId n) = T.pack (show n)

instance FromHttpApiData IssueAttachmentId where
  parseUrlPiece raw =
    case readMaybe (T.unpack raw) of
      Just n | n > 0 -> Right (IssueAttachmentId n)
      _ -> Left "Invalid issue attachment identifier"

newtype IssueKey = IssueKey Text
  deriving stock (Eq, Ord, Show)

unIssueKey :: IssueKey -> Text
unIssueKey (IssueKey k) = k

mkIssueKey :: Text -> Either Text IssueKey
mkIssueKey raw =
  let trimmed = T.toUpper (T.strip raw)
      (prefix, rest) = T.breakOn "-" trimmed
      digits = T.drop 1 rest
   in if T.length prefix >= 2
        && T.length prefix <= 8
        && T.all isAsciiUpper prefix
        && not (T.null digits)
        && T.length digits <= 6
        && T.all isDigit digits
        then Right (IssueKey trimmed)
        else Left "Issue key must match PROJ-123 format."

newtype IssueTitle = IssueTitle Text
  deriving stock (Eq, Ord, Show)

unIssueTitle :: IssueTitle -> Text
unIssueTitle (IssueTitle t) = t

mkIssueTitle :: Text -> Either Text IssueTitle
mkIssueTitle raw =
  let trimmed = T.strip raw
   in if T.length trimmed < 3
        then Left "Issue title must be at least 3 characters."
        else
          if T.length trimmed > 140
            then Left "Issue title must be at most 140 characters."
            else Right (IssueTitle trimmed)

newtype ExpectedIssueVersion = ExpectedIssueVersion Int64
  deriving stock (Eq, Ord, Show)

unExpectedIssueVersion :: ExpectedIssueVersion -> Int64
unExpectedIssueVersion (ExpectedIssueVersion v) = v

mkExpectedIssueVersion :: Int64 -> Either Text ExpectedIssueVersion
mkExpectedIssueVersion v
  | v >= 1 = Right (ExpectedIssueVersion v)
  | otherwise = Left "Expected version must be at least 1."

data IssueStatus
  = IssueOpen
  | IssueInProgress
  | IssueClosed
  deriving stock (Eq, Ord, Show, Enum, Bounded)
  deriving (ToJSON, FromJSON) via (ViaContract IssueStatus)

issueStatusToText :: IssueStatus -> Text
issueStatusToText st =
  case st of
    IssueOpen -> "Open"
    IssueInProgress -> "InProgress"
    IssueClosed -> "Closed"

parseIssueStatus :: Text -> Either Text IssueStatus
parseIssueStatus raw =
  case T.strip raw of
    "Open" -> Right IssueOpen
    "InProgress" -> Right IssueInProgress
    "Closed" -> Right IssueClosed
    other -> Left ("Unknown issue status: " <> other)

instance HasContract IssueStatus where
  contract = issueStatusContract

issueStatusContract :: ValueContract IssueStatus
issueStatusContract =
  taggedSumContract
    "IssueStatus"
    "tag"
    [ emptyVariant "Open" IssueOpen (== IssueOpen)
    , emptyVariant "InProgress" IssueInProgress (== IssueInProgress)
    , emptyVariant "Closed" IssueClosed (== IssueClosed)
    ]

data DomainIssue = DomainIssue
  { issueId :: !IssueId
  , issueKey :: !IssueKey
  , issueTitle :: !IssueTitle
  , issueDescription :: !Text
  , issueStatus :: !IssueStatus
  , issueDueDate :: !(Maybe Day)
  , issueReporterId :: !Int64
  , issueAssigneeId :: !(Maybe Int64)
  , issueVersion :: !Int64
  , issueCreatedAt :: !UTCTime
  , issueUpdatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
"""

MODELS_ISSUE_HS = """\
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

module Models.Issue (
  IssueRecord (..),
  IssueRecordId,
  IssueAttachmentRecord (..),
  IssueAttachmentRecordId,
  EntityField (..),
  Key (..),
  Unique (..),
  entityDefs,
  IssueUpdateError (..),
  recordToDomainIssue,
  insertIssueTx,
  loadIssueTx,
  listIssuesTx,
  updateIssueWithPatchTx,
  insertIssueAttachmentTx,
  listIssueAttachmentsTx,
  findIssueAttachmentTx,
  deleteIssueAttachmentTx,
) where

import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Database.Persist (
  Entity (..),
  EntityDef,
  SelectOpt (Desc),
  Unique,
  delete,
  entityDef,
  get,
  insert,
  selectList,
  (==.),
 )
import Database.Persist.Sql (
  EntityField,
  Key,
  fromSqlKey,
  rawExecuteCount,
  toPersistValue,
  toSqlKey,
 )
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Domain.Issues (
  DomainIssue (..),
  ExpectedIssueVersion,
  IssueAttachmentId (..),
  IssueId (..),
  IssueKey,
  IssueStatus (..),
  IssueTitle,
  issueStatusToText,
  mkIssueKey,
  mkIssueTitle,
  parseIssueStatus,
  unExpectedIssueVersion,
  unIssueKey,
  unIssueTitle,
 )
import Haskavel.Contract (Patch (..))
import Haskavel.Data (TxM, applyPatchValue, runSql, tryConstraint)
import Haskavel.Data.Tx (DbConstraintError (..))
import Models.Accounts (AccountRecord, AccountRecordId)

share
  [mkPersistWith sqlSettings [entityDef (Proxy :: Proxy AccountRecord)]]
  [persistLowerCase|
IssueRecord sql=issue_record
  issueKey Text sql=issue_key
  title Text
  description Text
  statusTag Text sql=status_tag default='Open'
  dueDate Day Maybe sql=due_date
  reporterId AccountRecordId sql=reporter_id OnDeleteRestrict
  assigneeId AccountRecordId Maybe sql=assignee_id OnDeleteSetNull
  version Int64 default=1
  createdAt UTCTime sql=created_at default=now()
  updatedAt UTCTime sql=updated_at default=now()
  UniqueIssueKey issueKey
  deriving Eq Show

IssueAttachmentRecord sql=issue_attachment
  issueId IssueRecordId sql=issue_id OnDeleteCascade
  uploaderId AccountRecordId sql=uploader_id OnDeleteRestrict
  objectKey Text sql=object_key
  originalFilename Text sql=original_filename
  contentType Text sql=content_type
  byteSize Int64 sql=byte_size
  sha256Hex Text sql=sha256_hex
  createdAt UTCTime sql=created_at default=now()
  UniqueIssueAttachmentObjectKey objectKey
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs =
  [ entityDef (Proxy :: Proxy IssueRecord)
  , entityDef (Proxy :: Proxy IssueAttachmentRecord)
  ]

data IssueUpdateError
  = IssueNotFound
  | IssueVersionConflict
  | IssueKeyTaken
  deriving stock (Eq, Show)

recordToDomainIssue :: Entity IssueRecord -> DomainIssue
recordToDomainIssue (Entity key rec) =
  let parsedKey = either (\\_ -> error "invalid stored issue_key") id (mkIssueKey (issueRecordIssueKey rec))
      parsedTitle = either (\\_ -> error "invalid stored title") id (mkIssueTitle (issueRecordTitle rec))
      parsedStatus = either (const IssueOpen) id (parseIssueStatus (issueRecordStatusTag rec))
   in DomainIssue
        { issueId = IssueId (fromSqlKey key)
        , issueKey = parsedKey
        , issueTitle = parsedTitle
        , issueDescription = issueRecordDescription rec
        , issueStatus = parsedStatus
        , issueDueDate = issueRecordDueDate rec
        , issueReporterId = fromSqlKey (issueRecordReporterId rec)
        , issueAssigneeId = fmap fromSqlKey (issueRecordAssigneeId rec)
        , issueVersion = issueRecordVersion rec
        , issueCreatedAt = issueRecordCreatedAt rec
        , issueUpdatedAt = issueRecordUpdatedAt rec
        }

insertIssueTx ::
  IssueKey ->
  IssueTitle ->
  Text ->
  Maybe Day ->
  Int64 ->
  Maybe Int64 ->
  UTCTime ->
  TxM (Either IssueUpdateError DomainIssue)
insertIssueTx key title desc mDue reporterId mAssignee now = do
  let rec =
        IssueRecord
          { issueRecordIssueKey = unIssueKey key
          , issueRecordTitle = unIssueTitle title
          , issueRecordDescription = desc
          , issueRecordStatusTag = issueStatusToText IssueOpen
          , issueRecordDueDate = mDue
          , issueRecordReporterId = toSqlKey reporterId
          , issueRecordAssigneeId = fmap toSqlKey mAssignee
          , issueRecordVersion = 1
          , issueRecordCreatedAt = now
          , issueRecordUpdatedAt = now
          }
  res <- tryConstraint (runSql (insert rec))
  pure $ case res of
    Left (UniqueConstraintViolation _ _) -> Left IssueKeyTaken
    Left _ -> Left IssueKeyTaken
    Right newKey -> Right (recordToDomainIssue (Entity newKey rec))

loadIssueTx :: IssueId -> TxM (Maybe DomainIssue)
loadIssueTx iid = do
  let k :: IssueRecordId
      k = toSqlKey iid.unIssueId
  mRec <- runSql (get k)
  pure (fmap (recordToDomainIssue . Entity k) mRec)

listIssuesTx :: TxM [DomainIssue]
listIssuesTx = do
  rows <- runSql (selectList [] [Desc IssueRecordUpdatedAt, Desc IssueRecordId])
  pure (map recordToDomainIssue rows)

updateIssueWithPatchTx ::
  IssueId ->
  ExpectedIssueVersion ->
  IssueTitle ->
  Text ->
  IssueStatus ->
  Patch Day ->
  Patch Int64 ->
  UTCTime ->
  TxM (Either IssueUpdateError DomainIssue)
updateIssueWithPatchTx iid expectedVer newTitle newDesc newStatus duePatch assigneePatch now = do
  let k :: IssueRecordId
      k = toSqlKey iid.unIssueId
  mExisting <- runSql (get k)
  case mExisting of
    Nothing -> pure (Left IssueNotFound)
    Just existing -> do
      let nextDue = applyPatchValue duePatch (issueRecordDueDate existing)
          nextAssignee :: Maybe AccountRecordId
          nextAssignee =
            fmap toSqlKey (applyPatchValue assigneePatch (fmap fromSqlKey (issueRecordAssigneeId existing)))
          expectedInt = unExpectedIssueVersion expectedVer
      affected <-
        runSql $
          rawExecuteCount
            "UPDATE issue_record SET title = ?, description = ?, status_tag = ?, due_date = ?, assignee_id = ?, version = version + 1, updated_at = ? WHERE id = ? AND version = ?"
            [ toPersistValue (unIssueTitle newTitle)
            , toPersistValue newDesc
            , toPersistValue (issueStatusToText newStatus)
            , toPersistValue nextDue
            , toPersistValue nextAssignee
            , toPersistValue now
            , toPersistValue iid.unIssueId
            , toPersistValue expectedInt
            ]
      if affected == 0
        then pure (Left IssueVersionConflict)
        else do
          mReloaded <- runSql (get k)
          pure $ case mReloaded of
            Nothing -> Left IssueNotFound
            Just updatedRec -> Right (recordToDomainIssue (Entity k updatedRec))

insertIssueAttachmentTx :: IssueAttachmentRecord -> TxM (Entity IssueAttachmentRecord)
insertIssueAttachmentTx rec = do
  k <- runSql (insert rec)
  pure (Entity k rec)

listIssueAttachmentsTx :: IssueId -> TxM [Entity IssueAttachmentRecord]
listIssueAttachmentsTx iid =
  runSql $
    selectList
      [IssueAttachmentRecordIssueId ==. toSqlKey iid.unIssueId]
      [Desc IssueAttachmentRecordCreatedAt, Desc IssueAttachmentRecordId]

findIssueAttachmentTx :: IssueId -> IssueAttachmentId -> TxM (Maybe (Entity IssueAttachmentRecord))
findIssueAttachmentTx iid aid = do
  let k :: IssueAttachmentRecordId
      k = toSqlKey aid.unIssueAttachmentId
      expectedIssueKey :: IssueRecordId
      expectedIssueKey = toSqlKey iid.unIssueId
  mRec <- runSql (get k)
  pure $ case mRec of
    Just rec | issueAttachmentRecordIssueId rec == expectedIssueKey -> Just (Entity k rec)
    _ -> Nothing

deleteIssueAttachmentTx :: IssueAttachmentRecordId -> TxM ()
deleteIssueAttachmentTx k = runSql (delete k)
"""

POLICIES_ISSUE_HS = """\
module Policies.Issue (
  canViewIssue,
  canEditIssue,
  canDownloadIssueAttachment,
) where

import Domain.Issues (DomainIssue (..))
import Haskavel.Auth (Principal (..), hasRole, isAuthenticated)
import Haskavel.Auth.Policy (PolicyError (..))

isIssueStakeholder :: Principal -> DomainIssue -> Bool
isIssueStakeholder p issue =
  hasRole "admin" p
    || p.principalAccountId == Just issue.issueReporterId
    || (issue.issueAssigneeId /= Nothing && p.principalAccountId == issue.issueAssigneeId)

canViewIssue :: Principal -> DomainIssue -> Either PolicyError ()
canViewIssue p _issue
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "issues.view")
  | otherwise = Right ()

canEditIssue :: Principal -> DomainIssue -> Either PolicyError ()
canEditIssue p issue
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "issues.edit")
  | not p.principalEmailVerified =
      Left (PolicyForbidden "issues.edit" "Verify your email before editing issues.")
  | isIssueStakeholder p issue = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "issues.edit"
            "Only the reporter, assignee, or an admin may modify this issue."
        )

canDownloadIssueAttachment :: Principal -> DomainIssue -> Either PolicyError ()
canDownloadIssueAttachment p issue
  | not (isAuthenticated p) = Left (PolicyUnauthenticated "issues.attachments.download")
  | isIssueStakeholder p issue = Right ()
  | otherwise =
      Left
        ( PolicyForbidden
            "issues.attachments.download"
            "Only the reporter, assignee, or an admin may download issue attachments."
        )
"""

REQUESTS_STORE_ISSUE_HS = """\
{-# LANGUAGE DerivingVia #-}

module Http.Requests.StoreIssue (
  IssueAttachmentDto (..),
  IssueDto (..),
  IssuesIndexProps (..),
  IssueCreateProps (..),
  IssueEditProps (..),
  CreateIssueInput (..),
  ValidatedCreateIssue (..),
  UpdateIssueInput (..),
  ValidatedUpdateIssue (..),
  RegisterPilotInput (..),
  LoginPilotInput (..),
  toIssueDto,
  validateCreateIssue,
  validateUpdateIssue,
  issueExtraDecls,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Domain.Issues (
  DomainIssue (..),
  ExpectedIssueVersion,
  IssueAttachmentId,
  IssueId,
  IssueKey,
  IssueStatus,
  IssueTitle,
  issueAttachmentIdContract,
  issueIdContract,
  issueStatusContract,
  mkExpectedIssueVersion,
  mkIssueKey,
  mkIssueTitle,
  unIssueKey,
  unIssueTitle,
 )
import Haskavel.Contract (
  HasContract (..),
  Patch (..),
  TsDecl,
  ViaContract (..),
  contractDeclsOf,
  int64DecimalContract,
  isoDateContract,
  listContract,
  nullableField,
  objectContract,
  patchField,
  reqField,
  rfc3339UtcContract,
  textContract,
 )
import Haskavel.Validation (
  FieldErrors,
  Validation,
  fromEitherField,
  validationToEither,
 )

data IssueAttachmentDto = IssueAttachmentDto
  { id :: !IssueAttachmentId
  , originalFilename :: !Text
  , contentType :: !Text
  , byteSize :: !Int64
  , downloadUrl :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueAttachmentDto)

instance HasContract IssueAttachmentDto where
  contract =
    objectContract "IssueAttachmentDto" $
      IssueAttachmentDto
        <$> reqField "id" (.id) issueAttachmentIdContract
        <*> reqField "originalFilename" (.originalFilename) textContract
        <*> reqField "contentType" (.contentType) textContract
        <*> reqField "byteSize" (.byteSize) int64DecimalContract
        <*> reqField "downloadUrl" (.downloadUrl) textContract

data IssueDto = IssueDto
  { id :: !IssueId
  , issueKey :: !Text
  , title :: !Text
  , description :: !Text
  , status :: !IssueStatus
  , dueDate :: !(Maybe Day)
  , reporterId :: !Int64
  , assigneeId :: !(Maybe Int64)
  , version :: !Int64
  , updatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueDto)

instance HasContract IssueDto where
  contract =
    objectContract "IssueDto" $
      IssueDto
        <$> reqField "id" (.id) issueIdContract
        <*> reqField "issueKey" (.issueKey) textContract
        <*> reqField "title" (.title) textContract
        <*> reqField "description" (.description) textContract
        <*> reqField "status" (.status) issueStatusContract
        <*> nullableField "dueDate" (.dueDate) isoDateContract
        <*> reqField "reporterId" (.reporterId) int64DecimalContract
        <*> nullableField "assigneeId" (.assigneeId) int64DecimalContract
        <*> reqField "version" (.version) int64DecimalContract
        <*> reqField "updatedAt" (.updatedAt) rfc3339UtcContract

newtype IssuesIndexProps = IssuesIndexProps
  { issues :: [IssueDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssuesIndexProps)

instance HasContract IssuesIndexProps where
  contract =
    objectContract "IssuesIndexProps" $
      IssuesIndexProps
        <$> reqField "issues" (.issues) (listContract contract)

newtype IssueCreateProps = IssueCreateProps
  { defaultPrefix :: Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueCreateProps)

instance HasContract IssueCreateProps where
  contract =
    objectContract "IssueCreateProps" $
      IssueCreateProps
        <$> reqField "defaultPrefix" (.defaultPrefix) textContract

data IssueEditProps = IssueEditProps
  { issue :: !IssueDto
  , attachments :: ![IssueAttachmentDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract IssueEditProps)

instance HasContract IssueEditProps where
  contract =
    objectContract "IssueEditProps" $
      IssueEditProps
        <$> reqField "issue" (.issue) contract
        <*> reqField "attachments" (.attachments) (listContract contract)

data CreateIssueInput = CreateIssueInput
  { issueKey :: !Text
  , title :: !Text
  , description :: !Text
  , dueDate :: !(Maybe Day)
  , assigneeId :: !(Maybe Int64)
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract CreateIssueInput)

instance HasContract CreateIssueInput where
  contract =
    objectContract "CreateIssueInput" $
      CreateIssueInput
        <$> reqField "issueKey" (.issueKey) textContract
        <*> reqField "title" (.title) textContract
        <*> reqField "description" (.description) textContract
        <*> nullableField "dueDate" (.dueDate) isoDateContract
        <*> nullableField "assigneeId" (.assigneeId) int64DecimalContract

data ValidatedCreateIssue = ValidatedCreateIssue
  { vciKey :: !IssueKey
  , vciTitle :: !IssueTitle
  , vciDescription :: !Text
  , vciDueDate :: !(Maybe Day)
  , vciAssigneeId :: !(Maybe Int64)
  }
  deriving stock (Eq, Show)

validateCreateIssue :: CreateIssueInput -> Either FieldErrors ValidatedCreateIssue
validateCreateIssue inp =
  validationToEither $
    ValidatedCreateIssue
      <$> fromEitherField "issueKey" id (mkIssueKey inp.issueKey)
      <*> fromEitherField "title" id (mkIssueTitle inp.title)
      <*> pure (T.strip inp.description)
      <*> pure inp.dueDate
      <*> pure inp.assigneeId

data UpdateIssueInput = UpdateIssueInput
  { title :: !Text
  , description :: !Text
  , status :: !IssueStatus
  , dueDate :: !(Patch Day)
  , assigneeId :: !(Patch Int64)
  , expectedVersion :: !Int64
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract UpdateIssueInput)

instance HasContract UpdateIssueInput where
  contract =
    objectContract "UpdateIssueInput" $
      UpdateIssueInput
        <$> reqField "title" (.title) textContract
        <*> reqField "description" (.description) textContract
        <*> reqField "status" (.status) issueStatusContract
        <*> patchField "dueDate" (.dueDate) isoDateContract
        <*> patchField "assigneeId" (.assigneeId) int64DecimalContract
        <*> reqField "expectedVersion" (.expectedVersion) int64DecimalContract

data ValidatedUpdateIssue = ValidatedUpdateIssue
  { vuiTitle :: !IssueTitle
  , vuiDescription :: !Text
  , vuiStatus :: !IssueStatus
  , vuiDueDate :: !(Patch Day)
  , vuiAssigneeId :: !(Patch Int64)
  , vuiExpectedVersion :: !ExpectedIssueVersion
  }
  deriving stock (Eq, Show)

validateUpdateIssue :: UpdateIssueInput -> Either FieldErrors ValidatedUpdateIssue
validateUpdateIssue inp =
  validationToEither $
    ValidatedUpdateIssue
      <$> fromEitherField "title" id (mkIssueTitle inp.title)
      <*> validateDescription inp.description
      <*> pure inp.status
      <*> pure inp.dueDate
      <*> pure inp.assigneeId
      <*> fromEitherField "expectedVersion" id (mkExpectedIssueVersion inp.expectedVersion)
  where
    validateDescription :: Text -> Validation FieldErrors Text
    validateDescription raw =
      let trimmed = T.strip raw
       in fromEitherField
            "description"
            id
            ( if T.null trimmed
                then Left "Issue description is required."
                else Right trimmed
            )

data RegisterPilotInput = RegisterPilotInput
  { email :: !Text
  , displayName :: !Text
  , password :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract RegisterPilotInput)

instance HasContract RegisterPilotInput where
  contract =
    objectContract "RegisterPilotInput" $
      RegisterPilotInput
        <$> reqField "email" (.email) textContract
        <*> reqField "displayName" (.displayName) textContract
        <*> reqField "password" (.password) textContract

data LoginPilotInput = LoginPilotInput
  { email :: !Text
  , password :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract LoginPilotInput)

instance HasContract LoginPilotInput where
  contract =
    objectContract "LoginPilotInput" $
      LoginPilotInput
        <$> reqField "email" (.email) textContract
        <*> reqField "password" (.password) textContract

toIssueDto :: DomainIssue -> IssueDto
toIssueDto d =
  IssueDto
    { id = d.issueId
    , issueKey = unIssueKey d.issueKey
    , title = unIssueTitle d.issueTitle
    , description = d.issueDescription
    , status = d.issueStatus
    , dueDate = d.issueDueDate
    , reporterId = d.issueReporterId
    , assigneeId = d.issueAssigneeId
    , version = d.issueVersion
    , updatedAt = d.issueUpdatedAt
    }

issueExtraDecls :: [TsDecl]
issueExtraDecls =
  concat
    [ contractDeclsOf (Proxy @IssueDto)
    , contractDeclsOf (Proxy @IssueAttachmentDto)
    , contractDeclsOf (Proxy @IssuesIndexProps)
    , contractDeclsOf (Proxy @IssueCreateProps)
    , contractDeclsOf (Proxy @IssueEditProps)
    , contractDeclsOf (Proxy @CreateIssueInput)
    , contractDeclsOf (Proxy @UpdateIssueInput)
    , contractDeclsOf (Proxy @RegisterPilotInput)
    , contractDeclsOf (Proxy @LoginPilotInput)
    ]
"""

MAIL_ISSUE_ASSIGNED_HS = """\
module Mail.IssueAssigned (
  IssueAssignedMail (..),
) where

import Data.Text (Text)
import Domain.Issues (IssueId (..))
import Haskavel.Mail (
  MailAddress,
  MailMessage (..),
  MailRenderContext (..),
  Mailable (..),
  unMailAddress,
 )
import Text.Blaze.Html.Renderer.Utf8 qualified as BlazeUtf8
import Text.Blaze.Html5 qualified as H

data IssueAssignedMail = IssueAssignedMail
  { recipientAddress :: !MailAddress
  , recipientName :: !Text
  , issueId :: !IssueId
  , issueKey :: !Text
  , issueTitle :: !Text
  , idempotencyKey :: !Text
  }
  deriving stock (Eq, Show)

instance Mailable IssueAssignedMail where
  renderMailable ctx m =
    let subject = "Assigned " <> m.issueKey <> ": " <> m.issueTitle
        htmlDoc =
          H.docTypeHtml $
            H.body $ do
              H.h1 (H.toHtml subject)
              H.p (H.toHtml ("Hello " <> m.recipientName <> ","))
              H.p (H.toHtml ("You have been assigned issue " <> m.issueKey <> "."))
        plain =
          "Hello "
            <> m.recipientName
            <> ",\\n\\nYou have been assigned issue "
            <> m.issueKey
            <> ": "
            <> m.issueTitle
            <> "\\n"
     in MailMessage
          { mailTo = [unMailAddress m.recipientAddress]
          , mailFrom = Just (unMailAddress ctx.defaultFromAddress)
          , mailSubject = subject
          , mailHtmlBody = BlazeUtf8.renderHtml htmlDoc
          , mailTextBody = plain
          , mailIdempotencyKey = Just m.idempotencyKey
          }
"""

JOBS_NOTIFY_ISSUE_ASSIGNED_HS = """\
module Jobs.NotifyIssueAssigned (
  NotifyIssueAssignedPayload (..),
  notifyIssueAssignedJobType,
  notifyIssueAssignedJob,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Jobs (
  JobContext (..),
  JobDefinition (..),
  JobError (..),
  JobId (..),
 )
import Haskavel.Services (
  LogCorrelation (..),
  LogLevel (..),
  logWithCorrelation,
 )

data NotifyIssueAssignedPayload = NotifyIssueAssignedPayload
  { niaIssueId :: !Int64
  , niaAssigneeId :: !Int64
  }
  deriving stock (Eq, Show)

notifyIssueAssignedJobType :: Text
notifyIssueAssignedJobType = "pilot.notify_issue_assigned"

notifyIssueAssignedJob :: JobDefinition NotifyIssueAssignedPayload
notifyIssueAssignedJob =
  JobDefinition
    { jobTypeName = notifyIssueAssignedJobType
    , jobPayloadVersion = 1
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 3
    , jobDefaultTimeout = 60
    , jobEncodePayload = \\p ->
        object
          [ "assigneeId" .= p.niaAssigneeId
          , "issueId" .= p.niaIssueId
          , "payloadVersion" .= (1 :: Int)
          ]
    , jobDecodePayload = \\ver val ->
        if ver /= 1
          then Left (JobUnsupportedPayloadVersion notifyIssueAssignedJobType ver [1])
          else
            either (Left . JobDecodeError 1 . T.pack) Right $
              parseEither
                ( withObject "NotifyIssueAssignedPayload" $ \\o ->
                    NotifyIssueAssignedPayload
                      <$> o .: "issueId"
                      <*> o .: "assigneeId"
                )
                val
    , jobHandler = \\ctx payload -> do
        env <- asks id
        liftIO $
          logWithCorrelation
            env.clock
            env.logger
            LogInfo
            LogCorrelation
              { corrRequestId = ctx.jobCtxCorrelationId
              , corrJobId = Just ctx.jobCtxId.unJobId
              , corrTraceId = ctx.jobCtxTraceId
              , corrSpanId = Nothing
              }
            "pilot.notify_issue_assigned.processed"
            ( Map.fromList
                [ ("assigneeId", toJSON payload.niaAssigneeId)
                , ("issueId", toJSON payload.niaIssueId)
                ]
            )
    }
"""

CONTROLLERS_ISSUES_HS = """\
module Http.Controllers.Issues (
  registerAccount,
  loginAccount,
  index,
  create,
  store,
  validateJson,
  edit,
  update,
  uploadAttachment,
  downloadAttachment,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (encode, object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (Entity (..), PersistField (..), PersistValue (..), insert)
import Database.Persist.Sql (fromSqlKey, toSqlKey)
import Domain.Issues (
  DomainIssue (..),
  IssueAttachmentId (..),
  IssueId (..),
  unIssueKey,
  unIssueTitle,
 )
import Domain.Posts (UserId (..))
import Haskavel.Auth (Principal (..))
import Haskavel.Auth.Password (PasswordHasher (..))
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Contract (ViaContract (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  authorizePolicyWeb,
  currentPrincipal,
  flashErrors,
  flashFieldErrors,
  flashSuccess,
  liftApp,
  runAppM,
 )
import Haskavel.Data (runSql, transaction, tryConstraint)
import Haskavel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Haskavel.Mail (
  enqueueMailTx,
  mkMailAddress,
  mkMailRenderContext,
  renderMailableChecked,
 )
import Haskavel.Services (
  Clock (..),
  ObjectKey,
  Storage (..),
  mkObjectKey,
  runStorageGetStream,
  unObjectKey,
 )
import Haskavel.Storage.Upload (
  ParsedMultipartUpload (..),
  UploadedFile (..),
  contentDispositionAttachment,
  defaultAttachmentUploadPolicy,
  generateObjectKey,
  parseStreamingUpload,
  uploadErrorToMessage,
 )
import Haskavel.Validation (firstFieldErrors)
import Haskavel.Web.Session (
  checkRequestOrFormCsrf,
  rotateHandleSession,
 )
import Http.Requests.StoreIssue (
  CreateIssueInput (..),
  IssueAttachmentDto (..),
  IssueCreateProps (..),
  IssueEditProps (..),
  IssuesIndexProps (..),
  LoginPilotInput (..),
  RegisterPilotInput (..),
  UpdateIssueInput (..),
  ValidatedCreateIssue (..),
  ValidatedUpdateIssue (..),
  toIssueDto,
  validateCreateIssue,
  validateUpdateIssue,
 )
import Mail.IssueAssigned (IssueAssignedMail (..))
import Models.Accounts (
  AccountRecord (..),
  accountRecordToPrincipal,
  findAccountByEmail,
  loadAccountById,
 )
import Models.Issue (
  IssueAttachmentRecord (..),
  IssueUpdateError (..),
  findIssueAttachmentTx,
  insertIssueAttachmentTx,
  insertIssueTx,
  listIssueAttachmentsTx,
  listIssuesTx,
  loadIssueTx,
  updateIssueWithPatchTx,
 )
import Network.HTTP.Types (
  hContentLength,
  hContentType,
  status200,
  status403,
  status404,
  status409,
  status422,
 )
import Network.Wai qualified as Wai
import Policies.Issue qualified
import Routes.Web (IssuesWebRoutes (..), WebRoutes (..), webLinks)

registerAccount :: RegisterPilotInput -> WebM BrowserAction
registerAccount inp = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let normEmail = T.toLower (T.strip inp.email)
      normName = T.strip inp.displayName
  if T.null normEmail || not ("@" `T.isInfixOf` normEmail) || T.length inp.password < 8
    then do
      flashErrors (Map.singleton "email" "Valid email and 8+ char password required.")
      redirectSeeOther (webLinks.issues.index)
    else do
      hashRes <- liftIO (env.passwordHasher.hashPassword inp.password)
      case hashRes of
        Left _ -> liftIO (throwIO (ValidationError (Map.singleton "password" "Password hashing failed.")))
        Right pwdHash -> do
          now <- liftIO env.clock.nowUtc
          let pwdHashTxt =
                case toPersistValue pwdHash of
                  PersistText t -> t
                  _ -> ""
              rec =
                AccountRecord
                  { accountRecordEmail = normEmail
                  , accountRecordDisplayName = if T.null normName then normEmail else normName
                  , accountRecordRoleTag = "author"
                  , accountRecordPasswordHash = pwdHashTxt
                  , accountRecordEmailVerifiedAt = Just now
                  , accountRecordUpdatedAt = now
                  , accountRecordCreatedAt = now
                  }
          inserted <- liftApp (transaction (tryConstraint (runSql (insert rec))))
          case inserted of
            Left _ -> do
              flashErrors (Map.singleton "email" "Account already exists.")
              redirectSeeOther (webLinks.issues.index)
            Right acctKey -> do
              let principal = accountRecordToPrincipal acctKey rec Nothing
              _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctKey)))
              flashSuccess ("Welcome, " <> maybe normEmail id principal.principalDisplayName <> ".")
              redirectSeeOther (webLinks.issues.index)

loginAccount :: LoginPilotInput -> WebM BrowserAction
loginAccount inp = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  let normEmail = T.toLower (T.strip inp.email)
  mAcct <- liftApp (transaction (Right @() <$> runSql (findAccountByEmail normEmail)))
  case mAcct of
    Right (Just (Entity acctKey rec)) -> do
      case fromPersistValue (PersistText (accountRecordPasswordHash rec)) of
        Left _ -> liftIO (throwIO (UnauthorizedError "Invalid credentials."))
        Right storedHash -> do
          ok <- liftIO (env.passwordHasher.verifyPassword inp.password storedHash)
          if ok
            then do
              _ <- liftIO (rotateHandleSession reqCtx.sessionHandle (Just (fromSqlKey acctKey)))
              flashSuccess "Signed in."
              redirectSeeOther (webLinks.issues.index)
            else liftIO (throwIO (UnauthorizedError "Invalid credentials."))
    _ -> liftIO (throwIO (UnauthorizedError "Invalid credentials."))

index :: WebM (Page "Issues/Index" IssuesIndexProps)
index = do
  res <- liftApp (transaction (Right @() <$> listIssuesTx))
  let issues = either (\\() -> []) id res
  pure (page (IssuesIndexProps (map toIssueDto issues)))

create :: WebM (Page "Issues/Create" IssueCreateProps)
create = pure (page (IssueCreateProps "PILOT"))

store :: CreateIssueInput -> WebM BrowserAction
store inp = do
  env <- askAppEnv
  mPrincipal <- currentPrincipal
  reporterId <- case mPrincipal >>= (.principalAccountId) of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just aid -> pure aid
  case validateCreateIssue inp of
    Left fieldErrs -> do
      flashFieldErrors fieldErrs
      redirectSeeOther webLinks.issues.create
    Right valid -> do
      now <- liftIO env.clock.nowUtc
      mailCtx <- either (\\e -> liftIO (throwIO (ValidationError (Map.singleton "mail" (T.pack (show e)))))) pure (mkMailRenderContext env.config)
      res <-
        liftApp . transaction $ do
          created <-
            insertIssueTx
              valid.vciKey
              valid.vciTitle
              valid.vciDescription
              valid.vciDueDate
              reporterId
              valid.vciAssigneeId
              now
          case created of
            Left err -> pure (Left err)
            Right issue -> do
              case valid.vciAssigneeId of
                Nothing -> pure (Right issue)
                Just assigneeInt -> do
                  mAssignee <- runSql (loadAccountById (UserId assigneeInt))
                  case mAssignee of
                    Nothing -> pure (Right issue)
                    Just acct -> do
                      case mkMailAddress (accountRecordEmail acct) of
                        Left _ -> pure (Right issue)
                        Right addr -> do
                          let mailable =
                                IssueAssignedMail
                                  { recipientAddress = addr
                                  , recipientName = accountRecordDisplayName acct
                                  , issueId = issue.issueId
                                  , issueKey = unIssueKey issue.issueKey
                                  , issueTitle = unIssueTitle issue.issueTitle
                                  , idempotencyKey =
                                      "issue-assigned:"
                                        <> T.pack (show issue.issueId.unIssueId)
                                        <> ":"
                                        <> T.pack (show assigneeInt)
                                  }
                          case renderMailableChecked mailCtx mailable of
                            Left _ -> pure (Right issue)
                            Right msg -> do
                              _ <- enqueueMailTx msg
                              pure (Right issue)
      case res of
        Left IssueKeyTaken ->
          liftIO (throwIO (ValidationError (Map.singleton "issueKey" "Issue key already exists.")))
        Left _ ->
          liftIO (throwIO (ValidationError (Map.singleton "issueKey" "Could not create issue.")))
        Right issue -> do
          flashSuccess ("Created issue " <> unIssueKey issue.issueKey <> ".")
          redirectSeeOther (webLinks.issues.edit issue.issueId)

validateJson :: ViaContract CreateIssueInput -> WebM (ViaContract IssueCreateProps)
validateJson (ViaContract inp) =
  case validateCreateIssue inp of
    Left fieldErrs -> liftIO (throwIO (FieldValidationError fieldErrs))
    Right _ -> pure (ViaContract (IssueCreateProps "PILOT"))

edit :: IssueId -> WebM (Page "Issues/Edit" IssueEditProps)
edit iid = do
  mPrincipal <- currentPrincipal
  principal <- case mPrincipal of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just p -> pure p
  res <-
    liftApp . transaction $ do
      mIssue <- loadIssueTx iid
      case mIssue of
        Nothing -> pure (Right Nothing :: Either () (Maybe (DomainIssue, [Entity IssueAttachmentRecord])))
        Just issue -> do
          atts <- listIssueAttachmentsTx iid
          pure (Right (Just (issue, atts)))
  case res of
    Right (Just (issue, atts)) -> do
      authorizePolicyWeb (Policies.Issue.canEditIssue principal issue)
      let attDtos =
            map
              ( \\(Entity ak rec) ->
                  let aid = IssueAttachmentId (fromSqlKey ak)
                   in IssueAttachmentDto
                        { id = aid
                        , originalFilename = issueAttachmentRecordOriginalFilename rec
                        , contentType = issueAttachmentRecordContentType rec
                        , byteSize = issueAttachmentRecordByteSize rec
                        , downloadUrl = webLinks.issues.downloadAttachment iid aid
                        }
              )
              atts
      pure (page (IssueEditProps (toIssueDto issue) attDtos))
    _ -> liftIO (throwIO (NotFoundError "Issue not found."))

update :: IssueId -> UpdateIssueInput -> WebM BrowserAction
update iid inp = do
  env <- askAppEnv
  mPrincipal <- currentPrincipal
  principal <- case mPrincipal of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just p -> pure p
  mIssueRes <- liftApp (transaction (Right @() <$> loadIssueTx iid))
  issue <- case mIssueRes of
    Right (Just found) -> pure found
    _ -> liftIO (throwIO (NotFoundError "Issue not found."))
  authorizePolicyWeb (Policies.Issue.canEditIssue principal issue)
  case validateUpdateIssue inp of
    Left fieldErrs ->
      liftIO (throwIO (ValidationError (firstFieldErrors fieldErrs)))
    Right valid -> do
      now <- liftIO env.clock.nowUtc
      updRes <-
        liftApp . transaction $
          updateIssueWithPatchTx
            iid
            valid.vuiExpectedVersion
            valid.vuiTitle
            valid.vuiDescription
            valid.vuiStatus
            valid.vuiDueDate
            valid.vuiAssigneeId
            now
      case updRes of
        Left IssueNotFound -> liftIO (throwIO (NotFoundError "Issue not found."))
        Left IssueVersionConflict ->
          liftIO (throwIO (ConflictError "Issue was updated concurrently; reload and retry."))
        Left IssueKeyTaken ->
          liftIO (throwIO (ValidationError (Map.singleton "issueKey" "Issue key conflict.")))
        Right updatedIssue -> do
          flashSuccess ("Updated " <> unIssueKey updatedIssue.issueKey <> ".")
          redirectSeeOther (webLinks.issues.edit iid)

uploadAttachment :: IssueId -> WebM Wai.Response
uploadAttachment iid = do
  env <- askAppEnv
  mPrincipal <- currentPrincipal
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  principal <- case mPrincipal of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just p -> pure p
  uploaderId <- case principal.principalAccountId of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just aid -> pure aid
  mIssueRes <- liftApp (transaction (Right @() <$> loadIssueTx iid))
  issue <- case mIssueRes of
    Right (Just found) -> pure found
    _ -> liftIO (throwIO (NotFoundError "Issue not found."))
  case Policies.Issue.canEditIssue principal issue of
    Left (PolicyUnauthenticated _) -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Left (PolicyForbidden _ msg) ->
      pure (Wai.responseLBS status403 [(hContentType, "application/json")] (encode (object ["error" .= msg])))
    Right () -> do
      parsed <-
        liftIO $
          parseStreamingUpload
            env.storage
            defaultAttachmentUploadPolicy
            "attachment"
            (generateObjectKey ("issue-attachments/" <> T.pack (show iid.unIssueId)))
            rawReq
      case parsed of
        Left uploadErr ->
          pure
            ( Wai.responseLBS
                status422
                [(hContentType, "application/json")]
                (encode (object ["error" .= uploadErrorToMessage uploadErr]))
            )
        Right ParsedMultipartUpload {multipartParams, multipartFile = uf} -> do
          csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" multipartParams))
          if not csrfOk
            then do
              compensatingDelete env uf.uploadedObjectKey
              liftIO (throwIO (PageExpiredError "CSRF token mismatch."))
            else do
              now <- liftIO env.clock.nowUtc
              let rec =
                    IssueAttachmentRecord
                      { issueAttachmentRecordIssueId = toSqlKey iid.unIssueId
                      , issueAttachmentRecordUploaderId = toSqlKey uploaderId
                      , issueAttachmentRecordObjectKey = unObjectKey uf.uploadedObjectKey
                      , issueAttachmentRecordOriginalFilename = uf.uploadedOriginalFilename
                      , issueAttachmentRecordContentType = uf.uploadedContentType
                      , issueAttachmentRecordByteSize = uf.uploadedByteSize
                      , issueAttachmentRecordSha256Hex = uf.uploadedSha256Hex
                      , issueAttachmentRecordCreatedAt = now
                      }
              dbRes <-
                liftIO . try @SomeException . runAppM env . transaction $
                  (Right @() <$> insertIssueAttachmentTx rec)
              case dbRes of
                Left ex
                  | Just (_ :: SomeAsyncException) <- fromException ex -> liftIO (throwIO ex)
                  | otherwise -> do
                      compensatingDelete env uf.uploadedObjectKey
                      pure (Wai.responseLBS status409 [(hContentType, "application/json")] (encode (object ["error" .= ("Persistence failed" :: Text)])))
                Right (Left ()) -> do
                  compensatingDelete env uf.uploadedObjectKey
                  pure (Wai.responseLBS status409 [(hContentType, "application/json")] (encode (object ["error" .= ("Persistence failed" :: Text)])))
                Right (Right (Entity ak _)) ->
                  pure
                    ( Wai.responseLBS
                        status200
                        [(hContentType, "application/json")]
                        (encode (object ["attachmentId" .= fromSqlKey ak]))
                    )
  where
    compensatingDelete :: AppEnv -> ObjectKey -> WebM ()
    compensatingDelete env objKey =
      liftIO $ do
        _ <- try @SomeException (env.storage.storageDelete objKey)
        pure ()

downloadAttachment ::
  IssueId ->
  IssueAttachmentId ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  WebM Wai.ResponseReceived
downloadAttachment iid aid respond = do
  env <- askAppEnv
  mPrincipal <- currentPrincipal
  principal <- case mPrincipal of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just p -> pure p
  res <-
    liftApp . transaction $ do
      mIssue <- loadIssueTx iid
      mAtt <- findIssueAttachmentTx iid aid
      pure (Right (mIssue, mAtt) :: Either () (Maybe DomainIssue, Maybe (Entity IssueAttachmentRecord)))
  case res of
    Right (Just issue, Just (Entity _ rec)) ->
      case Policies.Issue.canDownloadIssueAttachment principal issue of
        Left (PolicyUnauthenticated _) -> liftIO (throwIO (UnauthorizedError "Authentication required."))
        Left (PolicyForbidden _ msg) ->
          liftIO $
            respond
              ( Wai.responseLBS
                  status403
                  [(hContentType, "application/json")]
                  (encode (object ["error" .= msg]))
              )
        Right () ->
          case mkObjectKey (issueAttachmentRecordObjectKey rec) of
            Left _ -> liftIO (respond (Wai.responseLBS status404 [] "Not found"))
            Right objKey -> do
              let hdrs =
                    [ (hContentType, TE.encodeUtf8 (issueAttachmentRecordContentType rec))
                    , (hContentLength, TE.encodeUtf8 (T.pack (show (issueAttachmentRecordByteSize rec))))
                    , ("Content-Disposition", contentDispositionAttachment (issueAttachmentRecordOriginalFilename rec))
                    ]
              streamRes <-
                liftIO $
                  runStorageGetStream env.storage objKey $ \\streamBody ->
                    respond (Wai.responseStream status200 hdrs streamBody)
              case streamRes of
                Left _ -> liftIO (respond (Wai.responseLBS status404 [] "Missing object"))
                Right sent -> pure sent
    _ -> liftIO (respond (Wai.responseLBS status404 [] "Not found"))
"""

VUE_ISSUES_INDEX = """\
<script setup lang="ts">
import { Head, Link } from "@inertiajs/vue3";
import type { IssuesIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<IssuesIndexProps>();
</script>

<template>
  <Head title="Issues" />
  <section class="issues-index">
    <h1>Issues ({{ props.issues.length }})</h1>
    <Link :href="routes.issues.create().url">New issue</Link>
    <ul>
      <li v-for="item in props.issues" :key="item.id">
        <Link :href="routes.issues.edit({ issue: item.id }).url">
          {{ item.issueKey }}: {{ item.title }} ({{ item.status.tag }})
        </Link>
      </li>
    </ul>
  </section>
</template>
"""

VUE_ISSUES_CREATE = """\
<script setup lang="ts">
import { Head, useForm } from "@inertiajs/vue3";
import type { CreateIssueInput, IssueCreateProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<IssueCreateProps>();
const form = useForm({
  issueKey: `${props.defaultPrefix}-1`,
  title: "",
  description: "",
});

function buildPayload(): CreateIssueInput {
  return {
    issueKey: form.issueKey,
    title: form.title,
    description: form.description,
    dueDate: null,
    assigneeId: null,
  };
}

function submit() {
  form.transform(() => buildPayload()).post(routes.issues.store().url);
}
</script>

<template>
  <Head title="Create Issue" />
  <form @submit.prevent="submit">
    <input v-model="form.issueKey" name="issueKey" />
    <input v-model="form.title" name="title" />
    <textarea v-model="form.description" name="description" />
    <button type="submit">Create</button>
  </form>
</template>
"""

VUE_ISSUES_EDIT = """\
<script setup lang="ts">
import { ref } from "vue";
import { Head, useForm } from "@inertiajs/vue3";
import { applyPatchField, patchClear, patchKeep, patchSet } from "../../generated/patch";
import type { IsoDate } from "../../generated/scalars";
import type { IssueEditProps, IssueStatus, UpdateIssueInput } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<IssueEditProps>();
const form = useForm({
  title: props.issue.title,
  description: props.issue.description,
});
const status = ref<IssueStatus>(props.issue.status);
const clearDue = ref(false);
const nextDue = ref<IsoDate | "">(props.issue.dueDate ?? "");

function buildPayload(): UpdateIssueInput {
  const payload: Record<string, unknown> = {
    title: form.title,
    description: form.description,
    status: status.value,
    expectedVersion: props.issue.version,
  };
  applyPatchField(
    payload,
    "dueDate",
    clearDue.value
      ? patchClear<IsoDate>()
      : nextDue.value !== ""
        ? patchSet<IsoDate>(nextDue.value)
        : patchKeep<IsoDate>(),
  );
  applyPatchField(payload, "assigneeId", patchKeep());
  return payload as unknown as UpdateIssueInput;
}

function submit() {
  form.transform(() => buildPayload()).put(routes.issues.update({ issue: props.issue.id }).url);
}
</script>

<template>
  <Head :title="`Edit ${props.issue.issueKey}`" />
  <form @submit.prevent="submit">
    <input v-model="form.title" name="title" />
    <textarea v-model="form.description" name="description" />
    <input v-model="nextDue" name="dueDate" />
    <label><input v-model="clearDue" type="checkbox" /> Clear due date</label>
    <button type="submit">Save</button>
  </form>
  <ul>
    <li v-for="att in props.attachments" :key="att.id">
      <a :href="att.downloadUrl">{{ att.originalFilename }}</a>
    </li>
  </ul>
</template>
"""

TEST_ISSUE_TRACKER_SPEC_HS = """\
module Feature.IssueTrackerSpec (spec) where

import Application (
  buildWaiApplication,
  starterAppMounts,
  starterPrincipalLoader,
 )
import Control.Monad (when)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isRight)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (fromGregorian)
import Database.Persist (Entity (..))
import Database.Persist.Sql (fromSqlKey)
import Domain.Issues (DomainIssue (..), IssueId (..))
import Haskavel.Config (AppEnvMode (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.Mail (
  devMailPreviewMount,
  fileCaptureMailer,
  relayQueuedMailOnce,
 )
import Haskavel.Test (
  TestDbEnv (..),
  TestHandles (..),
  assertMailCount,
  assertMailSentTo,
  assertMailSubjectContains,
  defaultSqliteTestConfig,
  extractCookiePair,
  withCsrfHeader,
  withInertiaHeaders,
  withSqliteTestDb,
 )
import Models.Accounts (findAccountByEmail)
import Models.Issue (listIssuesTx)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodGet,
  methodPost,
  methodPut,
  status200,
  status303,
  status401,
  status403,
  status409,
  status422,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

validPngBytes :: ByteString
validPngBytes =
  BS.pack [0x89, 0x50, 0x4E, 0x47, 0x0D, 0x0A, 0x1A, 0x0A, 0x00, 0x00, 0x00, 0x0D] <> "pilot-png-body"

buildMultipart :: ByteString -> [(ByteString, Maybe (ByteString, ByteString), ByteString)] -> LazyByteString
buildMultipart boundary parts =
  LBS.fromStrict (BS.concat (map renderPart parts) <> "--" <> boundary <> "--\\r\\n")
  where
    renderPart (fieldName, Nothing, val) =
      "--"
        <> boundary
        <> "\\r\\nContent-Disposition: form-data; name=\\""
        <> fieldName
        <> "\\"\\r\\n\\r\\n"
        <> val
        <> "\\r\\n"
    renderPart (fieldName, Just (fname, ctype), val) =
      "--"
        <> boundary
        <> "\\r\\nContent-Disposition: form-data; name=\\""
        <> fieldName
        <> "\\"; filename=\\""
        <> fname
        <> "\\"\\r\\nContent-Type: "
        <> ctype
        <> "\\r\\n\\r\\n"
        <> val
        <> "\\r\\n"

sendReq :: Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendReq app method path hdrs body =
  runSession
    ( srequest
        SRequest
          { simpleRequest =
              (setPath defaultRequest path)
                { Wai.requestMethod = method
                , Wai.requestHeaders = hdrs
                }
          , simpleRequestBody = body
          }
    )
    app

bootstrapCsrf :: Wai.Application -> IO (ByteString, ByteString)
bootstrapCsrf app = do
  resp <- sendReq app methodGet "/posts" [] ""
  case fst (extractCookiePair (simpleHeaders resp)) of
    Nothing -> expectationFailure "Missing session cookie on bootstrap" >> pure ("", "")
    Just cookieHdr -> do
      let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
      pure (cookieHdr, TE.encodeUtf8 (extractCsrfFromBody bodyTxt))
  where
    extractCsrfFromBody txt =
      case T.breakOn "\\"csrfToken\\":\\"" txt of
        (_, rest)
          | not (T.null rest) ->
              T.takeWhile (/= '"') (T.drop (T.length "\\"csrfToken\\":\\"") rest)
        _ -> ""

spec :: Spec
spec = describe "Pilot A: External Issue Tracker (SQLite + Inertia v3 + Vue 3)" $ do
  it "enforces auth, session rotation, pure policies, applicative 422, 3-state Patch + 409, uploads, and queued mail in /_dev/mail" $
    withSystemTempDirectory "pilot-a-mail" $ \\mailDir -> do
      cfg <- defaultSqliteTestConfig
      withSqliteTestDb cfg $ \\tenv -> do
        captureMailer <- fileCaptureMailer tenv.appEnv.clock tenv.appEnv.logger mailDir
        let envWithFileMail =
              tenv.appEnv
                { mailer = captureMailer
                , principalLoader = starterPrincipalLoader tenv.appEnv.dbPool
                }
            mounts = starterAppMounts <> maybeToList (devMailPreviewMount Development mailDir)
        app <- buildWaiApplication envWithFileMail [] mounts

        -- 1. Guest access to authenticated /issues fails closed (401)
        guestResp <- sendReq app methodGet "/issues" (withInertiaHeaders Nothing []) ""
        simpleStatus guestResp `shouldBe` status401

        -- 2. Register Reporter (Alice) & verify session rotation on login
        (c0, csrf0) <- bootstrapCsrf app
        let regAlice =
              encode $
                object
                  [ "displayName" .= ("Alice Reporter" :: Text)
                  , "email" .= ("alice@pilot.test" :: Text)
                  , "password" .= ("super-secret-pass-1" :: Text)
                  ]
        regResp <-
          sendReq
            app
            methodPost
            "/auth/register"
            ([(hCookie, c0), (hContentType, "application/json")] <> withCsrfHeader csrf0 (withInertiaHeaders Nothing []))
            regAlice
        simpleStatus regResp `shouldBe` status303
        aliceCookie1 <- maybe (fail "Missing rotated cookie after register") pure (fst (extractCookiePair (simpleHeaders regResp)))
        aliceCookie1 `shouldNotBe` c0

        -- Login rotates session ID again
        (cLogin0, csrfLogin0) <- bootstrapCsrf app
        loginResp <-
          sendReq
            app
            methodPost
            "/auth/login"
            ([(hCookie, cLogin0), (hContentType, "application/json")] <> withCsrfHeader csrfLogin0 (withInertiaHeaders Nothing []))
            (encode (object ["email" .= ("alice@pilot.test" :: Text), "password" .= ("super-secret-pass-1" :: Text)]))
        simpleStatus loginResp `shouldBe` status303
        aliceCookie <- maybe (fail "Missing rotated cookie after login") pure (fst (extractCookiePair (simpleHeaders loginResp)))
        aliceCookie `shouldNotBe` cLogin0

        -- Register Bob (assignee) and Eve (unrelated user)
        (cBob0, csrfBob0) <- bootstrapCsrf app
        bobReg <-
          sendReq
            app
            methodPost
            "/auth/register"
            ([(hCookie, cBob0), (hContentType, "application/json")] <> withCsrfHeader csrfBob0 (withInertiaHeaders Nothing []))
            (encode (object ["displayName" .= ("Bob Assignee" :: Text), "email" .= ("bob@pilot.test" :: Text), "password" .= ("super-secret-pass-2" :: Text)]))
        simpleStatus bobReg `shouldBe` status303

        (cEve0, csrfEve0) <- bootstrapCsrf app
        eveReg <-
          sendReq
            app
            methodPost
            "/auth/register"
            ([(hCookie, cEve0), (hContentType, "application/json")] <> withCsrfHeader csrfEve0 (withInertiaHeaders Nothing []))
            (encode (object ["displayName" .= ("Eve Outsider" :: Text), "email" .= ("eve@pilot.test" :: Text), "password" .= ("super-secret-pass-3" :: Text)]))
        simpleStatus eveReg `shouldBe` status303
        eveCookie <- maybe (fail "Missing Eve cookie") pure (fst (extractCookiePair (simpleHeaders eveReg)))

        -- Pull fresh CSRF tokens for Alice and Eve
        aliceHome <- sendReq app methodGet "/posts" [(hCookie, aliceCookie)] ""
        let aliceCsrf = TE.encodeUtf8 (extractCsrfFromHtml (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody aliceHome))))
        eveHome <- sendReq app methodGet "/posts" [(hCookie, eveCookie)] ""
        let eveCsrf = TE.encodeUtf8 (extractCsrfFromHtml (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody eveHome))))

        -- Lookup Bob account ID
        bobLookup <- runAppM envWithFileMail (transaction (Right @() <$> runSql (findAccountByEmail "bob@pilot.test")))
        bobId <- case bobLookup of
          Right (Just (Entity bk _)) -> pure (fromSqlKey bk)
          _ -> fail "Bob account missing"

        -- 3. Applicative validation accumulates BOTH issueKey and title errors:
        --    (a) Inertia BrowserPost flashes field errors + 303 redirect -> GET /issues/create props.errors
        badInertia <-
          sendReq
            app
            methodPost
            "/issues"
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            (encode (object ["assigneeId" .= (Nothing :: Maybe Text), "description" .= ("desc" :: Text), "dueDate" .= (Nothing :: Maybe Text), "issueKey" .= ("bad" :: Text), "title" .= ("x" :: Text)]))
        simpleStatus badInertia `shouldBe` status303
        createPageAfterErr <-
          sendReq
            app
            methodGet
            "/issues/create"
            ([(hCookie, aliceCookie)] <> withInertiaHeaders Nothing [])
            ""
        simpleStatus createPageAfterErr `shouldBe` status200
        let inertiaErrBody = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody createPageAfterErr))
        inertiaErrBody `shouldSatisfy` T.isInfixOf "issueKey"
        inertiaErrBody `shouldSatisfy` T.isInfixOf "title"

        --    (b) JSON endpoint returns HTTP 422 with BOTH issueKey and title in errors bag
        badCreate <-
          sendReq
            app
            methodPost
            "/issues/validate"
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf [])
            (encode (object ["assigneeId" .= (Nothing :: Maybe Text), "description" .= ("desc" :: Text), "dueDate" .= (Nothing :: Maybe Text), "issueKey" .= ("bad" :: Text), "title" .= ("x" :: Text)]))
        simpleStatus badCreate `shouldBe` status422
        let badBody = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody badCreate))
        badBody `shouldSatisfy` T.isInfixOf "issueKey"
        badBody `shouldSatisfy` T.isInfixOf "title"

        -- 4. Create valid issue assigned to Bob (enqueues IssueAssignedMail inside TxM)
        okCreate <-
          sendReq
            app
            methodPost
            "/issues"
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "assigneeId" .= T.pack (show bobId)
                  , "description" .= ("Investigate SQLite WAL locking" :: Text)
                  , "dueDate" .= ("2026-12-31" :: Text)
                  , "issueKey" .= ("PILOT-42" :: Text)
                  , "title" .= ("SQLite WAL check" :: Text)
                  ]
            )
        simpleStatus okCreate `shouldBe` status303

        issuesRes <- runAppM envWithFileMail (transaction (Right @() <$> listIssuesTx))
        issue1 <- case issuesRes of
          Right (x : _) -> pure x
          _ -> fail "Expected created issue"
        let iid = issue1.issueId.unIssueId
            issuePath = TE.encodeUtf8 ("/issues/" <> T.pack (show iid))

        -- 5. Pure policy + route Access: Eve denied 403 on edit & update; Alice allowed 200
        eveEdit <- sendReq app methodGet (issuePath <> "/edit") ([(hCookie, eveCookie)] <> withInertiaHeaders Nothing []) ""
        simpleStatus eveEdit `shouldBe` status403
        eveUpdate <-
          sendReq
            app
            methodPut
            issuePath
            ([(hCookie, eveCookie), (hContentType, "application/json")] <> withCsrfHeader eveCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "description" .= ("Unauthorized update" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  , "status" .= object ["tag" .= ("Closed" :: Text)]
                  , "title" .= ("Hijacked title" :: Text)
                  ]
            )
        simpleStatus eveUpdate `shouldBe` status403
        aliceEdit <- sendReq app methodGet (issuePath <> "/edit") ([(hCookie, aliceCookie)] <> withInertiaHeaders Nothing []) ""
        simpleStatus aliceEdit `shouldBe` status200

        -- 6. 3-state Patch: Keep dueDate (omit), then Clear dueDate (null), then Set dueDate + stale version -> 409
        keepResp <-
          sendReq
            app
            methodPut
            issuePath
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "description" .= ("Updated while keeping due date" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  , "status" .= object ["tag" .= ("InProgress" :: Text)]
                  , "title" .= ("SQLite WAL check v2" :: Text)
                  ]
            )
        simpleStatus keepResp `shouldBe` status303
        afterKeep <- runAppM envWithFileMail (transaction (Right @() <$> listIssuesTx))
        case afterKeep of
          Right (x : _) -> do
            x.issueDueDate `shouldBe` Just (fromGregorian 2026 12 31)
            x.issueVersion `shouldBe` 2
          _ -> fail "Expected issue after Keep"

        clearResp <-
          sendReq
            app
            methodPut
            issuePath
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "description" .= ("Cleared due date explicitly" :: Text)
                  , "dueDate" .= Null
                  , "expectedVersion" .= ("2" :: Text)
                  , "status" .= object ["tag" .= ("InProgress" :: Text)]
                  , "title" .= ("SQLite WAL check v3" :: Text)
                  ]
            )
        simpleStatus clearResp `shouldBe` status303
        afterClear <- runAppM envWithFileMail (transaction (Right @() <$> listIssuesTx))
        case afterClear of
          Right (x : _) -> do
            x.issueDueDate `shouldBe` Nothing
            x.issueVersion `shouldBe` 3
          _ -> fail "Expected issue after Clear"

        staleResp <-
          sendReq
            app
            methodPut
            issuePath
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "description" .= ("Stale write must 409" :: Text)
                  , "dueDate" .= ("2027-01-15" :: Text)
                  , "expectedVersion" .= ("1" :: Text)
                  , "status" .= object ["tag" .= ("Closed" :: Text)]
                  , "title" .= ("Stale title" :: Text)
                  ]
            )
        simpleStatus staleResp `shouldBe` status409

        -- 7. Streaming uploads: spoofed MIME rejected 422, valid PNG uploaded + downloaded, Eve IDOR denied 403
        let boundary = "----PilotBoundary123"
            spoofBody =
              buildMultipart
                boundary
                [ ("_token", Nothing, aliceCsrf)
                , ("attachment", Just ("fake.png", "image/png"), "not actually png bytes")
                ]
        spoofResp <-
          sendReq
            app
            methodPost
            (issuePath <> "/attachments")
            [(hCookie, aliceCookie), (hContentType, "multipart/form-data; boundary=" <> boundary)]
            spoofBody
        simpleStatus spoofResp `shouldBe` status422

        let goodBody =
              buildMultipart
                boundary
                [ ("_token", Nothing, aliceCsrf)
                , ("attachment", Just ("proof.png", "image/png"), validPngBytes)
                ]
        upResp <-
          sendReq
            app
            methodPost
            (issuePath <> "/attachments")
            [(hCookie, aliceCookie), (hContentType, "multipart/form-data; boundary=" <> boundary)]
            goodBody
        when (simpleStatus upResp /= status200) $
          expectationFailure
            ("Expected 200 on valid PNG upload, got " <> show (simpleStatus upResp) <> " body=" <> show (simpleBody upResp))
        attId <- case eitherDecode @Value (simpleBody upResp) of
          Right (Object o) ->
            case KM.lookup "attachmentId" o of
              Just (Number n) -> pure (floor n :: Int)
              _ -> fail "Missing attachmentId in upload JSON"
          other -> fail ("Unexpected upload JSON: " <> show other)

        let dlPath = issuePath <> "/attachments/" <> TE.encodeUtf8 (T.pack (show attId)) <> "/download"
        aliceDl <- sendReq app methodGet dlPath [(hCookie, aliceCookie)] ""
        simpleStatus aliceDl `shouldBe` status200
        LBS.toStrict (simpleBody aliceDl) `shouldBe` validPngBytes

        eveDl <- sendReq app methodGet dlPath [(hCookie, eveCookie)] ""
        simpleStatus eveDl `shouldBe` status403

        -- 8. Relay queued mail into BOTH test capturing mailer and fileCaptureMailer, verify /_dev/mail
        relayedTest <- runAppM tenv.appEnv relayQueuedMailOnce
        relayedTest `shouldSatisfy` isRight
        assertMailCount 1 tenv.testHandles.capturingMailer
        capturedMsg <- assertMailSentTo "bob@pilot.test" tenv.testHandles.capturingMailer
        assertMailSubjectContains "PILOT-42" capturedMsg

        -- Re-enqueue via second issue so fileCaptureMailer captures to disk and /_dev/mail serves it
        okCreate2 <-
          sendReq
            app
            methodPost
            "/issues"
            ([(hCookie, aliceCookie), (hContentType, "application/json")] <> withCsrfHeader aliceCsrf (withInertiaHeaders Nothing []))
            ( encode $
                object
                  [ "assigneeId" .= T.pack (show bobId)
                  , "description" .= ("Verify /_dev/mail capture preview" :: Text)
                  , "dueDate" .= (Nothing :: Maybe Text)
                  , "issueKey" .= ("PILOT-43" :: Text)
                  , "title" .= ("Dev mail capture check" :: Text)
                  ]
            )
        simpleStatus okCreate2 `shouldBe` status303
        relayedDisk <- runAppM envWithFileMail relayQueuedMailOnce
        relayedDisk `shouldSatisfy` isRight
        devMailResp <- sendReq app methodGet "/_dev/mail" [] ""
        simpleStatus devMailResp `shouldBe` status200
        TE.decodeUtf8Lenient (LBS.toStrict (simpleBody devMailResp)) `shouldSatisfy` T.isInfixOf "PILOT-43"
  where
    extractCsrfFromHtml :: Text -> Text
    extractCsrfFromHtml txt =
      case T.breakOn "\\"csrfToken\\":\\"" txt of
        (_, rest)
          | not (T.null rest) ->
              T.takeWhile (/= '"') (T.drop (T.length "\\"csrfToken\\":\\"") rest)
        _ -> ""
"""


def patch_pilot_a_wiring(pilot_dir: Path) -> None:
    """Wire the issue tracker modules into the scaffolded pilot-issue-tracker project."""
    # 1. Fill in the migration generated by `make:model Issue --migration` and add issue_attachments next
    generated_issues = sorted((pilot_dir / "database" / "migrations").glob("*_create_issues.sql"))
    if len(generated_issues) != 1:
        raise RuntimeError(f"Expected 1 generated *_create_issues.sql migration, found: {generated_issues}")
    issue_mig_name = generated_issues[0].name
    issue_ver = int(issue_mig_name.split("_", 1)[0])
    attach_mig_name = f"{issue_ver + 1:04d}_create_issue_attachments.sql"
    write_file(pilot_dir / "database" / "migrations" / issue_mig_name, MIGRATION_0010_PG)
    write_file(pilot_dir / "database" / "migrations" / "sqlite" / issue_mig_name, MIGRATION_0010_SQLITE)
    write_file(pilot_dir / "database" / "migrations" / attach_mig_name, MIGRATION_0011_PG)
    write_file(pilot_dir / "database" / "migrations" / "sqlite" / attach_mig_name, MIGRATION_0011_SQLITE)

    # 2. Domain, Models, Policies, Requests, Mail, Jobs, Controllers
    write_file(pilot_dir / "app" / "Domain" / "Issues.hs", DOMAIN_ISSUES_HS)
    write_file(pilot_dir / "app" / "Models" / "Issue.hs", MODELS_ISSUE_HS)
    write_file(pilot_dir / "app" / "Policies" / "Issue.hs", POLICIES_ISSUE_HS)
    write_file(pilot_dir / "app" / "Http" / "Requests" / "StoreIssue.hs", REQUESTS_STORE_ISSUE_HS)
    write_file(pilot_dir / "app" / "Mail" / "IssueAssigned.hs", MAIL_ISSUE_ASSIGNED_HS)
    write_file(pilot_dir / "app" / "Jobs" / "NotifyIssueAssigned.hs", JOBS_NOTIFY_ISSUE_ASSIGNED_HS)
    write_file(pilot_dir / "app" / "Http" / "Controllers" / "Issues.hs", CONTROLLERS_ISSUES_HS)

    # 3. Vue 3 pages
    write_file(pilot_dir / "resources" / "js" / "pages" / "Issues" / "Index.vue", VUE_ISSUES_INDEX)
    write_file(pilot_dir / "resources" / "js" / "pages" / "Issues" / "Create.vue", VUE_ISSUES_CREATE)
    write_file(pilot_dir / "resources" / "js" / "pages" / "Issues" / "Edit.vue", VUE_ISSUES_EDIT)

    # 4. Update app/Routes/Web.hs with auth + issues routes
    routes_web = pilot_dir / "app" / "Routes" / "Web.hs"
    write_file(
        routes_web,
        """\
module Routes.Web (
  WebRoutes (..),
  AuthPilotRoutes (..),
  IssuesWebRoutes (..),
  PostsWebRoutes (..),
  HtmlPostsWebRoutes (..),
  webLinks,
  webRouteInventory,
  starterPageRegistry,
) where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Issues (IssueAttachmentId, IssueId)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Haskavel.Auth.Policy (Access, RouteAccessLevel (..))
import Haskavel.Contract (ViaContract)
import Haskavel.Inertia (
  BrowserDelete,
  BrowserPost,
  BrowserPut,
  InertiaGet,
  PageRegistry,
  PageRegistryError,
  pageRegistryFromApi,
 )
import Haskavel.Routing (RouteMeta, renderRelativeLink, routeInventory)
import Haskavel.Views (HTML, HtmlResponse)
import Http.Requests.StoreIssue (
  CreateIssueInput,
  IssueCreateProps,
  IssueEditProps,
  IssuesIndexProps,
  LoginPilotInput,
  RegisterPilotInput,
  UpdateIssueInput,
 )
import Http.Requests.StorePost (
  CreatePostInput,
  PostCreateProps,
  PostEditProps,
  PostsIndexProps,
  UpdatePostInput,
 )
import Servant.API (Capture, Get, JSON, NamedRoutes, Post, QueryParam, Raw, ReqBody, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data WebRoutes mode = WebRoutes
  { auth :: mode :- "auth" :> NamedRoutes AuthPilotRoutes
  , issues :: mode :- "issues" :> NamedRoutes IssuesWebRoutes
  , posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  , htmlPosts :: mode :- "html" :> "posts" :> NamedRoutes HtmlPostsWebRoutes
  }
  deriving stock (Generic)

data AuthPilotRoutes mode = AuthPilotRoutes
  { register :: mode :- Access 'PublicAccess :> "register" :> BrowserPost RegisterPilotInput
  , login :: mode :- Access 'PublicAccess :> "login" :> BrowserPost LoginPilotInput
  }
  deriving stock (Generic)

data IssuesWebRoutes mode = IssuesWebRoutes
  { index :: mode :- Access 'AuthenticatedAccess :> InertiaGet "Issues/Index" IssuesIndexProps
  , create :: mode :- Access 'VerifiedAccess :> "create" :> InertiaGet "Issues/Create" IssueCreateProps
  , store :: mode :- Access 'VerifiedAccess :> BrowserPost CreateIssueInput
  , validate :: mode :- Access 'VerifiedAccess :> "validate" :> ReqBody '[JSON] (ViaContract CreateIssueInput) :> Post '[JSON] (ViaContract IssueCreateProps)
  , edit :: mode :- Access 'VerifiedAccess :> Capture "issue" IssueId :> "edit" :> InertiaGet "Issues/Edit" IssueEditProps
  , update :: mode :- Access 'VerifiedAccess :> Capture "issue" IssueId :> BrowserPut UpdateIssueInput
  , downloadAttachment :: mode :- Access 'AuthenticatedAccess :> Capture "issue" IssueId :> "attachments" :> Capture "attachment" IssueAttachmentId :> "download" :> Raw
  , uploadAttachment :: mode :- Access 'VerifiedAccess :> Capture "issue" IssueId :> "attachments" :> Raw
  }
  deriving stock (Generic)

data PostsWebRoutes mode = PostsWebRoutes
  { index ::
      mode
        :- Access 'PublicAccess
          :> QueryParam "search" Text
          :> QueryParam "page" Int
          :> InertiaGet "Posts/Index" PostsIndexProps
  , create :: mode :- Access 'PublicAccess :> "create" :> InertiaGet "Posts/Create" PostCreateProps
  , store :: mode :- Access 'PublicAccess :> BrowserPost CreatePostInput
  , edit ::
      mode
        :- Access 'PublicAccess :> Capture "post" PostId :> "edit" :> InertiaGet "Posts/Edit" PostEditProps
  , update :: mode :- Access 'PublicAccess :> Capture "post" PostId :> BrowserPut UpdatePostInput
  , destroy :: mode :- Access 'PublicAccess :> Capture "post" PostId :> BrowserDelete
  }
  deriving stock (Generic)

data HtmlPostsWebRoutes mode = HtmlPostsWebRoutes
  { index ::
      mode
        :- Access 'PublicAccess
          :> QueryParam "search" Text
          :> QueryParam "page" Int
          :> Get '[HTML] HtmlResponse
  , create :: mode :- Access 'PublicAccess :> "create" :> Get '[HTML] HtmlResponse
  , store :: mode :- Access 'PublicAccess :> Post '[HTML] HtmlResponse
  , edit :: mode :- Access 'PublicAccess :> Capture "post" PostId :> "edit" :> Get '[HTML] HtmlResponse
  , update :: mode :- Access 'PublicAccess :> Capture "post" PostId :> Post '[HTML] HtmlResponse
  }
  deriving stock (Generic)

webLinks :: WebRoutes (AsLink Text)
webLinks = allFieldLinks' renderRelativeLink

webRouteInventory :: [RouteMeta]
webRouteInventory = routeInventory (Proxy @(NamedRoutes WebRoutes))

starterPageRegistry :: Either PageRegistryError PageRegistry
starterPageRegistry = pageRegistryFromApi (Proxy @(NamedRoutes WebRoutes))
""",
    )

    # 5. Update app/Application.hs to register Models.Issue entityDefs, NotifyIssueAssigned job, and IssuesWebRoutes
    app_hs = pilot_dir / "app" / "Application.hs"
    txt = app_hs.read_text(encoding="utf-8")
    txt = txt.replace(
        "import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerMailSendJob)\n",
        "import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerJob, registerMailSendJob)\n"
        "import Http.Controllers.Issues qualified as IssuesController\n"
        "import Jobs.NotifyIssueAssigned (notifyIssueAssignedJob)\n",
        1,
    )
    txt = txt.replace(
        "import Models.Publishing qualified as Publishing\n",
        "import Models.Issue qualified as IssueModel\n"
        "import Models.Publishing qualified as Publishing\n",
        1,
    )
    txt = txt.replace(
        "  WebRoutes (..),\n",
        "  AuthPilotRoutes (..),\n"
        "  IssuesWebRoutes (..),\n"
        "  WebRoutes (..),\n",
        1,
    )
    txt = txt.replace(
        "  ServerT,\n",
        "  ServerT,\n"
        "  Tagged (..),\n",
        1,
    )
    txt = txt.replace(
        "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs",
        "allStarterEntityDefs =\n  Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs <> IssueModel.entityDefs",
        1,
    )
    txt = txt.replace(
        "  case registerMailSendJob emptyJobRegistry of",
        "  case registerMailSendJob emptyJobRegistry >>= registerJob notifyIssueAssignedJob of",
        1,
    )
    txt = txt.replace(
        "webRoutesServer ::\n"
        "  PostsController.PostStore ->\n"
        "  StarterViewRuntime ->\n"
        "  WebRoutes (AsServerT WebM)\n"
        "webRoutesServer postStore viewRt =\n"
        "  WebRoutes\n"
        "    { posts =",
        "webRoutesServer ::\n"
        "  AppEnv ->\n"
        "  RequestContext ->\n"
        "  PostsController.PostStore ->\n"
        "  StarterViewRuntime ->\n"
        "  WebRoutes (AsServerT WebM)\n"
        "webRoutesServer env reqCtx postStore viewRt =\n"
        "  WebRoutes\n"
        "    { auth =\n"
        "        AuthPilotRoutes\n"
        "          { register = IssuesController.registerAccount\n"
        "          , login = IssuesController.loginAccount\n"
        "          }\n"
        "    , issues =\n"
        "        IssuesWebRoutes\n"
        "          { index = IssuesController.index\n"
        "          , create = IssuesController.create\n"
        "          , store = IssuesController.store\n"
        "          , validate = IssuesController.validateJson\n"
        "          , edit = IssuesController.edit\n"
        "          , update = IssuesController.update\n"
        "          , downloadAttachment = \\iid aid -> Tagged $ \\rawReq respond ->\n"
        "              runWebM env (reqCtx {rawRequest = rawReq}) (IssuesController.downloadAttachment iid aid respond)\n"
        "          , uploadAttachment = \\iid -> Tagged $ \\rawReq respond -> do\n"
        "              resp <- runWebM env (reqCtx {rawRequest = rawReq}) (IssuesController.uploadAttachment iid)\n"
        "              respond resp\n"
        "          }\n"
        "    , posts =",
        1,
    )
    txt = txt.replace(
        "  hoistWebMToHandler,\n",
        "  hoistWebMToHandler,\n"
        "  runWebM,\n",
        1,
    )
    txt = txt.replace(
        "(webRoutesServer postStore viewRt)",
        "(webRoutesServer env reqCtx postStore viewRt)",
        1,
    )
    app_hs.write_text(txt, encoding="utf-8")

    # 6. Update cmd/CliMain.hs to include issueExtraDecls in contract:generate
    cli_main = pilot_dir / "cmd" / "CliMain.hs"
    cli_txt = cli_main.read_text(encoding="utf-8")
    cli_txt = cli_txt.replace(
        "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)\n",
        "import Http.Requests.StoreIssue (issueExtraDecls)\n"
        "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)\n",
        1,
    )
    cli_txt = cli_txt.replace(
        ", cgExtraDecls = starterExtraDecls",
        ", cgExtraDecls = starterExtraDecls <> issueExtraDecls",
        1,
    )
    cli_main.write_text(cli_txt, encoding="utf-8")

    # 7. Update pilot-issue-tracker.cabal
    cabal_path = pilot_dir / "pilot-issue-tracker.cabal"
    cabal_txt = cabal_path.read_text(encoding="utf-8")
    cabal_txt = cabal_txt.replace(
        "    Domain.Posts\n",
        "    Domain.Issues\n"
        "    Domain.Posts\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Http.Controllers.Posts\n",
        "    Http.Controllers.Issues\n"
        "    Http.Controllers.Posts\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Http.Requests.StorePost\n",
        "    Http.Requests.StoreIssue\n"
        "    Http.Requests.StorePost\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Models.Accounts\n",
        "    Jobs.NotifyIssueAssigned\n"
        "    Mail.IssueAssigned\n"
        "    Models.Accounts\n"
        "    Models.Issue\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Policies.Post\n",
        "    Policies.Issue\n"
        "    Policies.Post\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    , haskavel-core       >= 0.2  && < 0.3\n",
        "    , haskavel-core       >= 0.2  && < 0.3\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "  other-modules:\n"
        "    Feature.SmokeSpec\n",
        "  other-modules:\n"
        "    Feature.IssueTrackerSpec\n"
        "    Feature.SmokeSpec\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    , wai-extra       >= 3.1  && < 3.2\n",
        "    , aeson           >= 2.2  && < 2.4\n"
        "    , bytestring      >= 0.11 && < 0.13\n"
        "    , filepath        >= 1.4  && < 1.6\n"
        "    , haskavel-inertia >= 0.2 && < 0.3\n"
        "    , persistent      >= 2.14 && < 2.19\n"
        "    , temporary       >= 1.3  && < 1.4\n"
        "    , time            >= 1.12 && < 1.16\n"
        "    , wai-extra       >= 3.1  && < 3.2\n",
        1,
    )
    cabal_path.write_text(cabal_txt, encoding="utf-8")

    # 8. Write test/Feature/IssueTrackerSpec.hs and register in test/Main.hs
    write_file(pilot_dir / "test" / "Feature" / "IssueTrackerSpec.hs", TEST_ISSUE_TRACKER_SPEC_HS)
    write_file(
        pilot_dir / "test" / "Main.hs",
        """\
module Main (main) where

import Feature.IssueTrackerSpec qualified as IssueTrackerSpec
import Feature.SmokeSpec qualified as SmokeSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  SmokeSpec.spec
  IssueTrackerSpec.spec
""",
    )


def run_pilot_a(
    repo_root: Path,
    *,
    cli_bin: Path,
    keep_temp: bool = False,
) -> dict[str, Any]:
    t0 = time.monotonic()
    tmp_ctx = tempfile.TemporaryDirectory(prefix="haskavel-pilot-a-")
    tmp_dir = Path(tmp_ctx.name)
    pilot_dir = tmp_dir / "pilot-issue-tracker"
    saved_db_env = {k: os.environ.pop(k, None) for k in ("DATABASE_URL", "DB_CONNECTION", "TEST_DATABASE_URL")}
    try:
        # 1. Scaffold via haskavel new --db sqlite --framework-path "$REPO_ROOT" --json
        new_res = run_cmd(
            [
                str(cli_bin),
                "new",
                str(pilot_dir),
                "--db",
                "sqlite",
                "--framework-path",
                str(repo_root),
                "--json",
            ],
            cwd=tmp_dir,
        )
        new_json = parse_json_stdout(new_res, "haskavel new (pilot-a)")
        if new_json.get("packageName") != "pilot-issue-tracker" or new_json.get("database") != "sqlite":
            raise RuntimeError(f"Unexpected haskavel new manifest: {new_json}")

        # 2. Execute all four real generators
        gen_results: dict[str, Any] = {}
        for name, args in (
            ("make:model", ["make:model", "Issue", "--migration", "--json"]),
            ("make:controller", ["make:controller", "Issues", "--resource", "--json"]),
            ("make:request", ["make:request", "StoreIssue", "--json"]),
            ("make:job", ["make:job", "NotifyIssueAssigned", "--json"]),
        ):
            r = run_cmd([str(cli_bin), *args], cwd=pilot_dir)
            d = parse_json_stdout(r, f"pilot-a {name}")
            gen_results[name] = d.get("createdFiles", [])

        # 3. Apply issue tracker domain overlay
        patch_pilot_a_wiring(pilot_dir)

        # 4. Enforce zero starter/ references before building
        isolation = scan_no_starter_references(pilot_dir)

        # 5. Format newly overlaid Haskell files with fourmolu, then verify fourmolu --mode check
        hs_files = [
            str(p.relative_to(pilot_dir))
            for sub in ("app", "cmd", "test", "database/seeders")
            if (pilot_dir / sub).is_dir()
            for p in sorted((pilot_dir / sub).rglob("*.hs"))
            if not p.name.endswith(".draft.hs")
        ]
        run_cmd(["fourmolu", "--mode", "inplace", *hs_files], cwd=pilot_dir)
        run_cmd(["fourmolu", "--mode", "inplace", *hs_files], cwd=pilot_dir)
        fmt_res = run_fourmolu_check(pilot_dir)

        # 6. Configure cabal.project.local with -Werror and shared store
        write_pilot_cabal_local(pilot_dir, "pilot-issue-tracker")

        # 7. Build all pilot targets (and framework libs) with -Werror
        build_res = run_cmd(
            [
                "cabal",
                "build",
                "pilot-issue-tracker:libs",
                "pilot-issue-tracker:exes",
                "pilot-issue-tracker:tests",
            ],
            cwd=pilot_dir,
        )

        # 8. SQLite migrate, migrate:status, migrate:check-drift
        expected_sqlite_migs = len(list((pilot_dir / "database" / "migrations" / "sqlite").glob("*.sql")))
        mig_res = run_cmd([str(cli_bin), "migrate", "--json"], cwd=pilot_dir)
        mig_json = parse_json_stdout(mig_res, "pilot-a migrate")
        if mig_json.get("appliedCount") != expected_sqlite_migs:
            raise RuntimeError(f"Expected {expected_sqlite_migs} applied SQLite migrations, got: {mig_json}")

        status_res = run_cmd([str(cli_bin), "migrate:status", "--json"], cwd=pilot_dir)
        status_json = parse_json_stdout(status_res, "pilot-a migrate:status")
        if status_json.get("summary", {}).get("pendingCount") != 0:
            raise RuntimeError(f"Expected 0 pending migrations, got: {status_json}")

        drift_res = run_cmd([str(cli_bin), "migrate:check-drift", "--json"], cwd=pilot_dir)
        drift_json = parse_json_stdout(drift_res, "pilot-a migrate:check-drift")
        if drift_json.get("findingCount") != 0:
            raise RuntimeError(f"Expected 0 drift findings, got: {drift_json}")

        # 9. Regenerate TS contracts and verify contract:generate --check --json
        run_cmd([str(cli_bin), "contract:generate", "--json"], cwd=pilot_dir)
        cg_check_res = run_cmd([str(cli_bin), "contract:generate", "--check", "--json"], cwd=pilot_dir)
        cg_check_json = parse_json_stdout(cg_check_res, "pilot-a contract:generate --check")
        if cg_check_json.get("upToDate") is not True:
            raise RuntimeError(f"Expected upToDate == true, got: {cg_check_json}")

        # 10. Frontend npm install, vue-tsc typecheck, vite build
        fe_res = install_and_build_frontend(pilot_dir, repo_root)

        # 11. Hspec full-stack SQLite test suite
        test_res = run_cmd(
            ["cabal", "test", "pilot-issue-tracker-test", "--test-show-details=direct"],
            cwd=pilot_dir,
        )

        # 12. Starter skills check
        skills_res = run_cmd([str(cli_bin), "skills:check", "--json"], cwd=pilot_dir)
        skills_json = parse_json_stdout(skills_res, "pilot-a skills:check")
        if skills_json.get("findingCount") != 0:
            raise RuntimeError(f"Expected 0 skill findings, got: {skills_json}")

        return {
            "schemaVersion": 1,
            "pilot": "pilot-a",
            "packageName": "pilot-issue-tracker",
            "database": "sqlite",
            "passed": True,
            "elapsedSeconds": round(time.monotonic() - t0, 2),
            "isolation": isolation,
            "generators": gen_results,
            "migrations": {
                "appliedCount": mig_json["appliedCount"],
                "pendingCount": status_json["summary"]["pendingCount"],
                "driftFindings": drift_json["findingCount"],
            },
            "fourmolu": fmt_res,
            "cabalBuildSeconds": build_res.elapsed_seconds,
            "cabalTestSeconds": test_res.elapsed_seconds,
            "contracts": {"upToDate": cg_check_json["upToDate"]},
            "frontend": fe_res,
            "skills": {
                "checkedSkills": skills_json.get("checkedSkills"),
                "findingCount": skills_json.get("findingCount"),
            },
        }
    finally:
        for k, v in saved_db_env.items():
            if v is not None:
                os.environ[k] = v
        if keep_temp:
            print(f"[pilot-a] Kept temporary workspace at: {pilot_dir}", file=sys.stderr)
        else:
            tmp_ctx.cleanup()


def main() -> int:
    parser = argparse.ArgumentParser(description="Run Pilot A (pilot-issue-tracker) external verification.")
    parser.add_argument("--cli-bin", default=None, help="Path to haskavel executable")
    parser.add_argument("--json-summary", default=None, help="Optional output path for JSON summary")
    parser.add_argument("--keep-temp", action="store_true", help="Keep temp directory on exit")
    args = parser.parse_args()

    cli_bin = resolve_cli_bin(REPO_ROOT, args.cli_bin)
    summary = run_pilot_a(REPO_ROOT, cli_bin=cli_bin, keep_temp=args.keep_temp)
    if args.json_summary:
        write_json(Path(args.json_summary), summary)
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
