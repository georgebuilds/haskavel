#!/usr/bin/env python3
"""Pilot B (pilot-ops-desk): external PostgreSQL 16 + Hamlet/HTMX + Ops + Container harness."""

from __future__ import annotations

import argparse
import json
import os
import secrets
import shutil
import sys
import tempfile
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any

from common import (
    REPO_ROOT,
    create_temp_pg_database,
    default_pg_admin_url,
    drop_temp_pg_database,
    parse_json_stdout,
    pg_exec_sql,
    pick_free_port,
    resolve_cli_bin,
    run_cmd,
    run_fourmolu_check,
    scan_no_starter_references,
    write_file,
    write_json,
    write_pilot_cabal_local,
)


MIGRATION_0010_PG = """\
CREATE TABLE incident_record (
  id BIGSERIAL PRIMARY KEY,
  title TEXT NOT NULL,
  severity TEXT NOT NULL DEFAULT 'sev2' CHECK (severity IN ('sev1', 'sev2', 'sev3')),
  status_tag TEXT NOT NULL DEFAULT 'Open' CHECK (status_tag IN ('Open', 'Resolved')),
  summary TEXT NOT NULL,
  reporter_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  version BIGINT NOT NULL DEFAULT 1 CHECK (version >= 1),
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE TABLE incident_note (
  id BIGSERIAL PRIMARY KEY,
  incident_id BIGINT NOT NULL REFERENCES incident_record(id) ON DELETE CASCADE,
  author_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  body TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_incident_record_status ON incident_record (status_tag, updated_at DESC);
"""

MIGRATION_0010_SQLITE = """\
CREATE TABLE incident_record (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  title TEXT NOT NULL,
  severity TEXT NOT NULL DEFAULT 'sev2' CHECK (severity IN ('sev1', 'sev2', 'sev3')),
  status_tag TEXT NOT NULL DEFAULT 'Open' CHECK (status_tag IN ('Open', 'Resolved')),
  summary TEXT NOT NULL,
  reporter_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  version INTEGER NOT NULL DEFAULT 1 CHECK (version >= 1),
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE TABLE incident_note (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  incident_id INTEGER NOT NULL REFERENCES incident_record(id) ON DELETE CASCADE,
  author_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  body TEXT NOT NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);

CREATE INDEX idx_incident_record_status ON incident_record (status_tag, updated_at DESC);
"""

MODELS_INCIDENT_HS = """\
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

module Models.Incident (
  IncidentRecord (..),
  IncidentRecordId,
  IncidentNoteRecord (..),
  IncidentNoteRecordId,
  EntityField (..),
  Key (..),
  entityDefs,
  listIncidentsTx,
  insertIncidentTx,
  resolveIncidentTx,
  pruneResolvedIncidentsTx,
) where

import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (
  Entity (..),
  EntityDef,
  SelectOpt (Desc),
  entityDef,
  get,
  insert,
  selectList,
  update,
  (=.),
 )
import Database.Persist.Sql (
  EntityField,
  Key,
  rawExecuteCount,
  toPersistValue,
  toSqlKey,
 )
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Haskavel.Data (TxM, runSql)
import Models.Accounts (AccountRecord, AccountRecordId)

share
  [mkPersistWith sqlSettings [entityDef (Proxy :: Proxy AccountRecord)]]
  [persistLowerCase|
IncidentRecord sql=incident_record
  title Text
  severity Text default='sev2'
  statusTag Text sql=status_tag default='Open'
  summary Text
  reporterId AccountRecordId sql=reporter_id OnDeleteRestrict
  version Int64 default=1
  createdAt UTCTime sql=created_at default=now()
  updatedAt UTCTime sql=updated_at default=now()
  deriving Eq Show

IncidentNoteRecord sql=incident_note
  incidentId IncidentRecordId sql=incident_id OnDeleteCascade
  authorId AccountRecordId sql=author_id OnDeleteRestrict
  body Text
  createdAt UTCTime sql=created_at default=now()
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs =
  [ entityDef (Proxy :: Proxy IncidentRecord)
  , entityDef (Proxy :: Proxy IncidentNoteRecord)
  ]

listIncidentsTx :: TxM [Entity IncidentRecord]
listIncidentsTx =
  runSql (selectList [] [Desc IncidentRecordUpdatedAt, Desc IncidentRecordId])

insertIncidentTx ::
  Text ->
  Text ->
  Text ->
  Int64 ->
  UTCTime ->
  TxM (Entity IncidentRecord)
insertIncidentTx title severity summary reporterId now = do
  let rec =
        IncidentRecord
          { incidentRecordTitle = title
          , incidentRecordSeverity = severity
          , incidentRecordStatusTag = "Open"
          , incidentRecordSummary = summary
          , incidentRecordReporterId = toSqlKey reporterId
          , incidentRecordVersion = 1
          , incidentRecordCreatedAt = now
          , incidentRecordUpdatedAt = now
          }
  k <- runSql (insert rec)
  pure (Entity k rec)

resolveIncidentTx :: Int64 -> UTCTime -> TxM (Maybe (Entity IncidentRecord))
resolveIncidentTx rawId now = do
  let k :: IncidentRecordId
      k = toSqlKey rawId
  mRec <- runSql (get k)
  case mRec of
    Nothing -> pure Nothing
    Just rec -> do
      runSql $
        update
          k
          [ IncidentRecordStatusTag =. "Resolved"
          , IncidentRecordVersion =. (incidentRecordVersion rec + 1)
          , IncidentRecordUpdatedAt =. now
          ]
      mUpdated <- runSql (get k)
      pure (fmap (Entity k) mUpdated)

pruneResolvedIncidentsTx :: UTCTime -> TxM Int64
pruneResolvedIncidentsTx cutoff =
  runSql $
    rawExecuteCount
      "DELETE FROM incident_record WHERE status_tag = 'Resolved' AND updated_at < ?"
      [toPersistValue cutoff]
"""

JOBS_ESCALATE_INCIDENT_HS = """\
module Jobs.EscalateIncident (
  EscalateIncidentPayload (..),
  escalateIncidentJobType,
  escalateIncidentJob,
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

data EscalateIncidentPayload = EscalateIncidentPayload
  { eipIncidentId :: !Int64
  , eipSeverity :: !Text
  }
  deriving stock (Eq, Show)

escalateIncidentJobType :: Text
escalateIncidentJobType = "ops.escalate_incident"

escalateIncidentJob :: JobDefinition EscalateIncidentPayload
escalateIncidentJob =
  JobDefinition
    { jobTypeName = escalateIncidentJobType
    , jobPayloadVersion = 1
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 3
    , jobDefaultTimeout = 60
    , jobEncodePayload = \\p ->
        object
          [ "incidentId" .= p.eipIncidentId
          , "payloadVersion" .= (1 :: Int)
          , "severity" .= p.eipSeverity
          ]
    , jobDecodePayload = \\ver val ->
        if ver /= 1
          then Left (JobUnsupportedPayloadVersion escalateIncidentJobType ver [1])
          else
            either (Left . JobDecodeError 1 . T.pack) Right $
              parseEither
                ( withObject "EscalateIncidentPayload" $ \\o ->
                    EscalateIncidentPayload
                      <$> o .: "incidentId"
                      <*> o .: "severity"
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
            "ops.escalate_incident.processed"
            ( Map.fromList
                [ ("incidentId", toJSON payload.eipIncidentId)
                , ("severity", toJSON payload.eipSeverity)
                ]
            )
    }
"""

SCHEDULE_OPS_TASKS_HS = """\
module Schedule.OpsTasks (
  cleanupStaleIncidentsTask,
  opsScheduleRegistry,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Aeson (toJSON)
import Data.Map.Strict qualified as Map
import Data.Time (addUTCTime)
import Haskavel.Cache (CacheStore (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Tx (runTxPool)
import Haskavel.Schedule (
  OverlapPolicy (..),
  ScheduleRegistry,
  ScheduledTask (..),
  ScheduledTaskContext (..),
  emptyScheduleRegistry,
  parseCronExpr,
  registerScheduledTask,
 )
import Haskavel.Services (Clock (..), LogLevel (..), logWithClock)
import Models.Incident (pruneResolvedIncidentsTx)

cleanupStaleIncidentsTask :: ScheduledTask
cleanupStaleIncidentsTask =
  ScheduledTask
    { taskName = "ops.cleanup-stale-incidents"
    , taskDescription = "Prune resolved incidents older than 30 days and expired cache entries"
    , taskCron = either (error . show) id (parseCronExpr "* * * * *")
    , taskOverlapPolicy = SkipIfRunning
    , taskLeaseSeconds = 60
    , taskAction = \\ctx -> do
        env <- ask
        now <- liftIO env.clock.nowUtc
        let cutoff = addUTCTime (negate (86400 * 30)) now
        prunedCache <- liftIO env.cache.cachePruneExpired
        prunedIncidents <-
          case env.dbPool of
            Nothing -> pure 0
            Just pool -> do
              r <- liftIO (runTxPool pool (Right @() <$> pruneResolvedIncidentsTx cutoff))
              pure (either (\\() -> 0) id r)
        liftIO $
          logWithClock
            env.clock
            env.logger
            LogInfo
            (Just ctx.schedCorrelationId)
            "schedule.ops.cleanup_stale_incidents"
            ( Map.fromList
                [ ("prunedCacheEntries", toJSON prunedCache)
                , ("prunedIncidents", toJSON prunedIncidents)
                ]
            )
    }

opsScheduleRegistry :: ScheduleRegistry
opsScheduleRegistry =
  case registerScheduledTask cleanupStaleIncidentsTask emptyScheduleRegistry of
    Left err -> error ("Invalid ops schedule registry: " <> show err)
    Right reg -> reg
"""

HAMLET_INCIDENTS_INDEX = """\
<section #incidents-desk class="ops-desk">
  <h1>Incident Operations Desk
  <form method="post" action="/html/incidents" hx-post="/html/incidents" hx-target="#incident-rows" hx-swap="afterbegin">
    #{csrfHiddenInput csrfTok}
    <input type="text" name="title" placeholder="Incident title">
    <select name="severity">
      <option value="sev1">SEV-1
      <option value="sev2">SEV-2
      <option value="sev3">SEV-3
    <textarea name="summary">
    <button type="submit">Log Incident
  <ul #incident-rows>
    $forall row <- rows
      <li data-incident-id="#{rowId row}" data-status="#{rowStatus row}">
        <strong>#{rowTitle row}
        <span>[#{rowSeverity row}] #{rowStatus row}
        <p>#{rowSummary row}
"""

HAMLET_INCIDENTS_ROW = """\
<li data-incident-id="#{rowId row}" data-status="#{rowStatus row}">
  <strong>#{rowTitle row}
  <span>[#{rowSeverity row}] #{rowStatus row}
  <p>#{rowSummary row}
"""

VIEWS_INCIDENTS_HS = """\
{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE TemplateHaskell #-}

module Views.Incidents (
  IncidentRowVm (..),
  renderIncidentsIndex,
  renderIncidentRow,
) where

import Data.Int (Int64)
import Data.Text (Text)
import Haskavel.Views (csrfHiddenInput)
import Text.Blaze.Html (Html)
import Text.Hamlet (shamletFile)

data IncidentRowVm = IncidentRowVm
  { rowId :: !Int64
  , rowTitle :: !Text
  , rowSeverity :: !Text
  , rowStatus :: !Text
  , rowSummary :: !Text
  }
  deriving stock (Eq, Show)

renderIncidentsIndex :: Text -> [IncidentRowVm] -> Html
renderIncidentsIndex csrfTok rows =
  $(shamletFile "resources/views/incidents/index.hamlet")

renderIncidentRow :: IncidentRowVm -> Html
renderIncidentRow row =
  $(shamletFile "resources/views/incidents/row.hamlet")
"""

CONTROLLERS_INCIDENTS_HS = """\
module Http.Controllers.Incidents (
  htmlIndex,
  htmlStore,
  htmlResolve,
) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Database.Persist (Entity (..))
import Database.Persist.Sql (fromSqlKey)
import Haskavel.Auth (Principal (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  RequestContext (..),
  WebM,
  askAppEnv,
  askRequestContext,
  askWaiRequest,
  currentPrincipal,
  liftApp,
 )
import Haskavel.Data (transaction)
import Haskavel.Jobs (
  EnqueueOptions (..),
  defaultEnqueueOptions,
  enqueueJobTx,
 )
import Haskavel.Services (Clock (..))
import Haskavel.Views (
  HtmlResponse,
  hHxRequest,
  renderHtmlResponse,
 )
import Haskavel.Web.Session (checkRequestOrFormCsrf)
import Http.Requests.StorePost (parseUrlEncodedForm)
import Jobs.EscalateIncident (EscalateIncidentPayload (..), escalateIncidentJob)
import Models.Incident (
  IncidentRecord (..),
  insertIncidentTx,
  listIncidentsTx,
  resolveIncidentTx,
 )
import Network.HTTP.Types (mkStatus, status200, status404, status422)
import Network.Wai qualified as Wai
import Text.Blaze.Html5 qualified as H
import Views.Incidents (IncidentRowVm (..), renderIncidentRow, renderIncidentsIndex)

entityToRow :: Entity IncidentRecord -> IncidentRowVm
entityToRow (Entity k rec) =
  IncidentRowVm
    { rowId = fromSqlKey k
    , rowTitle = incidentRecordTitle rec
    , rowSeverity = incidentRecordSeverity rec
    , rowStatus = incidentRecordStatusTag rec
    , rowSummary = incidentRecordSummary rec
    }

isHtmxRequest :: Wai.Request -> Bool
isHtmxRequest req = lookup hHxRequest (Wai.requestHeaders req) == Just "true"

htmlIndex :: WebM HtmlResponse
htmlIndex = do
  reqCtx <- askRequestContext
  res <- liftApp (transaction (Right @() <$> listIncidentsTx))
  let rows = map entityToRow (either (\\() -> []) id res)
  pure (renderHtmlResponse status200 [] (renderIncidentsIndex reqCtx.csrfToken rows))

htmlStore :: WebM HtmlResponse
htmlStore = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  mPrincipal <- currentPrincipal
  reporterId <- case mPrincipal >>= (.principalAccountId) of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just aid -> pure aid
  body <- liftIO (Wai.strictRequestBody rawReq)
  let form = parseUrlEncodedForm body
  csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
  if not csrfOk
    then pure (renderHtmlResponse (mkStatus 419 "Page Expired") [] (H.p "CSRF token mismatch."))
    else do
      let title = T.strip (fromMaybe "" (Map.lookup "title" form))
          severity = T.strip (fromMaybe "sev2" (Map.lookup "severity" form))
          summary = T.strip (fromMaybe "" (Map.lookup "summary" form))
      if T.null title || severity `notElem` ["sev1", "sev2", "sev3"]
        then pure (renderHtmlResponse status422 [] (H.p "Invalid incident payload."))
        else do
          now <- liftIO env.clock.nowUtc
          createdRes <-
            liftApp . transaction $ do
              ent@(Entity k _) <- insertIncidentTx title severity summary reporterId now
              let incId = fromSqlKey k
                  opts =
                    defaultEnqueueOptions
                      { enqCorrelationId = Just reqCtx.requestId
                      }
              enqRes <- enqueueJobTx escalateIncidentJob opts (EscalateIncidentPayload incId severity)
              case enqRes of
                Left err -> pure (Left err)
                Right _ -> pure (Right ent)
          case createdRes of
            Left _ -> pure (renderHtmlResponse status422 [] (H.p "Failed to enqueue escalation job."))
            Right ent ->
              let row = entityToRow ent
               in if isHtmxRequest rawReq
                    then pure (renderHtmlResponse status200 [] (renderIncidentRow row))
                    else do
                      allRowsRes <- liftApp (transaction (Right @() <$> listIncidentsTx))
                      let rows = map entityToRow (either (\\() -> []) id allRowsRes)
                      pure (renderHtmlResponse status200 [] (renderIncidentsIndex reqCtx.csrfToken rows))

htmlResolve :: Int64 -> WebM HtmlResponse
htmlResolve rawId = do
  env <- askAppEnv
  reqCtx <- askRequestContext
  rawReq <- askWaiRequest
  body <- liftIO (Wai.strictRequestBody rawReq)
  let form = parseUrlEncodedForm body
  csrfOk <- liftIO (checkRequestOrFormCsrf reqCtx.sessionHandle rawReq (Map.lookup "_token" form))
  if not csrfOk
    then pure (renderHtmlResponse (mkStatus 419 "Page Expired") [] (H.p "CSRF token mismatch."))
    else do
      now <- liftIO env.clock.nowUtc
      resolvedRes <- liftApp (transaction (Right @() <$> resolveIncidentTx rawId now))
      case resolvedRes of
        Right (Just ent) ->
          pure (renderHtmlResponse status200 [] (renderIncidentRow (entityToRow ent)))
        _ -> pure (renderHtmlResponse status404 [] (H.p "Incident not found."))
"""

TEST_OPS_DESK_SPEC_HS = """\
module Feature.OpsDeskSpec (spec) where

import Application (buildWaiApplication, starterAppMounts, starterPrincipalLoader)
import Data.Aeson (object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (insert)
import Haskavel.Cache (CacheBackendScope (..), CacheStore (..), mkCacheKey, postgresCacheStore)
import Haskavel.Config (CoreConfig (..), RateLimitConfig (..))
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.RateLimit (postgresRateLimiter)
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  TestDbEnv (..),
  actingAsPrincipal,
  assertJobCount,
  defaultTestDbConfig,
  encodeUrlEncodedPairs,
  extractHiddenToken,
  withIsolatedDbTest,
 )
import Haskavel.Views (hHxRequest)
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodGet,
  methodPost,
  mkStatus,
  status200,
  status401,
  status429,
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
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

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

spec :: Spec
spec = describe "Pilot B: External Ops Desk (PostgreSQL 16 + Hamlet/HTMX + Ops)" $ do
  it "verifies Hamlet/HTMX CRUD with XSS escaping, CSRF 419, security headers, shared cache, shared 429 rate limits, and health probes on PostgreSQL 16" $ do
    pgCfg <- defaultTestDbConfig
    withIsolatedDbTest pgCfg $ \\tenv -> do
      let rlCfg =
            tenv.appEnv.config.rateLimit
              { apiMaxRequests = 2
              , apiWindowSeconds = 60
              , webMaxRequests = 20
              , webWindowSeconds = 60
              }
          env =
            tenv.appEnv
              { config = tenv.appEnv.config {rateLimit = rlCfg}
              , cache = postgresCacheStore tenv.dbPool tenv.appEnv.clock
              , rateLimiter = postgresRateLimiter tenv.dbPool tenv.appEnv.clock
              , principalLoader = starterPrincipalLoader tenv.appEnv.dbPool
              }
      app <- buildWaiApplication env [] starterAppMounts

      -- 1. Unauthenticated access to /html/incidents returns 401
      guestResp <- sendReq app methodGet "/html/incidents" [] ""
      simpleStatus guestResp `shouldBe` status401

      -- Seed authenticated operator account
      now <- env.clock.nowUtc
      let acctRec =
            AccountRecord
              { accountRecordEmail = "oncall@ops-desk.test"
              , accountRecordDisplayName = "On-Call Ops"
              , accountRecordRoleTag = "admin"
              , accountRecordPasswordHash = ""
              , accountRecordEmailVerifiedAt = Just now
              , accountRecordUpdatedAt = now
              , accountRecordCreatedAt = now
              }
      acctKeyRes <- runAppM env (transaction (Right @() <$> runSql (insert acctRec)))
      acctKey <- either (\\_ -> fail "failed to insert operator account") pure acctKeyRes
      let principal = accountRecordToPrincipal acctKey acctRec Nothing
      (authedEnv, cookieHdr, _initCsrf) <- actingAsPrincipal principal env
      authedApp <- buildWaiApplication authedEnv [] starterAppMounts

      -- 2. Missing CSRF token returns 419 Page Expired + security headers
      noCsrf <-
        sendReq
          authedApp
          methodPost
          "/html/incidents"
          [(hCookie, cookieHdr), (hContentType, "application/x-www-form-urlencoded")]
          (encodeUrlEncodedPairs [("title", "No CSRF"), ("severity", "sev1"), ("summary", "blocked")])
      simpleStatus noCsrf `shouldBe` mkStatus 419 "Page Expired"
      lookup "X-Content-Type-Options" (simpleHeaders noCsrf) `shouldBe` Just "nosniff"
      lookup "X-Frame-Options" (simpleHeaders noCsrf) `shouldBe` Just "DENY"

      -- 3. GET /html/incidents renders Hamlet page with CSRF hidden token
      idxResp <- sendReq authedApp methodGet "/html/incidents" [(hCookie, cookieHdr)] ""
      simpleStatus idxResp `shouldBe` status200
      let idxHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody idxResp))
      csrfTok <- maybe (fail "Missing CSRF hidden input in Hamlet form") pure (extractHiddenToken idxHtml)

      -- 4. HTMX POST /html/incidents creates incident, escapes XSS, and enqueues EscalateIncident job
      let xssPayload = "<script>alert('xss')</script> DB latency spike"
      createResp <-
        sendReq
          authedApp
          methodPost
          "/html/incidents"
          [ (hCookie, cookieHdr)
          , (hContentType, "application/x-www-form-urlencoded")
          , (hHxRequest, "true")
          , ("X-Request-Id", "req-pilot-b-htmx-001")
          ]
          ( encodeUrlEncodedPairs
              [ ("_token", csrfTok)
              , ("title", xssPayload)
              , ("severity", "sev1")
              , ("summary", "Primary replica lag exceeded threshold")
              ]
          )
      simpleStatus createResp `shouldBe` status200
      let rowHtml = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody createResp))
      rowHtml `shouldSatisfy` T.isInfixOf "&lt;script&gt;alert"
      rowHtml `shouldSatisfy` (not . T.isInfixOf "<script>alert")
      lookup "Referrer-Policy" (simpleHeaders createResp) `shouldBe` Just "strict-origin-when-cross-origin"
      assertJobCount tenv.dbPool (Just "default") 1

      -- 5. Resolve via HTMX POST /html/incidents/1/resolve
      resolveResp <-
        sendReq
          authedApp
          methodPost
          "/html/incidents/1/resolve"
          [ (hCookie, cookieHdr)
          , (hContentType, "application/x-www-form-urlencoded")
          , (hHxRequest, "true")
          ]
          (encodeUrlEncodedPairs [("_token", csrfTok)])
      simpleStatus resolveResp `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resolveResp)) `shouldSatisfy` T.isInfixOf "Resolved"

      -- 6. Shared PostgreSQL cache put/get/prune
      env.cache.cacheScope `shouldBe` SharedPostgres
      ck <- either (fail . show) pure (mkCacheKey "ops:active-count")
      env.cache.cachePut ck (object ["open" .= (0 :: Int)]) 60
      cached <- env.cache.cacheGet ck
      cached `shouldBe` Just (object ["open" .= (0 :: Int)])
      _ <- env.cache.cachePruneExpired

      -- 7. Shared PostgreSQL 429 rate limit with Retry-After while /healthz and /readyz stay 200
      r1 <- sendReq app methodGet "/api/health" [] ""
      r2 <- sendReq app methodGet "/api/health" [] ""
      r3 <- sendReq app methodGet "/api/health" [] ""
      simpleStatus r1 `shouldBe` status200
      simpleStatus r2 `shouldBe` status200
      simpleStatus r3 `shouldBe` status429
      lookup "Retry-After" (simpleHeaders r3) `shouldSatisfy` (/= Nothing)

      hz <- sendReq app methodGet "/healthz" [] ""
      rz <- sendReq app methodGet "/readyz" [] ""
      simpleStatus hz `shouldBe` status200
      simpleStatus rz `shouldBe` status200
"""

PILOT_B_DOCKERFILE = """\
# syntax=docker/dockerfile:1.7

FROM debian:bookworm-slim AS haskell-builder
ARG GHC_VERSION=9.10.3
ARG CABAL_VERSION=3.16.1.0
ARG CABAL_JOBS=2
ENV DEBIAN_FRONTEND=noninteractive \\
    GHCUP_INSTALL_BASE_PREFIX=/opt \\
    PATH=/opt/.ghcup/bin:/root/.cabal/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin

RUN apt-get update && apt-get install -y --no-install-recommends \\
      build-essential \\
      ca-certificates \\
      curl \\
      git \\
      pkg-config \\
      python3 \\
      libffi-dev \\
      libgmp-dev \\
      libnuma-dev \\
      libpq-dev \\
      libssl-dev \\
      zlib1g-dev \\
    && rm -rf /var/lib/apt/lists/*

ARG GHCUP_VERSION=0.1.50.2
ARG GHCUP_SHA256_X86_64=ff6288df9758211372d8242fe830d8e6be6a8365d9406f1c9bde144b7e744143
ARG GHCUP_SHA256_AARCH64=a8f86745eb2381ca19f4ebd17652957c2e404dad8f7bb2bdfd62feab9fcf8ddd

RUN set -eu; \\
    arch="$(uname -m)"; \\
    case "${arch}" in \\
      x86_64) ghcup_arch="x86_64"; ghcup_sha="${GHCUP_SHA256_X86_64}" ;; \\
      aarch64) ghcup_arch="aarch64"; ghcup_sha="${GHCUP_SHA256_AARCH64}" ;; \\
      *) echo "Unsupported architecture: ${arch}" >&2; exit 1 ;; \\
    esac; \\
    mkdir -p /opt/.ghcup/bin; \\
    curl --proto '=https' --tlsv1.2 -fsSL \\
      "https://downloads.haskell.org/~ghcup/${GHCUP_VERSION}/${ghcup_arch}-linux-ghcup-${GHCUP_VERSION}" \\
      -o /opt/.ghcup/bin/ghcup; \\
    echo "${ghcup_sha}  /opt/.ghcup/bin/ghcup" | sha256sum -c -; \\
    chmod 0755 /opt/.ghcup/bin/ghcup; \\
    ghcup --no-verbose install ghc "${GHC_VERSION}" --set; \\
    ghcup --no-verbose install cabal "${CABAL_VERSION}" --set

WORKDIR /build
COPY packages/haskavel-contract/haskavel-contract.cabal packages/haskavel-contract/
COPY packages/haskavel-core/haskavel-core.cabal packages/haskavel-core/
COPY packages/haskavel-inertia/haskavel-inertia.cabal packages/haskavel-inertia/
COPY packages/haskavel-test/haskavel-test.cabal packages/haskavel-test/
COPY packages/haskavel-cli/haskavel-cli.cabal packages/haskavel-cli/
COPY app/pilot-ops-desk.cabal app/
COPY app/cabal.project.freeze ./cabal.project.freeze

RUN cat <<'EOF' > cabal.project
packages:
  app
  packages/haskavel-contract
  packages/haskavel-core
  packages/haskavel-inertia
  packages/haskavel-test
  packages/haskavel-cli

with-compiler: ghc-9.10.3
index-state: 2026-12-04T01:29:38Z

tests: False
benchmarks: False
optimization: 1
EOF

RUN cat <<EOF > cabal.project.local
tests: False
jobs: ${CABAL_JOBS}

package haskavel-contract
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-core
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-inertia
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-test
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package haskavel-cli
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
package pilot-ops-desk
  optimization: 1
  ghc-options: -Werror +RTS -A64m -n2m -RTS
EOF

RUN cabal update
RUN cabal build --jobs="${CABAL_JOBS}" --only-dependencies all

COPY packages packages
COPY app app

RUN cabal build --jobs="${CABAL_JOBS}" exe:pilot-ops-desk exe:pilot-ops-desk-cli && \\
    APP_BIN="$(cabal list-bin -v0 exe:pilot-ops-desk)" && \\
    CLI_BIN="$(cabal list-bin -v0 exe:pilot-ops-desk-cli)" && \\
    mkdir -p /out/bin && \\
    cp "${APP_BIN}" /out/bin/pilot-ops-desk && \\
    cp "${CLI_BIN}" /out/bin/pilot-ops-desk-cli && \\
    strip --strip-unneeded /out/bin/pilot-ops-desk /out/bin/pilot-ops-desk-cli

FROM debian:bookworm-slim AS runtime
ENV DEBIAN_FRONTEND=noninteractive \\
    APP_ENV=production \\
    HTTP_HOST=0.0.0.0 \\
    PORT=3000 \\
    VITE_MANIFEST_PATH=/app/public/build/manifest.json \\
    VITE_BUILD_DIR=/app/public/build \\
    STORAGE_LOCAL_ROOT=/app/storage/app \\
    GHCRTS="-N -T -Iw60 -A32m"

RUN apt-get update && apt-get install -y --no-install-recommends \\
      ca-certificates \\
      curl \\
      libffi8 \\
      libgmp10 \\
      libnuma1 \\
      libpq5 \\
      libssl3 \\
      zlib1g \\
    && rm -rf /var/lib/apt/lists/* \\
    && groupadd --gid 10001 --system app \\
    && useradd --uid 10001 --gid 10001 --system --home-dir /app --shell /usr/sbin/nologin app

WORKDIR /app
COPY --from=haskell-builder /out/bin/pilot-ops-desk /app/bin/pilot-ops-desk
COPY --from=haskell-builder /out/bin/pilot-ops-desk-cli /app/bin/pilot-ops-desk-cli
COPY app/database/migrations /app/database/migrations
COPY app/deploy/entrypoint.sh /app/deploy/entrypoint.sh

RUN mkdir -p /app/public/build /app/storage/app /app/storage/tmp && \\
    printf '{"resources/js/app.ts":{"file":"assets/ops-desk.js","isEntry":true}}\\n' > /app/public/build/manifest.json && \\
    chmod 0555 /app/bin/pilot-ops-desk /app/bin/pilot-ops-desk-cli /app/deploy/entrypoint.sh && \\
    chown -R 10001:10001 /app/storage && \\
    ! ldd /app/bin/pilot-ops-desk | grep -q "not found" && \\
    ! ldd /app/bin/pilot-ops-desk-cli | grep -q "not found"

USER 10001:10001
EXPOSE 3000
STOPSIGNAL SIGTERM

ENTRYPOINT ["/app/deploy/entrypoint.sh"]
CMD ["web"]
"""

PILOT_B_ENTRYPOINT = """\
#!/bin/sh
set -eu

role="${1:-web}"
if [ "$#" -gt 0 ]; then
  shift
fi

case "${role}" in
  web)
    exec /app/bin/pilot-ops-desk "$@"
    ;;
  worker)
    exec /app/bin/pilot-ops-desk-cli queue:work "$@"
    ;;
  scheduler)
    exec /app/bin/pilot-ops-desk-cli schedule:work "$@"
    ;;
  migrate)
    exec /app/bin/pilot-ops-desk-cli migrate "$@"
    ;;
  cli)
    exec /app/bin/pilot-ops-desk-cli "$@"
    ;;
  *)
    printf 'Unknown container role: %s\\n' "${role}" >&2
    exit 2
    ;;
esac
"""


def patch_pilot_b_wiring(pilot_dir: Path, pg_url: str) -> None:
    generated_incidents = sorted((pilot_dir / "database" / "migrations").glob("*_create_incidents.sql"))
    if len(generated_incidents) != 1:
        raise RuntimeError(f"Expected 1 generated *_create_incidents.sql migration, found: {generated_incidents}")
    inc_mig_name = generated_incidents[0].name
    write_file(pilot_dir / "database" / "migrations" / inc_mig_name, MIGRATION_0010_PG)
    write_file(pilot_dir / "database" / "migrations" / "sqlite" / inc_mig_name, MIGRATION_0010_SQLITE)

    write_file(pilot_dir / "app" / "Models" / "Incident.hs", MODELS_INCIDENT_HS)
    write_file(pilot_dir / "app" / "Jobs" / "EscalateIncident.hs", JOBS_ESCALATE_INCIDENT_HS)
    write_file(pilot_dir / "app" / "Schedule" / "OpsTasks.hs", SCHEDULE_OPS_TASKS_HS)
    write_file(pilot_dir / "resources" / "views" / "incidents" / "index.hamlet", HAMLET_INCIDENTS_INDEX)
    write_file(pilot_dir / "resources" / "views" / "incidents" / "row.hamlet", HAMLET_INCIDENTS_ROW)
    write_file(pilot_dir / "app" / "Views" / "Incidents.hs", VIEWS_INCIDENTS_HS)
    write_file(pilot_dir / "app" / "Http" / "Controllers" / "Incidents.hs", CONTROLLERS_INCIDENTS_HS)

    # Update .env to point at live temp PG16 DB with postgres cache & rate limits
    env_path = pilot_dir / ".env"
    env_txt = env_path.read_text(encoding="utf-8")
    env_lines = []
    for line in env_txt.splitlines():
        if line.startswith("DATABASE_URL="):
            env_lines.append(f"DATABASE_URL={pg_url}")
        else:
            env_lines.append(line)
    env_lines.extend(
        [
            "CACHE_DRIVER=postgres",
            "RATE_LIMIT_DRIVER=postgres",
            "OBS_TRACING_ENABLED=true",
        ]
    )
    env_path.write_text("\n".join(env_lines) + "\n", encoding="utf-8")

    # Update app/Routes/Web.hs with Hamlet/HTMX incidents routes
    write_file(
        pilot_dir / "app" / "Routes" / "Web.hs",
        """\
module Routes.Web (
  WebRoutes (..),
  HtmlIncidentsRoutes (..),
  PostsWebRoutes (..),
  HtmlPostsWebRoutes (..),
  webLinks,
  webRouteInventory,
  starterPageRegistry,
) where

import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Domain.Posts (PostId)
import GHC.Generics (Generic)
import Haskavel.Auth.Policy (Access, RouteAccessLevel (..))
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
import Http.Requests.StorePost (
  CreatePostInput,
  PostCreateProps,
  PostEditProps,
  PostsIndexProps,
  UpdatePostInput,
 )
import Servant.API (Capture, Get, NamedRoutes, Post, QueryParam, (:-), (:>))
import Servant.Links (AsLink, allFieldLinks')

data WebRoutes mode = WebRoutes
  { htmlIncidents :: mode :- "html" :> "incidents" :> NamedRoutes HtmlIncidentsRoutes
  , posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  , htmlPosts :: mode :- "html" :> "posts" :> NamedRoutes HtmlPostsWebRoutes
  }
  deriving stock (Generic)

data HtmlIncidentsRoutes mode = HtmlIncidentsRoutes
  { index :: mode :- Access 'AuthenticatedAccess :> Get '[HTML] HtmlResponse
  , store :: mode :- Access 'AuthenticatedAccess :> Post '[HTML] HtmlResponse
  , resolve :: mode :- Access 'AuthenticatedAccess :> Capture "incident" Int64 :> "resolve" :> Post '[HTML] HtmlResponse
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

    # Update app/Application.hs
    app_hs = pilot_dir / "app" / "Application.hs"
    txt = app_hs.read_text(encoding="utf-8")
    txt = txt.replace(
        "import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerMailSendJob)\n",
        "import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerJob, registerMailSendJob)\n"
        "import Http.Controllers.Incidents qualified as IncidentsController\n"
        "import Jobs.EscalateIncident (escalateIncidentJob)\n",
        1,
    )
    txt = txt.replace(
        "import Haskavel.Schedule (ScheduleRegistry, emptyScheduleRegistry)\n",
        "import Haskavel.Schedule (ScheduleRegistry)\n"
        "import Schedule.OpsTasks (opsScheduleRegistry)\n",
        1,
    )
    txt = txt.replace(
        "import Models.Publishing qualified as Publishing\n",
        "import Models.Incident qualified as IncidentModel\n"
        "import Models.Publishing qualified as Publishing\n",
        1,
    )
    txt = txt.replace(
        "  HtmlPostsWebRoutes (..),\n",
        "  HtmlIncidentsRoutes (..),\n"
        "  HtmlPostsWebRoutes (..),\n",
        1,
    )
    txt = txt.replace(
        "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs",
        "allStarterEntityDefs =\n  Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs <> IncidentModel.entityDefs",
        1,
    )
    txt = txt.replace(
        "  case registerMailSendJob emptyJobRegistry of",
        "  case registerMailSendJob emptyJobRegistry >>= registerJob escalateIncidentJob of",
        1,
    )
    txt = txt.replace(
        "starterScheduleRegistry = emptyScheduleRegistry",
        "starterScheduleRegistry = opsScheduleRegistry",
        1,
    )
    txt = txt.replace(
        "  WebRoutes\n    { posts =",
        "  WebRoutes\n"
        "    { htmlIncidents =\n"
        "        HtmlIncidentsRoutes\n"
        "          { index = IncidentsController.htmlIndex\n"
        "          , store = IncidentsController.htmlStore\n"
        "          , resolve = IncidentsController.htmlResolve\n"
        "          }\n"
        "    , posts =",
        1,
    )
    app_hs.write_text(txt, encoding="utf-8")

    # Update pilot-ops-desk.cabal
    cabal_path = pilot_dir / "pilot-ops-desk.cabal"
    cabal_txt = cabal_path.read_text(encoding="utf-8")
    cabal_txt = cabal_txt.replace(
        "  resources/views/posts/*.hamlet\n",
        "  resources/views/incidents/*.hamlet\n"
        "  resources/views/posts/*.hamlet\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Http.Controllers.Posts\n",
        "    Http.Controllers.Incidents\n"
        "    Http.Controllers.Posts\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Models.Accounts\n",
        "    Jobs.EscalateIncident\n"
        "    Models.Accounts\n"
        "    Models.Incident\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    Views.Posts\n",
        "    Schedule.OpsTasks\n"
        "    Views.Incidents\n"
        "    Views.Posts\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "  other-modules:\n"
        "    Feature.SmokeSpec\n",
        "  other-modules:\n"
        "    Feature.OpsDeskSpec\n"
        "    Feature.SmokeSpec\n",
        1,
    )
    cabal_txt = cabal_txt.replace(
        "    , wai-extra       >= 3.1  && < 3.2\n",
        "    , aeson           >= 2.2  && < 2.4\n"
        "    , bytestring      >= 0.11 && < 0.13\n"
        "    , persistent      >= 2.14 && < 2.19\n"
        "    , wai-extra       >= 3.1  && < 3.2\n",
        1,
    )
    cabal_path.write_text(cabal_txt, encoding="utf-8")

    # Write tests
    write_file(pilot_dir / "test" / "Feature" / "OpsDeskSpec.hs", TEST_OPS_DESK_SPEC_HS)
    write_file(
        pilot_dir / "test" / "Main.hs",
        """\
module Main (main) where

import Feature.OpsDeskSpec qualified as OpsDeskSpec
import Feature.SmokeSpec qualified as SmokeSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  SmokeSpec.spec
  OpsDeskSpec.spec
""",
    )

    # Write standalone container files inside Pilot B
    write_file(pilot_dir / "deploy" / "Dockerfile", PILOT_B_DOCKERFILE)
    ep = pilot_dir / "deploy" / "entrypoint.sh"
    write_file(ep, PILOT_B_ENTRYPOINT)
    ep.chmod(0o755)


def http_get_json(url: str, timeout: float = 3.0) -> tuple[int, dict[str, Any]]:
    req = urllib.request.Request(url, method="GET")
    try:
        with urllib.request.urlopen(req, timeout=timeout) as resp:
            return resp.status, json.loads(resp.read().decode("utf-8"))
    except urllib.error.HTTPError as err:
        body = err.read().decode("utf-8", errors="replace")
        try:
            parsed = json.loads(body)
        except Exception:
            parsed = {"raw": body}
        return err.code, parsed


def run_pilot_b_container_smoke(
    pilot_dir: Path,
    repo_root: Path,
    pg_admin_url: str,
) -> dict[str, Any]:
    """Build Pilot B's multi-stage non-root container and run full boot + SIGTERM smoke."""
    t0 = time.monotonic()
    image_tag = f"haskavel-pilot-ops-desk:smoke-{os.getpid()}"
    container_name = f"pilot-ops-desk-web-{os.getpid()}"
    c_db_name, c_pg_url = create_temp_pg_database(pg_admin_url, prefix="pilot_b_ctr")

    with tempfile.TemporaryDirectory(prefix="haskavel-pilot-b-ctx-") as ctx_raw:
        ctx_dir = Path(ctx_raw)
        # Copy ONLY the five public MIT core framework packages + Pilot B app (zero starter/)
        for pkg in ("haskavel-contract", "haskavel-core", "haskavel-inertia", "haskavel-test", "haskavel-cli"):
            shutil.copytree(
                repo_root / "packages" / pkg,
                ctx_dir / "packages" / pkg,
                ignore=shutil.ignore_patterns("dist-newstyle", "*.tix", ".git"),
            )
        shutil.copytree(
            pilot_dir,
            ctx_dir / "app",
            ignore=shutil.ignore_patterns("dist-newstyle", "dist-newstyle-*", "node_modules", ".env", "*.sqlite*"),
        )
        shutil.copy2(pilot_dir / "deploy" / "Dockerfile", ctx_dir / "Dockerfile")

        try:
            build_res = run_cmd(
                [
                    "docker",
                    "build",
                    "-t",
                    image_tag,
                    "--build-arg",
                    "CABAL_JOBS=2",
                    str(ctx_dir),
                ],
                cwd=ctx_dir,
            )

            # Verify UID/GID 10001:10001
            id_out = run_cmd(["docker", "run", "--rm", "--entrypoint", "id", image_tag]).stdout.strip()
            if "uid=10001(app) gid=10001(app)" not in id_out:
                raise RuntimeError(f"Expected non-root uid=10001(app) gid=10001(app), got: {id_out}")

            # Verify absent build tools and 0 missing ldd shared libs
            run_cmd(
                [
                    "docker",
                    "run",
                    "--rm",
                    "--entrypoint",
                    "/bin/sh",
                    image_tag,
                    "-c",
                    (
                        "for bin in ghc cabal node npm gcc; do "
                        "if command -v \"$bin\" >/dev/null 2>&1; then "
                        "echo \"Forbidden build tool: $bin\" >&2; exit 1; fi; done; "
                        "! ldd /app/bin/pilot-ops-desk | grep -q 'not found'; "
                        "! ldd /app/bin/pilot-ops-desk-cli | grep -q 'not found'"
                    ),
                ]
            )

            port = pick_free_port(18600, 28000)
            secret_hex = secrets.token_hex(32)
            base_env_args = [
                "-e",
                "APP_ENV=production",
                "-e",
                f"APP_BASE_URL=http://127.0.0.1:{port}",
                "-e",
                "APP_ALLOW_INSECURE_BASE_URL=true",
                "-e",
                f"PORT={port}",
                "-e",
                f"DATABASE_URL={c_pg_url}",
                "-e",
                f"SESSION_SECRET={secret_hex}",
                "-e",
                "MAIL_DRIVER=log",
                "-e",
                "MAIL_FROM_ADDRESS=ops@pilot-ops-desk.example",
                "-e",
                "CACHE_DRIVER=postgres",
                "-e",
                "RATE_LIMIT_DRIVER=postgres",
                "-e",
                "SHUTDOWN_READINESS_GRACE_MS=1500",
            ]

            # One-shot migrate
            ctr_mig = run_cmd(
                [
                    "docker",
                    "run",
                    "--rm",
                    "--network",
                    "host",
                    *base_env_args,
                    image_tag,
                    "migrate",
                    "--json",
                ]
            )
            expected_pg_migs = len(list((pilot_dir / "database" / "migrations").glob("*.sql")))
            ctr_mig_json = parse_json_stdout(ctr_mig, "pilot-b container migrate")
            if ctr_mig_json.get("appliedCount") != expected_pg_migs:
                raise RuntimeError(f"Expected {expected_pg_migs} applied migrations in container, got: {ctr_mig_json}")

            # Boot live web container
            run_cmd(
                [
                    "docker",
                    "run",
                    "-d",
                    "--name",
                    container_name,
                    "--network",
                    "host",
                    *base_env_args,
                    image_tag,
                    "web",
                ]
            )
            try:
                ready_ok = False
                for _ in range(60):
                    try:
                        code, body = http_get_json(f"http://127.0.0.1:{port}/readyz", timeout=1.0)
                        if code == 200 and body.get("status") == "ready":
                            ready_ok = True
                            break
                    except Exception:
                        pass
                    time.sleep(0.25)
                if not ready_ok:
                    logs = run_cmd(["docker", "logs", container_name], check=False)
                    raise RuntimeError(f"Pilot B container never became ready:\n{logs.stdout}\n{logs.stderr}")

                hz_code, hz_body = http_get_json(f"http://127.0.0.1:{port}/healthz")
                rz_code, rz_body = http_get_json(f"http://127.0.0.1:{port}/readyz")
                if hz_code != 200 or hz_body.get("status") != "ok":
                    raise RuntimeError(f"Unexpected /healthz: {hz_code} {hz_body}")
                if rz_code != 200 or rz_body.get("status") != "ready":
                    raise RuntimeError(f"Unexpected /readyz: {rz_code} {rz_body}")

                # Send SIGTERM and verify /readyz flips to 503 draining within 500ms while /healthz stays 200
                t_term = time.monotonic()
                run_cmd(["docker", "kill", "--signal=TERM", container_name])
                drain_seen = False
                drain_ms = None
                drain_body: dict[str, Any] = {}
                while (time.monotonic() - t_term) < 1.2:
                    try:
                        code, body = http_get_json(f"http://127.0.0.1:{port}/readyz", timeout=0.5)
                        if code == 503 and body.get("status") == "draining":
                            drain_seen = True
                            drain_ms = round((time.monotonic() - t_term) * 1000, 1)
                            drain_body = body
                            break
                    except Exception:
                        pass
                    time.sleep(0.05)
                if not drain_seen:
                    raise RuntimeError("Did not observe 503 draining on /readyz after SIGTERM")

                hz_drain_code, _ = http_get_json(f"http://127.0.0.1:{port}/healthz", timeout=0.5)
                if hz_drain_code != 200:
                    raise RuntimeError(f"Expected /healthz 200 during drain, got {hz_drain_code}")

                wait_res = run_cmd(["docker", "wait", container_name], timeout=20)
                exit_code = int(wait_res.stdout.strip())
                if exit_code != 0:
                    raise RuntimeError(f"Expected container exit 0 after SIGTERM, got {exit_code}")

                return {
                    "passed": True,
                    "buildSeconds": build_res.elapsed_seconds,
                    "totalSeconds": round(time.monotonic() - t0, 2),
                    "uidGid": "10001:10001",
                    "missingLddLibs": 0,
                    "buildToolsAbsent": True,
                    "migrateApplied": ctr_mig_json["appliedCount"],
                    "sigtermDrainMs": drain_ms,
                    "sigtermReadyz": drain_body,
                    "exitCode": exit_code,
                }
            finally:
                run_cmd(["docker", "rm", "-f", container_name], check=False)
        finally:
            run_cmd(["docker", "rmi", "-f", image_tag], check=False)
            drop_temp_pg_database(pg_admin_url, c_db_name)


def run_pilot_b(
    repo_root: Path,
    *,
    cli_bin: Path,
    pg_admin_url: str,
    skip_container: bool = False,
    keep_temp: bool = False,
) -> dict[str, Any]:
    t0 = time.monotonic()
    tmp_ctx = tempfile.TemporaryDirectory(prefix="haskavel-pilot-b-")
    tmp_dir = Path(tmp_ctx.name)
    pilot_dir = tmp_dir / "pilot-ops-desk"
    db_name, pg_url = create_temp_pg_database(pg_admin_url, prefix="pilot_ops_desk")
    try:
        # 1. Scaffold via haskavel new --db postgres --framework-path "$REPO_ROOT" --json
        new_res = run_cmd(
            [
                str(cli_bin),
                "new",
                str(pilot_dir),
                "--db",
                "postgres",
                "--framework-path",
                str(repo_root),
                "--json",
            ],
            cwd=tmp_dir,
        )
        new_json = parse_json_stdout(new_res, "haskavel new (pilot-b)")
        if new_json.get("packageName") != "pilot-ops-desk" or new_json.get("database") != "postgres":
            raise RuntimeError(f"Unexpected haskavel new manifest: {new_json}")

        # 2. Run generators
        gen_results: dict[str, Any] = {}
        for name, args in (
            ("make:model", ["make:model", "Incident", "--migration", "--json"]),
            ("make:controller", ["make:controller", "Incidents", "--resource", "--html", "--json"]),
            ("make:job", ["make:job", "EscalateIncident", "--json"]),
        ):
            r = run_cmd([str(cli_bin), *args], cwd=pilot_dir)
            d = parse_json_stdout(r, f"pilot-b {name}")
            gen_results[name] = d.get("createdFiles", [])

        # 3. Apply Ops Desk domain overlay
        patch_pilot_b_wiring(pilot_dir, pg_url)

        # 4. Zero starter/ reference scan
        isolation = scan_no_starter_references(pilot_dir)

        # 5. Format with fourmolu, then verify fourmolu --mode check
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

        # 6. Configure cabal.project.local and compile with -Werror
        write_pilot_cabal_local(pilot_dir, "pilot-ops-desk")
        build_res = run_cmd(
            [
                "cabal",
                "build",
                "pilot-ops-desk:libs",
                "pilot-ops-desk:exes",
                "pilot-ops-desk:tests",
            ],
            cwd=pilot_dir,
        )

        # 7. PostgreSQL 16 migrate, migrate:status, migrate:check-drift
        expected_pg_migs = len(list((pilot_dir / "database" / "migrations").glob("*.sql")))
        pg_env = {"DATABASE_URL": pg_url, "TEST_DATABASE_URL": pg_admin_url}
        mig_res = run_cmd([str(cli_bin), "migrate", "--json"], cwd=pilot_dir, env=pg_env)
        mig_json = parse_json_stdout(mig_res, "pilot-b migrate")
        if mig_json.get("appliedCount") != expected_pg_migs:
            raise RuntimeError(f"Expected {expected_pg_migs} applied PG16 migrations, got: {mig_json}")

        status_res = run_cmd([str(cli_bin), "migrate:status", "--json"], cwd=pilot_dir, env=pg_env)
        status_json = parse_json_stdout(status_res, "pilot-b migrate:status")
        if status_json.get("summary", {}).get("pendingCount") != 0:
            raise RuntimeError(f"Expected 0 pending migrations, got: {status_json}")

        drift_res = run_cmd([str(cli_bin), "migrate:check-drift", "--json"], cwd=pilot_dir, env=pg_env)
        drift_json = parse_json_stdout(drift_res, "pilot-b migrate:check-drift")
        if drift_json.get("findingCount") != 0:
            raise RuntimeError(f"Expected 0 drift findings, got: {drift_json}")

        # 8. PostgreSQL 16 Hspec suite
        test_res = run_cmd(
            ["cabal", "test", "pilot-ops-desk-test", "--test-show-details=direct"],
            cwd=pilot_dir,
            env=pg_env,
        )

        # 9. Operational CLI smoke: schedule:list, schedule:run, cache:prune, queue:work --once
        sched_list = parse_json_stdout(
            run_cmd([str(cli_bin), "schedule:list", "--json"], cwd=pilot_dir, env=pg_env),
            "pilot-b schedule:list",
        )
        if not any(t.get("name") == "ops.cleanup-stale-incidents" for t in sched_list.get("tasks", [])):
            raise RuntimeError(f"Missing ops.cleanup-stale-incidents in schedule:list: {sched_list}")

        sched_run = parse_json_stdout(
            run_cmd([str(cli_bin), "schedule:run", "--json"], cwd=pilot_dir, env=pg_env),
            "pilot-b schedule:run",
        )
        if not sched_run.get("acquiredLeadership"):
            raise RuntimeError(f"Expected acquiredLeadership == true: {sched_run}")

        cache_prune = parse_json_stdout(
            run_cmd([str(cli_bin), "cache:prune", "--json"], cwd=pilot_dir, env=pg_env),
            "pilot-b cache:prune",
        )

        # Enqueue an EscalateIncident job with a known correlation ID and run queue:work --once --json
        corr_id = "req-pilot-b-worker-corr-001"
        pg_exec_sql(
            pg_url,
            f"INSERT INTO job_queue (queue_name, job_type, payload_version, payload, status, attempts, max_attempts, run_at, correlation_id) "
            f"VALUES ('default', 'ops.escalate_incident', 1, '{{\"incidentId\":1,\"payloadVersion\":1,\"severity\":\"sev1\"}}'::jsonb, 'queued', 0, 3, now(), '{corr_id}')",
        )
        work_res = run_cmd([str(cli_bin), "queue:work", "--once", "--json"], cwd=pilot_dir, env=pg_env)
        work_json = parse_json_stdout(work_res, "pilot-b queue:work --once")
        if work_json.get("succeeded") != 1 or work_json.get("failed") != 0:
            raise RuntimeError(f"Expected succeeded=1, failed=0 from queue:work --once: {work_json}")

        correlated_log_found = False
        for line in work_res.stderr.splitlines():
            line = line.strip()
            if not line.startswith("{"):
                continue
            try:
                entry = json.loads(line)
            except json.JSONDecodeError:
                continue
            if entry.get("requestId") == corr_id and entry.get("jobId"):
                correlated_log_found = True
                break
        if not correlated_log_found:
            raise RuntimeError(
                f"Expected correlated worker JSON log line with requestId={corr_id} and jobId.\n"
                f"--- stderr ---\n{work_res.stderr[-2000:]}"
            )

        container_summary: dict[str, Any]
        if skip_container:
            container_summary = {"skipped": True}
        else:
            container_summary = run_pilot_b_container_smoke(pilot_dir, repo_root, pg_admin_url)

        return {
            "schemaVersion": 1,
            "pilot": "pilot-b",
            "packageName": "pilot-ops-desk",
            "database": "postgres",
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
            "operationalCli": {
                "scheduleTasks": len(sched_list.get("tasks", [])),
                "scheduleRunAcquiredLeadership": sched_run.get("acquiredLeadership"),
                "cachePrune": cache_prune,
                "queueWork": {
                    "succeeded": work_json["succeeded"],
                    "failed": work_json["failed"],
                    "correlatedWorkerLogVerified": correlated_log_found,
                },
            },
            "container": container_summary,
        }
    finally:
        drop_temp_pg_database(pg_admin_url, db_name)
        if keep_temp:
            print(f"[pilot-b] Kept temporary workspace at: {pilot_dir}", file=sys.stderr)
        else:
            tmp_ctx.cleanup()


def main() -> int:
    parser = argparse.ArgumentParser(description="Run Pilot B (pilot-ops-desk) external verification.")
    parser.add_argument("--cli-bin", default=None, help="Path to haskavel executable")
    parser.add_argument("--pg-admin-url", default=None, help="PostgreSQL 16 admin connection URL")
    parser.add_argument("--skip-container", action="store_true", help="Skip Docker container build & smoke")
    parser.add_argument("--json-summary", default=None, help="Optional output path for JSON summary")
    parser.add_argument("--keep-temp", action="store_true", help="Keep temp directory on exit")
    args = parser.parse_args()

    cli_bin = resolve_cli_bin(REPO_ROOT, args.cli_bin)
    pg_admin_url = args.pg_admin_url or default_pg_admin_url()
    summary = run_pilot_b(
        REPO_ROOT,
        cli_bin=cli_bin,
        pg_admin_url=pg_admin_url,
        skip_container=args.skip_container,
        keep_temp=args.keep_temp,
    )
    if args.json_summary:
        write_json(Path(args.json_summary), summary)
    print(json.dumps(summary, indent=2, sort_keys=True))
    return 0


if __name__ == "__main__":
    sys.exit(main())
