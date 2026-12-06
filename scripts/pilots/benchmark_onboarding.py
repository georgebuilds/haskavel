#!/usr/bin/env python3
"""Clean-room 30-minute authenticated CRUD onboarding benchmark (OB-TIME)."""

from __future__ import annotations

import argparse
import json
import os
import secrets
import signal
import subprocess
import sys
import tempfile
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any

from common import (
    REPO_ROOT,
    build_env,
    install_and_build_frontend,
    machine_summary,
    parse_json_stdout,
    pick_free_port,
    resolve_cli_bin,
    run_cmd,
    run_fourmolu_check,
    scan_no_starter_references,
    write_file,
    write_json,
    write_pilot_cabal_local,
)


NOTE_MIGRATION_PG = """\
CREATE TABLE note_record (
  id BIGSERIAL PRIMARY KEY,
  author_id BIGINT NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  title TEXT NOT NULL,
  body TEXT NOT NULL,
  created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
  updated_at TIMESTAMPTZ NOT NULL DEFAULT now()
);
"""

NOTE_MIGRATION_SQLITE = """\
CREATE TABLE note_record (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  author_id INTEGER NOT NULL REFERENCES account_record(id) ON DELETE RESTRICT,
  title TEXT NOT NULL,
  body TEXT NOT NULL,
  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))
);
"""

MODELS_NOTE_HS = """\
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

module Models.Note (
  NoteRecord (..),
  NoteRecordId,
  EntityField (..),
  Key (..),
  entityDefs,
  listNotesTx,
  insertNoteTx,
  deleteNoteTx,
) where

import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Database.Persist (
  Entity (..),
  EntityDef,
  SelectOpt (Desc),
  delete,
  entityDef,
  get,
  insert,
  selectList,
 )
import Database.Persist.Sql (EntityField, Key, toSqlKey)
import Database.Persist.TH (mkPersistWith, persistLowerCase, share, sqlSettings)
import Haskavel.Data (TxM, runSql)
import Models.Accounts (AccountRecord, AccountRecordId)

share
  [mkPersistWith sqlSettings [entityDef (Proxy :: Proxy AccountRecord)]]
  [persistLowerCase|
NoteRecord sql=note_record
  authorId AccountRecordId sql=author_id OnDeleteRestrict
  title Text
  body Text
  createdAt UTCTime sql=created_at default=now()
  updatedAt UTCTime sql=updated_at default=now()
  deriving Eq Show
|]

entityDefs :: [EntityDef]
entityDefs = [entityDef (Proxy :: Proxy NoteRecord)]

listNotesTx :: TxM [Entity NoteRecord]
listNotesTx = runSql (selectList [] [Desc NoteRecordCreatedAt, Desc NoteRecordId])

insertNoteTx :: Int64 -> Text -> Text -> UTCTime -> TxM (Entity NoteRecord)
insertNoteTx authorId title body now = do
  let rec =
        NoteRecord
          { noteRecordAuthorId = toSqlKey authorId
          , noteRecordTitle = title
          , noteRecordBody = body
          , noteRecordCreatedAt = now
          , noteRecordUpdatedAt = now
          }
  k <- runSql (insert rec)
  pure (Entity k rec)

deleteNoteTx :: Int64 -> Int64 -> TxM Bool
deleteNoteTx rawId expectedAuthorId = do
  let k :: NoteRecordId
      k = toSqlKey rawId
  mRec <- runSql (get k)
  case mRec of
    Just rec | noteRecordAuthorId rec == toSqlKey expectedAuthorId -> do
      runSql (delete k)
      pure True
    _ -> pure False
"""

REQUESTS_STORE_NOTE_HS = """\
{-# LANGUAGE DerivingVia #-}

module Http.Requests.StoreNote (
  NoteDto (..),
  NotesIndexProps (..),
  CreateNoteInput (..),
  noteExtraDecls,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Haskavel.Contract (
  HasContract (..),
  TsDecl,
  ViaContract (..),
  contractDeclsOf,
  int64DecimalContract,
  listContract,
  objectContract,
  reqField,
  rfc3339UtcContract,
  textContract,
 )

data NoteDto = NoteDto
  { id :: !Int64
  , title :: !Text
  , body :: !Text
  , createdAt :: !UTCTime
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NoteDto)

instance HasContract NoteDto where
  contract =
    objectContract "NoteDto" $
      NoteDto
        <$> reqField "id" (.id) int64DecimalContract
        <*> reqField "title" (.title) textContract
        <*> reqField "body" (.body) textContract
        <*> reqField "createdAt" (.createdAt) rfc3339UtcContract

newtype NotesIndexProps = NotesIndexProps
  { notes :: [NoteDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NotesIndexProps)

instance HasContract NotesIndexProps where
  contract =
    objectContract "NotesIndexProps" $
      NotesIndexProps
        <$> reqField "notes" (.notes) (listContract contract)

data CreateNoteInput = CreateNoteInput
  { title :: !Text
  , body :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract CreateNoteInput)

instance HasContract CreateNoteInput where
  contract =
    objectContract "CreateNoteInput" $
      CreateNoteInput
        <$> reqField "title" (.title) textContract
        <*> reqField "body" (.body) textContract

noteExtraDecls :: [TsDecl]
noteExtraDecls =
  concat
    [ contractDeclsOf (Proxy @NoteDto)
    , contractDeclsOf (Proxy @NotesIndexProps)
    , contractDeclsOf (Proxy @CreateNoteInput)
    ]
"""

CONTROLLERS_NOTES_HS = """\
module Http.Controllers.Notes (
  index,
  store,
  destroy,
) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Database.Persist (Entity (..))
import Database.Persist.Sql (fromSqlKey)
import Haskavel.Auth (Principal (..))
import Haskavel.Core.App (
  AppEnv (..),
  AppHttpError (..),
  WebM,
  askAppEnv,
  currentPrincipal,
  flashSuccess,
  liftApp,
 )
import Haskavel.Data (transaction)
import Haskavel.Inertia (BrowserAction, Page, page, redirectSeeOther)
import Haskavel.Services (Clock (..))
import Http.Requests.StoreNote (CreateNoteInput (..), NoteDto (..), NotesIndexProps (..))
import Models.Note (NoteRecord (..), deleteNoteTx, insertNoteTx, listNotesTx)
import Routes.Web (NotesWebRoutes (..), WebRoutes (..), webLinks)

index :: WebM (Page "Notes/Index" NotesIndexProps)
index = do
  rowsRes <- liftApp (transaction (Right @() <$> listNotesTx))
  let rows = either (\\() -> []) id rowsRes
      dtos =
        map
          ( \\(Entity k r) ->
              NoteDto
                { id = fromSqlKey k
                , title = noteRecordTitle r
                , body = noteRecordBody r
                , createdAt = noteRecordCreatedAt r
                }
          )
          rows
  pure (page (NotesIndexProps dtos))

store :: CreateNoteInput -> WebM BrowserAction
store inp = do
  env <- askAppEnv
  mPrincipal <- currentPrincipal
  authorId <- case mPrincipal >>= (.principalAccountId) of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just aid -> pure aid
  let title = T.strip inp.title
      body = T.strip inp.body
  if T.null title || T.null body
    then
      liftIO $
        throwIO
          ( ValidationError
              ( Map.fromList
                  [ ("title", "Note title is required.")
                  , ("body", "Note body is required.")
                  ]
              )
          )
    else do
      now <- liftIO env.clock.nowUtc
      _ <- liftApp (transaction (Right @() <$> insertNoteTx authorId title body now))
      flashSuccess "Note saved."
      redirectSeeOther webLinks.notes.index

destroy :: Int64 -> WebM BrowserAction
destroy noteId = do
  mPrincipal <- currentPrincipal
  authorId <- case mPrincipal >>= (.principalAccountId) of
    Nothing -> liftIO (throwIO (UnauthorizedError "Authentication required."))
    Just aid -> pure aid
  delRes <- liftApp (transaction (Right @() <$> deleteNoteTx noteId authorId))
  case delRes of
    Right True -> do
      flashSuccess "Note deleted."
      redirectSeeOther webLinks.notes.index
    _ -> liftIO (throwIO (ForbiddenError "Only the note author may delete this note."))
"""

VUE_NOTES_INDEX = """\
<script setup lang="ts">
import { Head, useForm } from "@inertiajs/vue3";
import type { CreateNoteInput, NotesIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<NotesIndexProps>();
const form = useForm({
  title: "",
  body: "",
});

function buildPayload(): CreateNoteInput {
  return { title: form.title, body: form.body };
}

function submit() {
  form.transform(() => buildPayload()).post(routes.notes.store().url);
}
</script>

<template>
  <Head title="Notes" />
  <section>
    <h1>Notes ({{ props.notes.length }})</h1>
    <form @submit.prevent="submit">
      <input v-model="form.title" name="title" />
      <textarea v-model="form.body" name="body" />
      <button type="submit">Add Note</button>
    </form>
    <ul>
      <li v-for="n in props.notes" :key="n.id">{{ n.title }}</li>
    </ul>
  </section>
</template>
"""

TEST_NOTES_CRUD_SPEC_HS = """\
module Feature.NotesCrudSpec (spec) where

import Application (buildWaiApplication, starterAppMounts, starterPrincipalLoader)
import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Database.Persist (insert)
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.Services (Clock (..))
import Haskavel.Test (
  TestDbEnv (..),
  actingAsPrincipal,
  defaultSqliteTestConfig,
  withCsrfHeader,
  withInertiaHeaders,
  withSqliteTestDb,
 )
import Models.Accounts (AccountRecord (..), accountRecordToPrincipal)
import Network.HTTP.Types (
  Header,
  hContentType,
  hCookie,
  methodDelete,
  methodGet,
  methodPost,
  status200,
  status303,
  status401,
  status403,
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
spec = describe "Onboarding Authenticated CRUD (Notes)" $ do
  it "enforces authentication, creates, lists, and authorizes deletion of notes" $ do
    cfg <- defaultSqliteTestConfig
    withSqliteTestDb cfg $ \\tenv -> do
      let env = tenv.appEnv {principalLoader = starterPrincipalLoader tenv.appEnv.dbPool}
      app <- buildWaiApplication env [] starterAppMounts

      guestResp <- sendReq app methodGet "/notes" (withInertiaHeaders Nothing []) ""
      simpleStatus guestResp `shouldBe` status401

      now <- tenv.appEnv.clock.nowUtc
      let mkUser email name =
            AccountRecord
              { accountRecordEmail = email
              , accountRecordDisplayName = name
              , accountRecordRoleTag = "author"
              , accountRecordPasswordHash = ""
              , accountRecordEmailVerifiedAt = Just now
              , accountRecordUpdatedAt = now
              , accountRecordCreatedAt = now
              }
      k1Res <- runAppM tenv.appEnv (transaction (Right @() <$> runSql (insert (mkUser "a@ob.test" "Alice"))))
      k2Res <- runAppM tenv.appEnv (transaction (Right @() <$> runSql (insert (mkUser "b@ob.test" "Bob"))))
      k1 <- either (\\_ -> fail "insert Alice failed") pure k1Res
      k2 <- either (\\_ -> fail "insert Bob failed") pure k2Res

      (_env1, c1, csrf1Txt) <- actingAsPrincipal (accountRecordToPrincipal k1 (mkUser "a@ob.test" "Alice") Nothing) tenv.appEnv
      (_env2, c2, csrf2Txt) <- actingAsPrincipal (accountRecordToPrincipal k2 (mkUser "b@ob.test" "Bob") Nothing) tenv.appEnv
      let csrf1 = TE.encodeUtf8 csrf1Txt
          csrf2 = TE.encodeUtf8 csrf2Txt

      createResp <-
        sendReq
          app
          methodPost
          "/notes"
          ([(hCookie, c1), (hContentType, "application/json")] <> withCsrfHeader csrf1 (withInertiaHeaders Nothing []))
          (encode (object ["title" .= ("First Note" :: Text), "body" .= ("Shipped in minutes" :: Text)]))
      simpleStatus createResp `shouldBe` status303

      idxResp <- sendReq app methodGet "/notes" ([(hCookie, c1)] <> withInertiaHeaders Nothing []) ""
      simpleStatus idxResp `shouldBe` status200
      TE.decodeUtf8Lenient (LBS.toStrict (simpleBody idxResp)) `shouldSatisfy` T.isInfixOf "First Note"

      bobDel <-
        sendReq
          app
          methodDelete
          "/notes/1"
          ([(hCookie, c2)] <> withCsrfHeader csrf2 (withInertiaHeaders Nothing []))
          ""
      simpleStatus bobDel `shouldBe` status403

      aliceDel <-
        sendReq
          app
          methodDelete
          "/notes/1"
          ([(hCookie, c1)] <> withCsrfHeader csrf1 (withInertiaHeaders Nothing []))
          ""
      simpleStatus aliceDel `shouldBe` status303
"""


def wire_notes_crud(app_dir: Path) -> None:
    generated_notes = sorted((app_dir / "database" / "migrations").glob("*_create_notes.sql"))
    if len(generated_notes) != 1:
        raise RuntimeError(f"Expected 1 generated *_create_notes.sql migration, found: {generated_notes}")
    note_mig_name = generated_notes[0].name
    write_file(app_dir / "database" / "migrations" / note_mig_name, NOTE_MIGRATION_PG)
    write_file(app_dir / "database" / "migrations" / "sqlite" / note_mig_name, NOTE_MIGRATION_SQLITE)
    write_file(app_dir / "app" / "Models" / "Note.hs", MODELS_NOTE_HS)
    write_file(app_dir / "app" / "Http" / "Requests" / "StoreNote.hs", REQUESTS_STORE_NOTE_HS)
    write_file(app_dir / "app" / "Http" / "Controllers" / "Notes.hs", CONTROLLERS_NOTES_HS)
    write_file(app_dir / "resources" / "js" / "pages" / "Notes" / "Index.vue", VUE_NOTES_INDEX)

    write_file(
        app_dir / "app" / "Routes" / "Web.hs",
        """\
module Routes.Web (
  WebRoutes (..),
  NotesWebRoutes (..),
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
import Http.Requests.StoreNote (CreateNoteInput, NotesIndexProps)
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
  { notes :: mode :- "notes" :> NamedRoutes NotesWebRoutes
  , posts :: mode :- "posts" :> NamedRoutes PostsWebRoutes
  , htmlPosts :: mode :- "html" :> "posts" :> NamedRoutes HtmlPostsWebRoutes
  }
  deriving stock (Generic)

data NotesWebRoutes mode = NotesWebRoutes
  { index :: mode :- Access 'AuthenticatedAccess :> InertiaGet "Notes/Index" NotesIndexProps
  , store :: mode :- Access 'AuthenticatedAccess :> BrowserPost CreateNoteInput
  , destroy :: mode :- Access 'AuthenticatedAccess :> Capture "note" Int64 :> BrowserDelete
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

    app_hs = app_dir / "app" / "Application.hs"
    txt = app_hs.read_text(encoding="utf-8")
    txt = txt.replace(
        "import Http.Controllers.Posts qualified as PostsController\n",
        "import Http.Controllers.Notes qualified as NotesController\n"
        "import Http.Controllers.Posts qualified as PostsController\n",
        1,
    )
    txt = txt.replace(
        "import Models.Publishing qualified as Publishing\n",
        "import Models.Note qualified as NoteModel\n"
        "import Models.Publishing qualified as Publishing\n",
        1,
    )
    txt = txt.replace(
        "  PostsWebRoutes (..),\n",
        "  NotesWebRoutes (..),\n"
        "  PostsWebRoutes (..),\n",
        1,
    )
    txt = txt.replace(
        "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs",
        "allStarterEntityDefs =\n  Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs <> NoteModel.entityDefs",
        1,
    )
    txt = txt.replace(
        "  WebRoutes\n    { posts =",
        "  WebRoutes\n"
        "    { notes =\n"
        "        NotesWebRoutes\n"
        "          { index = NotesController.index\n"
        "          , store = NotesController.store\n"
        "          , destroy = NotesController.destroy\n"
        "          }\n"
        "    , posts =",
        1,
    )
    app_hs.write_text(txt, encoding="utf-8")

    cli_main = app_dir / "cmd" / "CliMain.hs"
    ct = cli_main.read_text(encoding="utf-8")
    ct = ct.replace(
        "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)\n",
        "import Http.Requests.StoreNote (noteExtraDecls)\n"
        "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)\n",
        1,
    )
    ct = ct.replace(
        ", cgExtraDecls = starterExtraDecls",
        ", cgExtraDecls = starterExtraDecls <> noteExtraDecls",
        1,
    )
    cli_main.write_text(ct, encoding="utf-8")

    cabal_path = app_dir / "onboarding-notes.cabal"
    cb = cabal_path.read_text(encoding="utf-8")
    cb = cb.replace("    Http.Controllers.Posts\n", "    Http.Controllers.Notes\n    Http.Controllers.Posts\n", 1)
    cb = cb.replace("    Http.Requests.StorePost\n", "    Http.Requests.StoreNote\n    Http.Requests.StorePost\n", 1)
    cb = cb.replace("    Models.Accounts\n", "    Models.Accounts\n    Models.Note\n", 1)
    cb = cb.replace(
        "  other-modules:\n    Feature.SmokeSpec\n",
        "  other-modules:\n    Feature.NotesCrudSpec\n    Feature.SmokeSpec\n",
        1,
    )
    cb = cb.replace(
        "    , wai-extra       >= 3.1  && < 3.2\n",
        "    , aeson           >= 2.2  && < 2.4\n"
        "    , bytestring      >= 0.11 && < 0.13\n"
        "    , persistent      >= 2.14 && < 2.19\n"
        "    , wai-extra       >= 3.1  && < 3.2\n",
        1,
    )
    cabal_path.write_text(cb, encoding="utf-8")

    write_file(app_dir / "test" / "Feature" / "NotesCrudSpec.hs", TEST_NOTES_CRUD_SPEC_HS)
    write_file(
        app_dir / "test" / "Main.hs",
        """\
module Main (main) where

import Feature.NotesCrudSpec qualified as NotesCrudSpec
import Feature.SmokeSpec qualified as SmokeSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
  SmokeSpec.spec
  NotesCrudSpec.spec
""",
    )


def http_status(url: str, timeout: float = 2.0) -> int:
    try:
        with urllib.request.urlopen(url, timeout=timeout) as resp:
            return resp.status
    except urllib.error.HTTPError as err:
        return err.code


def run_benchmark(repo_root: Path, *, cli_bin: Path) -> dict[str, Any]:
    phases: list[dict[str, Any]] = []
    friction_log: list[dict[str, Any]] = [
        {
            "id": "FR-01",
            "phase": "OB-03",
            "summary": "make:* generators emit registration snippets rather than automatically mutating .cabal, Routes.Web, and Application.hs.",
            "timeImpactSeconds": 15,
            "disposition": "Logged for Stage 5 (explicit wiring preserves compile-time clarity; optional interactive codemod tracked for Stage 5).",
        },
        {
            "id": "FR-02",
            "phase": "OB-03",
            "summary": "SQLite companion migration files under database/migrations/sqlite/ must be created alongside database/migrations/ for new tables.",
            "timeImpactSeconds": 10,
            "disposition": "Logged for Stage 5 (documented in guide/database-backends.md; optional --sqlite flag for make:model tracked for Stage 5).",
        },
    ]

    saved_db_env = {k: os.environ.pop(k, None) for k in ("DATABASE_URL", "DB_CONNECTION", "TEST_DATABASE_URL")}
    try:
        return _run_benchmark_inner(repo_root, cli_bin=cli_bin, phases=phases, friction_log=friction_log)
    finally:
        for k, v in saved_db_env.items():
            if v is not None:
                os.environ[k] = v


def _run_benchmark_inner(
    repo_root: Path,
    *,
    cli_bin: Path,
    phases: list[dict[str, Any]],
    friction_log: list[dict[str, Any]],
) -> dict[str, Any]:
    with tempfile.TemporaryDirectory(prefix="haskavel-ob-time-") as tmp_raw:
        tmp_dir = Path(tmp_raw)
        app_dir = tmp_dir / "onboarding-notes"

        # OB-01: Scaffold with haskavel new (SQLite default)
        t1 = time.monotonic()
        new_res = run_cmd(
            [str(cli_bin), "new", str(app_dir), "--db", "sqlite", "--framework-path", str(repo_root), "--json"],
            cwd=tmp_dir,
        )
        parse_json_stdout(new_res, "OB-01 haskavel new")
        write_pilot_cabal_local(app_dir, "onboarding-notes")
        phases.append({"id": "OB-01", "name": "scaffold", "elapsedSeconds": round(time.monotonic() - t1, 2)})

        # OB-02: Apply initial migrations and check drift
        t2 = time.monotonic()
        mig_res = run_cmd([str(cli_bin), "migrate", "--json"], cwd=app_dir)
        parse_json_stdout(mig_res, "OB-02 migrate")
        drift_res = run_cmd([str(cli_bin), "migrate:check-drift", "--json"], cwd=app_dir)
        drift_json = parse_json_stdout(drift_res, "OB-02 migrate:check-drift")
        if drift_json.get("findingCount") != 0:
            raise RuntimeError(f"OB-02 unexpected drift: {drift_json}")
        phases.append({"id": "OB-02", "name": "migrate-and-drift", "elapsedSeconds": round(time.monotonic() - t2, 2)})

        # OB-03: Generate and wire authenticated CRUD resource (Notes)
        t3 = time.monotonic()
        parse_json_stdout(run_cmd([str(cli_bin), "make:model", "Note", "--migration", "--json"], cwd=app_dir), "OB-03 make:model")
        parse_json_stdout(run_cmd([str(cli_bin), "make:controller", "Notes", "--resource", "--json"], cwd=app_dir), "OB-03 make:controller")
        parse_json_stdout(run_cmd([str(cli_bin), "make:request", "StoreNote", "--json"], cwd=app_dir), "OB-03 make:request")
        wire_notes_crud(app_dir)
        scan_no_starter_references(app_dir)
        hs_files = [
            str(p.relative_to(app_dir))
            for sub in ("app", "cmd", "test", "database/seeders")
            if (app_dir / sub).is_dir()
            for p in sorted((app_dir / sub).rglob("*.hs"))
            if not p.name.endswith(".draft.hs")
        ]
        run_cmd(["fourmolu", "--mode", "inplace", *hs_files], cwd=app_dir)
        run_cmd(["fourmolu", "--mode", "inplace", *hs_files], cwd=app_dir)
        run_fourmolu_check(app_dir)
        # Apply new 0010 migration
        run_cmd([str(cli_bin), "migrate", "--json"], cwd=app_dir)
        phases.append({"id": "OB-03", "name": "generate-and-wire-auth-crud", "elapsedSeconds": round(time.monotonic() - t3, 2)})

        # OB-04: Generate contracts, npm install, vue-tsc, vite build
        t4 = time.monotonic()
        run_cmd(["cabal", "build", "exe:onboarding-notes-cli"], cwd=app_dir)
        run_cmd([str(cli_bin), "contract:generate", "--json"], cwd=app_dir)
        cg_check = parse_json_stdout(
            run_cmd([str(cli_bin), "contract:generate", "--check", "--json"], cwd=app_dir),
            "OB-04 contract:generate --check",
        )
        if cg_check.get("upToDate") is not True:
            raise RuntimeError(f"OB-04 contracts not up to date: {cg_check}")
        install_and_build_frontend(app_dir, repo_root)
        phases.append({"id": "OB-04", "name": "contracts-and-frontend-build", "elapsedSeconds": round(time.monotonic() - t4, 2)})

        # OB-05: Full -Werror build, Hspec auth+CRUD test, and live HTTP smoke
        t5 = time.monotonic()
        run_cmd(
            [
                "cabal",
                "build",
                "onboarding-notes:libs",
                "onboarding-notes:exes",
                "onboarding-notes:tests",
            ],
            cwd=app_dir,
        )
        run_cmd(["cabal", "test", "onboarding-notes-test", "--test-show-details=direct"], cwd=app_dir)
        drift2 = parse_json_stdout(run_cmd([str(cli_bin), "migrate:check-drift", "--json"], cwd=app_dir), "OB-05 drift")
        if drift2.get("findingCount") != 0:
            raise RuntimeError(f"OB-05 unexpected drift: {drift2}")

        app_bin = run_cmd(["cabal", "list-bin", "-v0", "exe:onboarding-notes"], cwd=app_dir).stdout.strip().splitlines()[-1]
        port = pick_free_port(18800, 28500)
        srv_env = build_env(
            {
                "APP_ENV": "development",
                "PORT": str(port),
                "APP_BASE_URL": f"http://127.0.0.1:{port}",
                "DB_CONNECTION": "sqlite",
                "DB_DATABASE": str(app_dir / "database" / "database.sqlite"),
                "SESSION_SECRET": secrets.token_hex(32),
                "VITE_DEV_SERVER_URL": "",
                "VITE_MANIFEST_PATH": str(app_dir / "public" / "build" / "manifest.json"),
                "VITE_BUILD_DIR": str(app_dir / "public" / "build"),
            }
        )
        proc = subprocess.Popen(
            [app_bin],
            cwd=str(app_dir),
            env=srv_env,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        try:
            ready = False
            for _ in range(40):
                try:
                    if http_status(f"http://127.0.0.1:{port}/readyz", timeout=0.5) == 200:
                        ready = True
                        break
                except Exception:
                    pass
                time.sleep(0.15)
            if not ready:
                raise RuntimeError("OB-05 live onboarding app failed to become ready")
            if http_status(f"http://127.0.0.1:{port}/healthz") != 200:
                raise RuntimeError("OB-05 /healthz did not return 200")
            if http_status(f"http://127.0.0.1:{port}/notes") != 401:
                raise RuntimeError("OB-05 unauthenticated /notes did not return 401")
        finally:
            proc.send_signal(signal.SIGTERM)
            try:
                proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait()

        phases.append({"id": "OB-05", "name": "build-test-and-http-smoke", "elapsedSeconds": round(time.monotonic() - t5, 2)})

    total = round(sum(p["elapsedSeconds"] for p in phases), 2)
    return {
        "schemaVersion": 1,
        "benchmark": "OB-TIME",
        "targetMaxSeconds": 1800,
        "referenceMachine": machine_summary(),
        "storeMode": "warm-cabal-store",
        "phases": phases,
        "totalElapsedSeconds": total,
        "passed": total < 1800,
        "frictionLog": friction_log,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description="Run OB-TIME 30-minute authenticated CRUD onboarding benchmark.")
    parser.add_argument("--cli-bin", default=None, help="Path to haskavel executable")
    parser.add_argument("--json-summary", default=None, help="Optional output path for JSON summary")
    args = parser.parse_args()

    cli_bin = resolve_cli_bin(REPO_ROOT, args.cli_bin)
    report = run_benchmark(REPO_ROOT, cli_bin=cli_bin)
    if args.json_summary:
        write_json(Path(args.json_summary), report)
    print(json.dumps(report, indent=2, sort_keys=True))
    return 0 if report["passed"] else 1


if __name__ == "__main__":
    sys.exit(main())
