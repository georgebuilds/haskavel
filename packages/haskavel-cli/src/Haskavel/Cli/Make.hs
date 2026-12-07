module Haskavel.Cli.Make (
  MakeControllerOptions (..),
  MakeRequestOptions (..),
  MakeModelOptions (..),
  MakeJobOptions (..),
  RegistrationSnippet (..),
  MakeResult (..),
  isValidHaskellTypeName,
  toSnakeCase,
  toSnakePlural,
  toKebabCase,
  parseMakeControllerOptions,
  parseMakeRequestOptions,
  parseMakeModelOptions,
  parseMakeJobOptions,
  runMakeController,
  runMakeRequest,
  runMakeModel,
  runMakeJob,
  renderControllerSource,
  renderRequestSource,
  renderModelSource,
  renderModelDraftSource,
  renderMigrationSqlSource,
  renderJobSource,
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, toLower)
import Data.Foldable (for_)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Cli.Migrate (findMigrationWithSlug, nextMigrationFilename)
import Haskavel.Cli.Project (ProjectContext (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, normalise, takeDirectory, takeFileName, (</>))
import System.IO (hFlush, stderr, stdout)

data MakeControllerOptions = MakeControllerOptions
  { mcName :: !Text
  , mcResource :: !Bool
  , mcHtml :: !Bool
  , mcForce :: !Bool
  , mcJson :: !Bool
  }
  deriving stock (Eq, Show)

data MakeRequestOptions = MakeRequestOptions
  { mrName :: !Text
  , mrForce :: !Bool
  , mrJson :: !Bool
  }
  deriving stock (Eq, Show)

data MakeModelOptions = MakeModelOptions
  { mmName :: !Text
  , mmGroup :: !(Maybe Text)
  , mmMigration :: !Bool
  , mmTimestamp :: !Bool
  , mmForce :: !Bool
  , mmJson :: !Bool
  }
  deriving stock (Eq, Show)

data MakeJobOptions = MakeJobOptions
  { mjName :: !Text
  , mjForce :: !Bool
  , mjJson :: !Bool
  }
  deriving stock (Eq, Show)

data RegistrationSnippet = RegistrationSnippet
  { snippetFile :: !Text
  , snippetContent :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON RegistrationSnippet where
  toJSON snip =
    object
      [ "file" .= snip.snippetFile
      , "snippet" .= snip.snippetContent
      ]

data MakeResult = MakeResult
  { makeCommandName :: !Text
  , makeCreatedFiles :: ![Text]
  , makeNonDestructiveDraft :: !Bool
  , makeSnippets :: ![RegistrationSnippet]
  }
  deriving stock (Eq, Show)

instance ToJSON MakeResult where
  toJSON res =
    object
      [ "command" .= res.makeCommandName
      , "createdFiles" .= res.makeCreatedFiles
      , "nonDestructiveDraft" .= res.makeNonDestructiveDraft
      , "registrationSnippets" .= res.makeSnippets
      , "schemaVersion" .= schemaVersion
      ]

reservedIdentifiers :: Set Text
reservedIdentifiers =
  Set.fromList
    [ "case"
    , "class"
    , "data"
    , "default"
    , "deriving"
    , "do"
    , "else"
    , "foreign"
    , "if"
    , "import"
    , "in"
    , "infix"
    , "infixl"
    , "infixr"
    , "instance"
    , "let"
    , "module"
    , "newtype"
    , "of"
    , "then"
    , "type"
    , "where"
    , "True"
    , "False"
    , "Nothing"
    , "Just"
    , "Left"
    , "Right"
    , "LT"
    , "EQ"
    , "GT"
    ]

-- | Validates a single PascalCase Haskell type/module segment: ^[A-Z][A-Za-z0-9_']*$
isValidHaskellTypeName :: Text -> Bool
isValidHaskellTypeName raw =
  case T.uncons raw of
    Nothing -> False
    Just (firstChar, rest) ->
      isAsciiUpper firstChar
        && T.all isAllowedRest rest
        && not (Set.member raw reservedIdentifiers)
  where
    isAllowedRest c = isAlphaNum c || c == '_' || c == '\''

toSnakeCase :: Text -> Text
toSnakeCase raw =
  T.pack (go True (T.unpack raw))
  where
    go _ [] = []
    go isFirst (c : cs)
      | isAsciiUpper c =
          if isFirst
            then toLower c : go False cs
            else '_' : toLower c : go False cs
      | isAsciiLower c || (c >= '0' && c <= '9') =
          c : go False cs
      | otherwise =
          if isFirst then go True cs else '_' : go True cs

toSnakePlural :: Text -> Text
toSnakePlural raw =
  let base = toSnakeCase raw
   in if T.null base
        then base
        else
          if endsWithConsonantY base
            then T.dropEnd 1 base <> "ies"
            else
              if any (`T.isSuffixOf` base) ["s", "x", "z", "ch", "sh"]
                then base <> "es"
                else base <> "s"
  where
    endsWithConsonantY t =
      T.length t >= 2
        && T.last t == 'y'
        && let prev = T.last (T.init t)
            in prev `notElem` ("aeiou" :: String)

toKebabCase :: Text -> Text
toKebabCase = T.replace "_" "-" . toSnakeCase

-- ---------------------------------------------------------------------------
-- Option parsers

parseMakeControllerOptions :: [Text] -> Either Text MakeControllerOptions
parseMakeControllerOptions = go Nothing False False False False
  where
    go mName res html force asJson [] =
      case mName of
        Nothing -> Left "Usage: haskavel make:controller <Name> [--resource] [--html] [--force] [--json]"
        Just name -> Right (MakeControllerOptions name res html force asJson)
    go mName _ html force asJson ("--resource" : rest) =
      go mName True html force asJson rest
    go mName res _ force asJson ("--html" : rest) =
      go mName res True force asJson rest
    go mName res html _ asJson ("--force" : rest) =
      go mName res html True asJson rest
    go mName res html force _ ("--json" : rest) =
      go mName res html force True rest
    go mName res html force asJson (arg : rest)
      | "-" `T.isPrefixOf` arg = Left ("Unknown option for make:controller: " <> arg)
      | Nothing <- mName = go (Just arg) res html force asJson rest
      | otherwise = Left ("Unexpected extra argument for make:controller: " <> arg)

parseMakeRequestOptions :: [Text] -> Either Text MakeRequestOptions
parseMakeRequestOptions = go Nothing False False
  where
    go mName force asJson [] =
      case mName of
        Nothing -> Left "Usage: haskavel make:request <Name> [--force] [--json]"
        Just name -> Right (MakeRequestOptions name force asJson)
    go mName _ asJson ("--force" : rest) = go mName True asJson rest
    go mName force _ ("--json" : rest) = go mName force True rest
    go mName force asJson (arg : rest)
      | "-" `T.isPrefixOf` arg = Left ("Unknown option for make:request: " <> arg)
      | Nothing <- mName = go (Just arg) force asJson rest
      | otherwise = Left ("Unexpected extra argument for make:request: " <> arg)

parseMakeModelOptions :: [Text] -> Either Text MakeModelOptions
parseMakeModelOptions = go Nothing Nothing False False False False
  where
    go mName mGroup mig ts force asJson [] =
      case mName of
        Nothing ->
          Left
            "Usage: haskavel make:model <Name> [--group <Group>] [--migration] [--timestamp] [--force] [--json]"
        Just name -> Right (MakeModelOptions name mGroup mig ts force asJson)
    go mName _ mig ts force asJson ("--group" : g : rest) =
      go mName (Just g) mig ts force asJson rest
    go _ _ _ _ _ _ ["--group"] =
      Left "--group requires a PascalCase model group name"
    go mName mGroup _ ts force asJson ("--migration" : rest) =
      go mName mGroup True ts force asJson rest
    go mName mGroup mig _ force asJson ("--timestamp" : rest) =
      go mName mGroup mig True force asJson rest
    go mName mGroup mig ts _ asJson ("--force" : rest) =
      go mName mGroup mig ts True asJson rest
    go mName mGroup mig ts force _ ("--json" : rest) =
      go mName mGroup mig ts force True rest
    go mName mGroup mig ts force asJson (arg : rest)
      | Just g <- T.stripPrefix "--group=" arg =
          if T.null (T.strip g)
            then Left "--group requires a PascalCase model group name"
            else go mName (Just g) mig ts force asJson rest
      | "-" `T.isPrefixOf` arg = Left ("Unknown option for make:model: " <> arg)
      | Nothing <- mName = go (Just arg) mGroup mig ts force asJson rest
      | otherwise = Left ("Unexpected extra argument for make:model: " <> arg)

parseMakeJobOptions :: [Text] -> Either Text MakeJobOptions
parseMakeJobOptions = go Nothing False False
  where
    go mName force asJson [] =
      case mName of
        Nothing -> Left "Usage: haskavel make:job <Name> [--force] [--json]"
        Just name -> Right (MakeJobOptions name force asJson)
    go mName _ asJson ("--force" : rest) = go mName True asJson rest
    go mName force _ ("--json" : rest) = go mName force True rest
    go mName force asJson (arg : rest)
      | "-" `T.isPrefixOf` arg = Left ("Unknown option for make:job: " <> arg)
      | Nothing <- mName = go (Just arg) force asJson rest
      | otherwise = Left ("Unexpected extra argument for make:job: " <> arg)

-- ---------------------------------------------------------------------------
-- Execution

runMakeController :: ProjectContext -> MakeControllerOptions -> IO ExitCode
runMakeController ctx opts =
  if not (isValidHaskellTypeName opts.mcName)
    then reportInvalidIdentifier opts.mcJson opts.mcName "Controller name"
    else do
      let relPath = "app/Http/Controllers/" <> T.unpack opts.mcName <> ".hs"
          absPath = ctx.projRoot </> relPath
          cabalFileName = T.pack (takeFileName ctx.projCabalFile)
          modName = "Http.Controllers." <> opts.mcName
          kebab = toKebabCase opts.mcName
      guardNoOverwrite opts.mcForce opts.mcJson [(relPath, absPath)] $ do
        writeUtf8File absPath (renderControllerSource opts.mcName opts.mcResource opts.mcHtml)
        let snippets =
              [ RegistrationSnippet
                  { snippetFile = cabalFileName
                  , snippetContent = "    " <> modName
                  }
              , RegistrationSnippet
                  { snippetFile = "app/Routes/Web.hs"
                  , snippetContent =
                      "-- Add typed route field for /"
                        <> kebab
                        <> " in WebRoutes or ApiRoutes"
                  }
              , RegistrationSnippet
                  { snippetFile = "app/Application.hs"
                  , snippetContent =
                      "import " <> modName <> " qualified as " <> opts.mcName <> "Controller"
                  }
              ]
            result =
              MakeResult
                { makeCommandName = "make:controller"
                , makeCreatedFiles = [T.pack relPath]
                , makeNonDestructiveDraft = False
                , makeSnippets = snippets
                }
        emitMakeResult opts.mcJson result
        pure ExitSuccess

runMakeRequest :: ProjectContext -> MakeRequestOptions -> IO ExitCode
runMakeRequest ctx opts =
  if not (isValidHaskellTypeName opts.mrName)
    then reportInvalidIdentifier opts.mrJson opts.mrName "Request name"
    else do
      let relPath = "app/Http/Requests/" <> T.unpack opts.mrName <> ".hs"
          absPath = ctx.projRoot </> relPath
          cabalFileName = T.pack (takeFileName ctx.projCabalFile)
          modName = "Http.Requests." <> opts.mrName
      guardNoOverwrite opts.mrForce opts.mrJson [(relPath, absPath)] $ do
        writeUtf8File absPath (renderRequestSource opts.mrName)
        let snippets =
              [ RegistrationSnippet
                  { snippetFile = cabalFileName
                  , snippetContent = "    " <> modName
                  }
              , RegistrationSnippet
                  { snippetFile = "app/Routes/Web.hs"
                  , snippetContent =
                      "-- Use BrowserPost "
                        <> opts.mrName
                        <> "Input or ReqBody '[JSON] (ViaContract "
                        <> opts.mrName
                        <> "Input)"
                  }
              , RegistrationSnippet
                  { snippetFile = "CLI"
                  , snippetContent = "haskavel contract:generate"
                  }
              ]
            result =
              MakeResult
                { makeCommandName = "make:request"
                , makeCreatedFiles = [T.pack relPath]
                , makeNonDestructiveDraft = False
                , makeSnippets = snippets
                }
        emitMakeResult opts.mrJson result
        pure ExitSuccess

runMakeModel :: ProjectContext -> MakeModelOptions -> IO ExitCode
runMakeModel ctx opts =
  let groupName = maybe opts.mmName id opts.mmGroup
   in if not (isValidHaskellTypeName opts.mmName)
        then reportInvalidIdentifier opts.mmJson opts.mmName "Model name"
        else
          if not (isValidHaskellTypeName groupName)
            then reportInvalidIdentifier opts.mmJson groupName "Model group name"
            else do
              let groupRelPath = "app/Models/" <> T.unpack groupName <> ".hs"
                  groupAbsPath = ctx.projRoot </> groupRelPath
              groupExists <- doesFileExist groupAbsPath
              let (isDraft, modelRelPath) =
                    if groupExists && opts.mmGroup /= Nothing
                      then (True, "app/Models/" <> T.unpack groupName <> "." <> T.unpack opts.mmName <> ".draft.hs")
                      else (False, groupRelPath)
                  modelAbsPath = ctx.projRoot </> modelRelPath
                  tableName = toSnakePlural opts.mmName
                  migSlug = "create_" <> tableName
                  migrationsDir = ctx.projRoot </> "database" </> "migrations"
              migTarget <-
                if opts.mmMigration
                  then do
                    existingBySlug <- findMigrationWithSlug migrationsDir migSlug
                    case existingBySlug of
                      Just existingPath
                        | not opts.mmForce ->
                            pure (Left (normalise (makeRelative ctx.projRoot existingPath)))
                        | otherwise -> do
                            let relMig = normalise (makeRelative ctx.projRoot existingPath)
                                sqliteMigDir = migrationsDir </> "sqlite"
                            hasSqliteDir <- doesDirectoryExist sqliteMigDir
                            let mSqlitePair =
                                  if hasSqliteDir
                                    then
                                      let sqPath = sqliteMigDir </> takeFileName existingPath
                                       in Just (normalise (makeRelative ctx.projRoot sqPath), sqPath)
                                    else Nothing
                            pure (Right (Just ((relMig, existingPath), mSqlitePair)))
                      Nothing -> do
                        nextPath <- nextMigrationFilename migrationsDir migSlug opts.mmTimestamp
                        let relMig = normalise (makeRelative ctx.projRoot nextPath)
                            sqliteMigDir = migrationsDir </> "sqlite"
                        hasSqliteDir <- doesDirectoryExist sqliteMigDir
                        let mSqlitePair =
                              if hasSqliteDir
                                then
                                  let sqPath = sqliteMigDir </> takeFileName nextPath
                                   in Just (normalise (makeRelative ctx.projRoot sqPath), sqPath)
                                else Nothing
                        pure (Right (Just ((relMig, nextPath), mSqlitePair)))
                  else pure (Right Nothing)
              case migTarget of
                Left existingRel ->
                  reportTargetExists opts.mmJson (T.pack existingRel)
                Right mMigBundle -> do
                  let migTargets =
                        case mMigBundle of
                          Nothing -> []
                          Just (pgPair, mSqPair) -> pgPair : maybe [] pure mSqPair
                      targets = (modelRelPath, modelAbsPath) : migTargets
                  guardNoOverwrite opts.mmForce opts.mmJson targets $ do
                    if isDraft
                      then writeUtf8File modelAbsPath (renderModelDraftSource opts.mmName groupName tableName)
                      else writeUtf8File modelAbsPath (renderModelSource opts.mmName groupName tableName)
                    for_ mMigBundle $ \((_, migAbs), mSqPair) -> do
                      writeUtf8File migAbs (renderMigrationSqlSource tableName)
                      for_ mSqPair $ \(_, sqAbs) ->
                        writeUtf8File sqAbs (renderSqliteMigrationSqlSource tableName)
                    let cabalFileName = T.pack (takeFileName ctx.projCabalFile)
                        entityBlock = renderPersistentEntityBlock opts.mmName tableName
                        snippets =
                          if isDraft
                            then
                              [ RegistrationSnippet
                                  { snippetFile = T.pack groupRelPath
                                  , snippetContent = entityBlock
                                  }
                              , RegistrationSnippet
                                  { snippetFile = "CLI"
                                  , snippetContent = "haskavel migrate && haskavel migrate:check-drift"
                                  }
                              ]
                            else
                              [ RegistrationSnippet
                                  { snippetFile = cabalFileName
                                  , snippetContent = "    Models." <> groupName
                                  }
                              , RegistrationSnippet
                                  { snippetFile = "app/Application.hs"
                                  , snippetContent =
                                      "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> "
                                        <> groupName
                                        <> ".entityDefs"
                                  }
                              , RegistrationSnippet
                                  { snippetFile = "CLI"
                                  , snippetContent = "haskavel migrate && haskavel migrate:check-drift"
                                  }
                              ]
                        created = T.pack modelRelPath : map (T.pack . fst) migTargets
                        result =
                          MakeResult
                            { makeCommandName = "make:model"
                            , makeCreatedFiles = created
                            , makeNonDestructiveDraft = isDraft
                            , makeSnippets = snippets
                            }
                    emitMakeResult opts.mmJson result
                    pure ExitSuccess

runMakeJob :: ProjectContext -> MakeJobOptions -> IO ExitCode
runMakeJob ctx opts =
  if not (isValidHaskellTypeName opts.mjName)
    then reportInvalidIdentifier opts.mjJson opts.mjName "Job name"
    else do
      let relPath = "app/Jobs/" <> T.unpack opts.mjName <> ".hs"
          absPath = ctx.projRoot </> relPath
          cabalFileName = T.pack (takeFileName ctx.projCabalFile)
          modName = "Jobs." <> opts.mjName
      guardNoOverwrite opts.mjForce opts.mjJson [(relPath, absPath)] $ do
        writeUtf8File absPath (renderJobSource opts.mjName)
        let snippets =
              [ RegistrationSnippet
                  { snippetFile = cabalFileName
                  , snippetContent = "    " <> modName
                  }
              , RegistrationSnippet
                  { snippetFile = "app/Application.hs"
                  , snippetContent =
                      "registerJob " <> modName <> ".jobDefinition"
                  }
              ]
            result =
              MakeResult
                { makeCommandName = "make:job"
                , makeCreatedFiles = [T.pack relPath]
                , makeNonDestructiveDraft = False
                , makeSnippets = snippets
                }
        emitMakeResult opts.mjJson result
        pure ExitSuccess

-- ---------------------------------------------------------------------------
-- Templates (Fourmolu 0.17.0.0 & -Werror clean)

renderControllerSource :: Text -> Bool -> Bool -> Text
renderControllerSource name withResource withHtml =
  let exports =
        ["  index,", "  show,"]
          <> [ "  create,\n  store,\n  edit,\n  update,\n  destroy,"
             | withResource
             ]
          <> ["  htmlIndex," | withHtml]
      coreImports =
        case (withResource, withHtml) of
          (True, _) -> "import Haskavel.Core.App (AppM, WebM, flashSuccess)"
          (False, True) -> "import Haskavel.Core.App (AppM, WebM)"
          (False, False) -> "import Haskavel.Core.App (AppM)"
      imports =
        [ "import Data.Int (Int64)"
        , "import Data.Text (Text)"
        , "import Data.Text qualified as T"
        , coreImports
        ]
          <> ["import Haskavel.Inertia (BrowserAction, redirectSeeOther)" | withResource]
          <> ["import Haskavel.Views (HtmlResponse, renderHtmlResponse)" | withHtml]
          <> ["import Network.HTTP.Types (status200)" | withHtml]
          <> ["import Text.Blaze.Html5 qualified as H" | withHtml]
          <> [ "import Prelude hiding (show)"
             , "import Prelude qualified"
             ]
      kebab = toKebabCase name
      baseActions =
        [ "index :: AppM Text"
        , "index = pure \"" <> name <> " index\""
        , ""
        , "show :: Int64 -> AppM Text"
        , "show itemId = pure (\"" <> name <> " #\" <> T.pack (Prelude.show itemId))"
        ]
      resourceActions =
        if withResource
          then
            [ ""
            , "create :: WebM Text"
            , "create = pure \"Create " <> name <> "\""
            , ""
            , "store :: WebM BrowserAction"
            , "store = do"
            , "  flashSuccess \"" <> name <> " created.\""
            , "  redirectSeeOther \"/" <> kebab <> "\""
            , ""
            , "edit :: Int64 -> WebM Text"
            , "edit itemId = pure (\"Edit " <> name <> " #\" <> T.pack (Prelude.show itemId))"
            , ""
            , "update :: Int64 -> WebM BrowserAction"
            , "update itemId = do"
            , "  flashSuccess (\"Updated " <> name <> " #\" <> T.pack (Prelude.show itemId) <> \".\")"
            , "  redirectSeeOther (\"/" <> kebab <> "/\" <> T.pack (Prelude.show itemId) <> \"/edit\")"
            , ""
            , "destroy :: Int64 -> WebM BrowserAction"
            , "destroy itemId = do"
            , "  flashSuccess (\"Deleted " <> name <> " #\" <> T.pack (Prelude.show itemId) <> \".\")"
            , "  redirectSeeOther \"/" <> kebab <> "\""
            ]
          else []
      htmlActions =
        if withHtml
          then
            [ ""
            , "htmlIndex :: WebM HtmlResponse"
            , "htmlIndex ="
            , "  pure $"
            , "    renderHtmlResponse status200 [] (H.h1 (H.toHtml (\"" <> name <> "\" :: Text)))"
            ]
          else []
   in T.unlines $
        [ "{-# LANGUAGE ImportQualifiedPost #-}"
        , "{-# LANGUAGE OverloadedStrings #-}"
        , ""
        , "module Http.Controllers." <> name <> " ("
        ]
          <> exports
          <> [ ") where"
             , ""
             ]
          <> imports
          <> [""]
          <> baseActions
          <> resourceActions
          <> htmlActions

renderRequestSource :: Text -> Text
renderRequestSource name =
  let inputType = name <> "Input"
      validType = "Validated" <> name
      validator = "validate" <> name
   in T.unlines
        [ "{-# LANGUAGE DerivingStrategies #-}"
        , "{-# LANGUAGE DerivingVia #-}"
        , "{-# LANGUAGE ImportQualifiedPost #-}"
        , "{-# LANGUAGE OverloadedRecordDot #-}"
        , "{-# LANGUAGE OverloadedStrings #-}"
        , "{-# LANGUAGE StrictData #-}"
        , ""
        , "module Http.Requests." <> name <> " ("
        , "  " <> inputType <> " (..),"
        , "  " <> validType <> " (..),"
        , "  " <> validator <> ","
        , ") where"
        , ""
        , "import Data.Aeson (FromJSON, ToJSON)"
        , "import Data.Map.Strict (Map)"
        , "import Data.Map.Strict qualified as Map"
        , "import Data.Text (Text)"
        , "import Data.Text qualified as T"
        , "import Haskavel.Contract ("
        , "  HasContract (..),"
        , "  Patch (..),"
        , "  ViaContract (..),"
        , "  objectContract,"
        , "  patchField,"
        , "  reqField,"
        , "  textContract,"
        , " )"
        , ""
        , "data " <> inputType <> " = " <> inputType
        , "  { title :: !Text"
        , "  , notes :: !(Patch Text)"
        , "  }"
        , "  deriving stock (Eq, Show)"
        , "  deriving (ToJSON, FromJSON) via (ViaContract " <> inputType <> ")"
        , ""
        , "instance HasContract " <> inputType <> " where"
        , "  contract ="
        , "    objectContract \"" <> inputType <> "\" $"
        , "      " <> inputType
        , "        <$> reqField \"title\" (.title) textContract"
        , "        <*> patchField \"notes\" (.notes) textContract"
        , ""
        , "data " <> validType <> " = " <> validType
        , "  { validTitle :: !Text"
        , "  , validNotes :: !(Patch Text)"
        , "  }"
        , "  deriving stock (Eq, Show)"
        , ""
        , validator <> " :: " <> inputType <> " -> Either (Map Text Text) " <> validType
        , validator <> " input ="
        , "  let trimmedTitle = T.strip input.title"
        , "   in if T.null trimmedTitle"
        , "        then Left (Map.singleton \"title\" \"Title cannot be blank.\")"
        , "        else"
        , "          Right"
        , "            " <> validType
        , "              { validTitle = trimmedTitle"
        , "              , validNotes = fmap T.strip input.notes"
        , "              }"
        ]

renderPersistentEntityBlock :: Text -> Text -> Text
renderPersistentEntityBlock name tableName =
  T.intercalate
    "\n"
    [ name <> "Record sql=" <> tableName
    , "  body Text"
    , "  createdAt UTCTime sql=created_at default=now()"
    , "  updatedAt UTCTime sql=updated_at default=now()"
    , "  deriving Eq Show"
    ]

renderModelSource :: Text -> Text -> Text -> Text
renderModelSource name groupName tableName =
  T.unlines
    [ "{-# LANGUAGE FieldSelectors #-}"
    , "{-# LANGUAGE FlexibleInstances #-}"
    , "{-# LANGUAGE GADTs #-}"
    , "{-# LANGUAGE GeneralizedNewtypeDeriving #-}"
    , "{-# LANGUAGE MultiParamTypeClasses #-}"
    , "{-# LANGUAGE QuasiQuotes #-}"
    , "{-# LANGUAGE StandaloneDeriving #-}"
    , "{-# LANGUAGE TemplateHaskell #-}"
    , "{-# LANGUAGE TypeOperators #-}"
    , "{-# LANGUAGE UndecidableInstances #-}"
    , "{-# OPTIONS_GHC -Wno-unused-top-binds #-}"
    , ""
    , "module Models." <> groupName <> " ("
    , "  " <> name <> "Record (..),"
    , "  " <> name <> "RecordId,"
    , "  EntityField (..),"
    , "  Key (..),"
    , "  entityDefs,"
    , ") where"
    , ""
    , "import Data.Proxy (Proxy (..))"
    , "import Data.Text (Text)"
    , "import Data.Time (UTCTime)"
    , "import Database.Persist (EntityDef, entityDef)"
    , "import Database.Persist.Sql (EntityField, Key)"
    , "import Database.Persist.TH (mkPersist, persistLowerCase, share, sqlSettings)"
    , ""
    , "share"
    , "  [mkPersist sqlSettings]"
    , "  [persistLowerCase|"
    , renderPersistentEntityBlock name tableName
    , "|]"
    , ""
    , "entityDefs :: [EntityDef]"
    , "entityDefs = [entityDef (Proxy :: Proxy " <> name <> "Record)]"
    ]

renderModelDraftSource :: Text -> Text -> Text -> Text
renderModelDraftSource name groupName tableName =
  T.unlines
    [ "-- DRAFT: non-destructive model snippet for existing group Models." <> groupName
    , "-- Review and merge this entity into app/Models/" <> groupName <> ".hs, then delete this draft."
    , "--"
    , "-- 1. Add this block inside [persistLowerCase| ... |] in app/Models/" <> groupName <> ".hs:"
    , "--"
    , T.unlines (map ("-- " <>) (T.lines (renderPersistentEntityBlock name tableName)))
        <> "-- 2. Export "
        <> name
        <> "Record (..) and "
        <> name
        <> "RecordId from Models."
        <> groupName
        <> "."
    , "-- 3. Append entityDef (Proxy :: Proxy "
        <> name
        <> "Record) to entityDefs in Models."
        <> groupName
        <> "."
    ]

renderMigrationSqlSource :: Text -> Text
renderMigrationSqlSource tableName =
  T.unlines
    [ "-- DRAFT: review before running haskavel migrate"
    , ""
    , "CREATE TABLE " <> tableName <> " ("
    , "  id BIGSERIAL PRIMARY KEY,"
    , "  body TEXT NOT NULL,"
    , "  created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),"
    , "  updated_at TIMESTAMPTZ NOT NULL DEFAULT NOW()"
    , ");"
    ]

renderSqliteMigrationSqlSource :: Text -> Text
renderSqliteMigrationSqlSource tableName =
  T.unlines
    [ "-- DRAFT: review before running haskavel migrate"
    , ""
    , "CREATE TABLE " <> tableName <> " ("
    , "  id INTEGER PRIMARY KEY AUTOINCREMENT,"
    , "  body TEXT NOT NULL,"
    , "  created_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),"
    , "  updated_at TIMESTAMP NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now'))"
    , ");"
    ]

renderJobSource :: Text -> Text
renderJobSource name =
  let payloadType = name <> "Payload"
      handlerName = "handle" <> name
      typeSlug = "app." <> toSnakeCase name
   in T.unlines
        [ "{-# LANGUAGE DerivingStrategies #-}"
        , "{-# LANGUAGE ImportQualifiedPost #-}"
        , "{-# LANGUAGE OverloadedRecordDot #-}"
        , "{-# LANGUAGE OverloadedStrings #-}"
        , "{-# LANGUAGE StrictData #-}"
        , ""
        , "module Jobs." <> name <> " ("
        , "  " <> payloadType <> " (..),"
        , "  jobTypeName,"
        , "  jobPayloadVersion,"
        , "  decode" <> name <> "Payload,"
        , "  " <> handlerName <> ","
        , "  jobDefinition,"
        , ") where"
        , ""
        , "import Control.Monad.IO.Class (liftIO)"
        , "import Control.Monad.Reader (asks)"
        , "import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.=))"
        , "import Data.Aeson.Types (parseEither)"
        , "import Data.Int (Int64)"
        , "import Data.Map.Strict qualified as Map"
        , "import Data.Text (Text)"
        , "import Data.Text qualified as T"
        , "import Haskavel.Core.App (AppEnv (..), AppM)"
        , "import Haskavel.Jobs ("
        , "  JobContext (..),"
        , "  JobDefinition (..),"
        , "  JobError (..),"
        , "  JobId (..),"
        , " )"
        , "import Haskavel.Services (LogLevel (..), logWithClock)"
        , ""
        , "-- | Versioned ID-based payload carrying explicit entity IDs rather than rows or secrets."
        , "data " <> payloadType <> " = " <> payloadType
        , "  { targetId :: !Int64"
        , "  , payloadVersion :: !Int"
        , "  }"
        , "  deriving stock (Eq, Show)"
        , ""
        , "instance ToJSON " <> payloadType <> " where"
        , "  toJSON payload ="
        , "    object"
        , "      [ \"payloadVersion\" .= payload.payloadVersion"
        , "      , \"targetId\" .= payload.targetId"
        , "      ]"
        , ""
        , "instance FromJSON " <> payloadType <> " where"
        , "  parseJSON = withObject \"" <> payloadType <> "\" $ \\obj -> do"
        , "    tid <- obj .: \"targetId\""
        , "    ver <- obj .: \"payloadVersion\""
        , "    pure"
        , "      " <> payloadType
        , "        { targetId = tid"
        , "        , payloadVersion = ver"
        , "        }"
        , ""
        , "jobTypeName :: Text"
        , "jobTypeName = \"" <> typeSlug <> "\""
        , ""
        , "jobPayloadVersion :: Int"
        , "jobPayloadVersion = 1"
        , ""
        , "decode" <> name <> "Payload :: Int -> Value -> Either JobError " <> payloadType
        , "decode" <> name <> "Payload 1 val ="
        , "  case parseEither parseJSON val of"
        , "    Left err -> Left (JobDecodeError 1 (T.pack err))"
        , "    Right payload -> Right payload"
        , "decode" <> name <> "Payload unsupported _ ="
        , "  Left (JobUnsupportedPayloadVersion jobTypeName unsupported [1])"
        , ""
        , handlerName <> " :: JobContext -> " <> payloadType <> " -> AppM ()"
        , handlerName <> " ctx payload = do"
        , "  clock <- asks (.clock)"
        , "  logger <- asks (.logger)"
        , "  liftIO $"
        , "    logWithClock"
        , "      clock"
        , "      logger"
        , "      LogInfo"
        , "      ctx.jobCtxCorrelationId"
        , "      (\"job." <> toSnakeCase name <> ".handled\")"
        , "      ( Map.fromList"
        , "          [ (\"jobId\", toJSON ctx.jobCtxId.unJobId)"
        , "          , (\"payloadVersion\", toJSON payload.payloadVersion)"
        , "          , (\"targetId\", toJSON payload.targetId)"
        , "          ]"
        , "      )"
        , ""
        , "jobDefinition :: JobDefinition " <> payloadType
        , "jobDefinition ="
        , "  JobDefinition"
        , "    { jobTypeName = jobTypeName"
        , "    , jobPayloadVersion = jobPayloadVersion"
        , "    , jobDefaultQueue = \"default\""
        , "    , jobDefaultMaxAttempts = 5"
        , "    , jobDefaultTimeout = 60"
        , "    , jobEncodePayload = toJSON"
        , "    , jobDecodePayload = decode" <> name <> "Payload"
        , "    , jobHandler = " <> handlerName
        , "    }"
        ]

-- ---------------------------------------------------------------------------
-- Shared IO & reporting helpers

guardNoOverwrite :: Bool -> Bool -> [(FilePath, FilePath)] -> IO ExitCode -> IO ExitCode
guardNoOverwrite force asJson targets action =
  if force
    then action
    else checkAll targets
  where
    checkAll [] = action
    checkAll ((relPath, absPath) : rest) = do
      exists <- doesFileExist absPath
      if exists
        then reportTargetExists asJson (T.pack relPath)
        else checkAll rest

writeUtf8File :: FilePath -> Text -> IO ()
writeUtf8File path content = do
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path content

emitMakeResult :: Bool -> MakeResult -> IO ()
emitMakeResult asJson res =
  if asJson
    then writeCanonicalJson res
    else do
      TIO.putStrLn ("Created files (" <> res.makeCommandName <> "):")
      for_ res.makeCreatedFiles (\f -> TIO.putStrLn ("  - " <> f))
      TIO.putStrLn "Next steps / registration snippets:"
      for_ res.makeSnippets $ \s -> do
        TIO.putStrLn ("  [" <> s.snippetFile <> "]")
        for_ (T.lines s.snippetContent) (\ln -> TIO.putStrLn ("    " <> ln))
      hFlush stdout

reportInvalidIdentifier :: Bool -> Text -> Text -> IO ExitCode
reportInvalidIdentifier asJson raw label = do
  let msg =
        label
          <> " '"
          <> raw
          <> "' must match ^[A-Z][A-Za-z0-9_']*$ and must not be a reserved word."
  if asJson
    then
      writeCliJsonError
        "InvalidIdentifier"
        (object ["identifier" .= raw, "message" .= msg])
    else do
      TIO.hPutStrLn stderr msg
      hFlush stderr
  pure (ExitFailure 2)

reportTargetExists :: Bool -> Text -> IO ExitCode
reportTargetExists asJson relPath = do
  let msg = "Target file already exists; pass --force to overwrite."
  if asJson
    then
      writeCliJsonError
        "TargetAlreadyExists"
        (object ["message" .= msg, "path" .= relPath])
    else do
      TIO.hPutStrLn stderr (msg <> " (" <> relPath <> ")")
      hFlush stderr
  pure (ExitFailure 2)
