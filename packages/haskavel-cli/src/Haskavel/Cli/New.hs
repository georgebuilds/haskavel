{- |
Module      : Haskavel.Cli.New
Description : Deterministic @haskavel new@ project scaffolder for SQLite and PostgreSQL apps.
License     : MIT

Generates standalone Haskavel application workspaces with zero-Docker SQLite
defaults, optional PostgreSQL 16 profiles, dual-dialect migrations, and pinned
framework references. The default full scaffold mirrors the demo starter; the
@--minimal@ profile emits a clean skeleton with a welcome route, health probes,
auth and session wiring, and one baseline migration.
-}
module Haskavel.Cli.New (
  FrontendPreset (..),
  ScaffoldProfile (..),
  NewOptions (..),
  NewProjectResult (..),
  isValidCabalPackageName,
  derivePackageNameFromPath,
  parseNewOptions,
  parseNewOptionsWithProfile,
  newUsageText,
  renderCabalFile,
  renderCabalProjectStandalone,
  renderCabalProjectWithFramework,
  runNewCommand,
  runNewCommandWithProfile,
) where

import Control.Exception (bracketOnError, finally)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Char (isAsciiLower, isDigit, toLower)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Cli.New.MinimalTemplates (
  minimalSkillFiles,
  minimalStaticFiles,
  renderMinimalApplicationHs,
  renderMinimalCabalFile,
  renderMinimalCliMainHs,
  renderMinimalDotEnv,
  renderMinimalHieYaml,
  renderMinimalSmokeSpecHs,
 )
import Haskavel.Cli.New.ReactTemplates (
  reactAppConfigTransform,
  reactContractsAndTsSkill,
  reactRoutesAndPagesSkill,
  reactStaticOverrides,
  renderReactPackageJson,
  vueOnlyStarterPaths,
 )
import Haskavel.Cli.New.Templates (staticStarterFiles)
import Haskavel.Cli.Skills (starterSkillFiles)
import Haskavel.Config.Secret (DbDialect (..), generateRandomHexSecret)
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  doesDirectoryExist,
  doesFileExist,
  listDirectory,
  removeFile,
  renameFile,
 )
import System.Exit (ExitCode (..))
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (hClose, hFlush, openTempFile, stderr)

data FrontendPreset
  = FrontendVue
  | FrontendReact
  deriving stock (Eq, Show)

-- | Scaffold profile requested by @haskavel new@: the full demo application or a clean skeleton.
data ScaffoldProfile
  = ScaffoldFull
  | ScaffoldMinimal
  deriving stock (Eq, Show)

data NewOptions = NewOptions
  { newTargetDir :: !FilePath
  , newPackageName :: !(Maybe Text)
  , newDbDialect :: !DbDialect
  , newFrontend :: !FrontendPreset
  , newFrameworkPath :: !(Maybe FilePath)
  , newForce :: !Bool
  , newJson :: !Bool
  , newHelp :: !Bool
  }
  deriving stock (Eq, Show)

data NewProjectResult = NewProjectResult
  { resTargetDir :: !FilePath
  , resPackageName :: !Text
  , resDbDialect :: !DbDialect
  , resFrontend :: !FrontendPreset
  , resCreatedFiles :: ![Text]
  }
  deriving stock (Eq, Show)

dialectJsonText :: DbDialect -> Text
dialectJsonText DbSqlite = "sqlite"
dialectJsonText DbPostgres = "postgres"

frontendJsonText :: FrontendPreset -> Text
frontendJsonText FrontendVue = "vue"
frontendJsonText FrontendReact = "react"

profileJsonText :: ScaffoldProfile -> Text
profileJsonText ScaffoldFull = "full"
profileJsonText ScaffoldMinimal = "minimal"

instance ToJSON NewProjectResult where
  toJSON r =
    object
      [ "createdCount" .= length r.resCreatedFiles
      , "createdFiles" .= r.resCreatedFiles
      , "database" .= dialectJsonText r.resDbDialect
      , "frontend" .= frontendJsonText r.resFrontend
      , "packageName" .= r.resPackageName
      , "schemaVersion" .= schemaVersion
      , "targetDir" .= T.pack r.resTargetDir
      ]

-- | Adds the requested scaffold profile to the schemaVersion 1 project manifest.
projectManifest :: ScaffoldProfile -> NewProjectResult -> Value
projectManifest profile result =
  case toJSON result of
    Object fields -> Object (KM.insert "profile" (String (profileJsonText profile)) fields)
    other -> other

newUsageText :: Text
newUsageText =
  T.unlines
    [ "Usage: haskavel new <target-dir> [OPTIONS]"
    , ""
    , "Options:"
    , "  --name <cabal-pkg-name>         Cabal package name (default: hyphenated basename)"
    , "  --db <sqlite|postgres>          Database backend profile (default: sqlite)"
    , "  --frontend <vue|react>          Inertia frontend starter (default: vue)"
    , "  --minimal                       Emit a clean application skeleton without demo blog tables"
    , "  --framework-path <repo-root>    Pin local packages/haskavel-* and copy freeze constraints"
    , "  --force                         Allow writing into an existing non-empty directory"
    , "  --json                          Emit schemaVersion: 1 manifest of created files to stdout"
    , "  -h, --help                      Show this help message"
    ]

reservedPackageNames :: Set Text
reservedPackageNames =
  Set.fromList
    [ "base"
    , "main"
    , "haskavel"
    , "haskavel-contract"
    , "haskavel-core"
    , "haskavel-cli"
    , "haskavel-inertia"
    , "haskavel-miso"
    , "haskavel-test"
    , "haskavel-driver-s3"
    , "haskavel-driver-smtp"
    , "haskavel-driver-redis"
    , "haskavel-oauth"
    ]

-- | Validates Cabal package names against ^[a-z][a-z0-9-]{1,62}$ plus hyphen and reserved checks.
isValidCabalPackageName :: Text -> Bool
isValidCabalPackageName raw =
  let len = T.length raw
   in len >= 2
        && len <= 63
        && case T.uncons raw of
          Nothing -> False
          Just (c, rest) ->
            isAsciiLower c
              && T.all (\x -> isAsciiLower x || isDigit x || x == '-') rest
              && not ("--" `T.isInfixOf` raw)
              && not ("-" `T.isSuffixOf` raw)
              && not (Set.member raw reservedPackageNames)

derivePackageNameFromPath :: FilePath -> Text
derivePackageNameFromPath rawPath =
  let base = takeFileName (dropTrailingPathSeparator rawPath)
      mapped =
        map
          ( \c ->
              if c == '_' || c == ' '
                then '-'
                else toLower c
          )
          base
   in T.pack mapped

parseDbDialectArg :: Text -> Either Text DbDialect
parseDbDialectArg raw =
  case T.toLower (T.strip raw) of
    "sqlite" -> Right DbSqlite
    "postgres" -> Right DbPostgres
    "postgresql" -> Right DbPostgres
    other ->
      Left ("Invalid --db value '" <> other <> "' (expected sqlite or postgres)")

parseFrontendPresetArg :: Text -> Either Text FrontendPreset
parseFrontendPresetArg raw =
  case T.toLower (T.strip raw) of
    "vue" -> Right FrontendVue
    "react" -> Right FrontendReact
    other ->
      Left ("Invalid --frontend value '" <> other <> "' (expected vue or react)")

-- | Parses @new@ flags and reports the requested scaffold profile alongside the options.
parseNewOptions :: [Text] -> Either Text NewOptions
parseNewOptions args =
  case parseNewOptionsWithProfile args of
    Left err -> Left err
    Right (opts, ScaffoldFull) -> Right opts
    Right (_, ScaffoldMinimal) ->
      Left "--minimal requires parseNewOptionsWithProfile (or run via haskavel new --minimal)"

-- | Parses @new@ flags, including the blog-free @--minimal@ scaffold profile.
parseNewOptionsWithProfile :: [Text] -> Either Text (NewOptions, ScaffoldProfile)
parseNewOptionsWithProfile = go Nothing Nothing DbSqlite FrontendVue ScaffoldFull Nothing False False False
  where
    go mTarget mName dbDialect frontend profile mFw force asJson help []
      | help = Right (NewOptions "" mName dbDialect frontend mFw force asJson True, profile)
      | otherwise =
          case mTarget of
            Nothing ->
              Left
                "Usage: haskavel new <target-dir> [--name <cabal-pkg-name>] [--db <sqlite|postgres>] [--frontend <vue|react>] [--minimal] [--framework-path <repo-root>] [--force] [--json]"
            Just t -> Right (NewOptions t mName dbDialect frontend mFw force asJson False, profile)
    go mTarget mName dbDialect frontend profile mFw force asJson _ ("--help" : rest) =
      go mTarget mName dbDialect frontend profile mFw force asJson True rest
    go mTarget mName dbDialect frontend profile mFw force asJson _ ("-h" : rest) =
      go mTarget mName dbDialect frontend profile mFw force asJson True rest
    go mTarget _ dbDialect frontend profile mFw force asJson help ("--name" : val : rest) =
      go mTarget (Just val) dbDialect frontend profile mFw force asJson help rest
    go _ _ _ _ _ _ _ _ _ ["--name"] =
      Left "--name requires a Cabal package name"
    go mTarget mName _ frontend profile mFw force asJson help ("--db" : val : rest) = do
      parsed <- parseDbDialectArg val
      go mTarget mName parsed frontend profile mFw force asJson help rest
    go _ _ _ _ _ _ _ _ _ ["--db"] =
      Left "--db requires sqlite or postgres"
    go mTarget mName dbDialect _ profile mFw force asJson help ("--frontend" : val : rest) = do
      parsed <- parseFrontendPresetArg val
      go mTarget mName dbDialect parsed profile mFw force asJson help rest
    go _ _ _ _ _ _ _ _ _ ["--frontend"] =
      Left "--frontend requires vue or react"
    go mTarget mName dbDialect frontend _ mFw force asJson help ("--minimal" : rest) =
      go mTarget mName dbDialect frontend ScaffoldMinimal mFw force asJson help rest
    go mTarget mName dbDialect frontend profile _ force asJson help ("--framework-path" : val : rest) =
      go mTarget mName dbDialect frontend profile (Just (T.unpack val)) force asJson help rest
    go _ _ _ _ _ _ _ _ _ ["--framework-path"] =
      Left "--framework-path requires a repository path"
    go mTarget mName dbDialect frontend profile mFw _ asJson help ("--force" : rest) =
      go mTarget mName dbDialect frontend profile mFw True asJson help rest
    go mTarget mName dbDialect frontend profile mFw force _ help ("--json" : rest) =
      go mTarget mName dbDialect frontend profile mFw force True help rest
    go mTarget mName dbDialect frontend profile mFw force asJson help (arg : rest)
      | Just val <- T.stripPrefix "--name=" arg =
          go mTarget (Just val) dbDialect frontend profile mFw force asJson help rest
      | Just val <- T.stripPrefix "--db=" arg = do
          parsed <- parseDbDialectArg val
          go mTarget mName parsed frontend profile mFw force asJson help rest
      | Just val <- T.stripPrefix "--frontend=" arg = do
          parsed <- parseFrontendPresetArg val
          go mTarget mName dbDialect parsed profile mFw force asJson help rest
      | Just val <- T.stripPrefix "--framework-path=" arg =
          go mTarget mName dbDialect frontend profile (Just (T.unpack val)) force asJson help rest
      | "-" `T.isPrefixOf` arg =
          Left ("Unknown option for new: " <> arg)
      | Nothing <- mTarget =
          go (Just (T.unpack arg)) mName dbDialect frontend profile mFw force asJson help rest
      | otherwise =
          Left ("Unexpected extra argument for new: " <> arg)

requiredFrameworkSubdirs :: [FilePath]
requiredFrameworkSubdirs =
  [ "packages/haskavel-contract"
  , "packages/haskavel-core"
  , "packages/haskavel-inertia"
  , "packages/haskavel-test"
  , "packages/haskavel-cli"
  ]

-- | Runs @haskavel new@ with the full demo scaffold.
runNewCommand :: NewOptions -> IO ExitCode
runNewCommand = runNewCommandWithProfile ScaffoldFull

-- | Runs @haskavel new@ with an explicit scaffold profile.
runNewCommandWithProfile :: ScaffoldProfile -> NewOptions -> IO ExitCode
runNewCommandWithProfile profile opts = do
  let rawTarget = opts.newTargetDir
  if null rawTarget || '\0' `elem` rawTarget
    then
      reportNewError
        opts.newJson
        "TargetAlreadyExists"
        "Target directory path must not be empty or contain NUL bytes."
        (Just (T.pack rawTarget))
    else do
      let pkgName = maybe (derivePackageNameFromPath rawTarget) id opts.newPackageName
      if not (isValidCabalPackageName pkgName)
        then
          reportNewError
            opts.newJson
            "InvalidIdentifier"
            ( "Cabal package name '"
                <> pkgName
                <> "' must match ^[a-z][a-z0-9-]{1,62}$, must not contain '--' or trailing '-', and must not be a reserved name."
            )
            Nothing
        else do
          isRegularFile <- doesFileExist rawTarget
          if isRegularFile
            then
              reportNewError
                opts.newJson
                "TargetAlreadyExists"
                "Target path already exists as a regular file."
                (Just (T.pack rawTarget))
            else do
              dirExists <- doesDirectoryExist rawTarget
              nonEmpty <-
                if dirExists
                  then not . null <$> listDirectory rawTarget
                  else pure False
              if nonEmpty && not opts.newForce
                then
                  reportNewError
                    opts.newJson
                    "TargetAlreadyExists"
                    "Target directory already exists and is not empty; pass --force to overwrite."
                    (Just (T.pack rawTarget))
                else do
                  fwRes <- resolveFrameworkPin opts.newFrameworkPath
                  case fwRes of
                    Left errMsg ->
                      reportNewError opts.newJson "InvalidFrameworkPath" errMsg (fmap T.pack opts.newFrameworkPath)
                    Right mFwInfo -> do
                      createDirectoryIfMissing True rawTarget
                      absTarget <- canonicalizePath rawTarget
                      freshSecret <- generateRandomHexSecret 32
                      demoPassword <- generateRandomHexSecret 32
                      let (cabalProjContent, mFreezeContent) =
                            case mFwInfo of
                              Nothing -> (renderCabalProjectStandalone pkgName, Nothing)
                              Just (absFwRoot, mFreeze) ->
                                (renderCabalProjectWithFramework pkgName absFwRoot, mFreeze)
                          cabalRelPath = T.unpack pkgName <> ".cabal"
                          placeholderSecret =
                            "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
                          packageJsonContent =
                            case opts.newFrontend of
                              FrontendVue -> renderPackageJson pkgName
                              FrontendReact -> renderReactPackageJson pkgName
                          isReact = opts.newFrontend == FrontendReact
                          (dynamicFiles, staticFilesForPreset, skillFilesForPreset) =
                            case profile of
                              ScaffoldFull ->
                                ( [ ("cabal.project", cabalProjContent)
                                  , (cabalRelPath, renderCabalFileForFrontend opts.newFrontend pkgName)
                                  , ("hie.yaml", renderHieYaml pkgName)
                                  , (".gitignore", renderGitignore)
                                  , (".env", renderDotEnv opts.newDbDialect pkgName freshSecret demoPassword)
                                  , (".env.example", renderDotEnv opts.newDbDialect pkgName placeholderSecret "")
                                  , ("database/.gitkeep", "")
                                  , ("package.json", packageJsonContent)
                                  , ("app/Application.hs", renderApplicationHs)
                                  , ("app/Jobs/.gitkeep", "")
                                  , ("cmd/CliMain.hs", renderCliMainHs)
                                  , ("test/Main.hs", renderTestMainHs)
                                  , ("test/Feature/SmokeSpec.hs", renderSmokeSpecHs)
                                  ]
                                    <> maybe [] (\frz -> [("cabal.project.freeze", frz)]) mFreezeContent
                                , selectStaticFilesForFrontend opts.newFrontend
                                , selectSkillFilesForFrontend opts.newFrontend
                                )
                              ScaffoldMinimal ->
                                ( [ ("cabal.project", cabalProjContent)
                                  , (cabalRelPath, renderMinimalCabalFile isReact pkgName)
                                  , ("hie.yaml", renderMinimalHieYaml pkgName)
                                  , (".gitignore", renderGitignore)
                                  , (".env", renderMinimalDotEnv opts.newDbDialect pkgName freshSecret)
                                  , (".env.example", renderMinimalDotEnv opts.newDbDialect pkgName placeholderSecret)
                                  , ("database/.gitkeep", "")
                                  , ("package.json", packageJsonContent)
                                  , ("app/Application.hs", renderMinimalApplicationHs isReact)
                                  , ("app/Jobs/.gitkeep", "")
                                  , ("cmd/CliMain.hs", renderMinimalCliMainHs)
                                  , ("test/Main.hs", renderTestMainHs)
                                  , ("test/Feature/SmokeSpec.hs", renderMinimalSmokeSpecHs)
                                  ]
                                    <> maybe [] (\frz -> [("cabal.project.freeze", frz)]) mFreezeContent
                                , minimalStaticFiles isReact
                                , minimalSkillFiles isReact
                                )
                          allFiles =
                            dynamicFiles
                              <> staticFilesForPreset
                              <> skillFilesForPreset
                      for_ allFiles $ \(relPath, content) -> do
                        let destPath = absTarget </> relPath
                        createDirectoryIfMissing True (takeDirectory destPath)
                        if relPath == ".env"
                          then writePrivateEnv destPath content
                          else TIO.writeFile destPath content
                      let createdSorted = sort (map (T.pack . fst) allFiles)
                          result =
                            NewProjectResult
                              { resTargetDir = absTarget
                              , resPackageName = pkgName
                              , resDbDialect = opts.newDbDialect
                              , resFrontend = opts.newFrontend
                              , resCreatedFiles = createdSorted
                              }
                      if opts.newJson
                        then writeCanonicalJson (projectManifest profile result)
                        else do
                          let profileTag =
                                case profile of
                                  ScaffoldFull -> ""
                                  ScaffoldMinimal -> ", minimal"
                          TIO.hPutStrLn
                            stderr
                            ( "Created Haskavel project '"
                                <> pkgName
                                <> "' ("
                                <> dialectJsonText opts.newDbDialect
                                <> ", "
                                <> frontendJsonText opts.newFrontend
                                <> profileTag
                                <> ") in "
                                <> T.pack absTarget
                                <> " ("
                                <> T.pack (show (length createdSorted))
                                <> " files)."
                            )
                          TIO.hPutStrLn stderr "Next steps:"
                          TIO.hPutStrLn stderr ("  cd " <> T.pack absTarget)
                          case opts.newDbDialect of
                            DbSqlite -> do
                              TIO.hPutStrLn stderr "  haskavel migrate"
                              TIO.hPutStrLn stderr "  haskavel dev"
                              TIO.hPutStrLn
                                stderr
                                "  # Run 'npm install' for Vite HMR, or pass 'haskavel dev --no-vite' for backend-only dev."
                            DbPostgres -> do
                              TIO.hPutStrLn stderr "  # Ensure PostgreSQL 16 is running and matches DATABASE_URL in .env"
                              TIO.hPutStrLn stderr "  haskavel migrate"
                              TIO.hPutStrLn stderr "  haskavel dev"
                          hFlush stderr
                      pure ExitSuccess

selectStaticFilesForFrontend :: FrontendPreset -> [(FilePath, Text)]
selectStaticFilesForFrontend FrontendVue = staticStarterFiles
selectStaticFilesForFrontend FrontendReact =
  let baseFiltered =
        [ (path, if path == "app/Config.hs" then reactAppConfigTransform content else content)
        | (path, content) <- staticStarterFiles
        , not (Set.member path vueOnlyStarterPaths)
        ]
      mergedMap = Map.union (Map.fromList reactStaticOverrides) (Map.fromList baseFiltered)
   in Map.toAscList mergedMap

selectSkillFilesForFrontend :: FrontendPreset -> [(FilePath, Text)]
selectSkillFilesForFrontend FrontendVue = starterSkillFiles
selectSkillFilesForFrontend FrontendReact =
  [ ( path
    , case path of
        ".agents/skills/routes-and-pages/SKILL.md" -> reactRoutesAndPagesSkill
        ".agents/skills/contracts-and-ts/SKILL.md" -> reactContractsAndTsSkill
        _ -> content
    )
  | (path, content) <- starterSkillFiles
  ]

resolveFrameworkPin :: Maybe FilePath -> IO (Either Text (Maybe (FilePath, Maybe Text)))
resolveFrameworkPin Nothing = pure (Right Nothing)
resolveFrameworkPin (Just rawRoot) = do
  exists <- doesDirectoryExist rawRoot
  if not exists
    then pure (Left ("Framework path does not exist: " <> T.pack rawRoot))
    else do
      absRoot <- canonicalizePath rawRoot
      missing <- filterMissing absRoot requiredFrameworkSubdirs
      if not (null missing)
        then
          pure
            ( Left
                ( "Framework path is missing required packages: "
                    <> T.intercalate ", " (map T.pack missing)
                )
            )
        else do
          let freezePath = absRoot </> "cabal.project.freeze"
          hasFreeze <- doesFileExist freezePath
          mFreeze <-
            if hasFreeze
              then Just <$> TIO.readFile freezePath
              else pure Nothing
          pure (Right (Just (absRoot, mFreeze)))
  where
    filterMissing _ [] = pure []
    filterMissing root (sub : rest) = do
      ok <- doesDirectoryExist (root </> sub)
      more <- filterMissing root rest
      pure (if ok then more else sub : more)

reportNewError :: Bool -> Text -> Text -> Maybe Text -> IO ExitCode
reportNewError asJson code msg mPath = do
  if asJson
    then
      writeCliJsonError
        code
        ( object
            ( ["message" .= msg]
                <> maybe [] (\p -> ["path" .= p]) mPath
            )
        )
    else do
      TIO.hPutStrLn stderr msg
      hFlush stderr
  pure (ExitFailure 2)

-- ---------------------------------------------------------------------------
-- Parameterized root and starter templates

renderCabalProjectWithFramework :: Text -> FilePath -> Text
renderCabalProjectWithFramework pkgName absFwRoot =
  T.unlines
    [ "packages:"
    , "  ."
    , "  " <> T.pack (absFwRoot </> "packages" </> "haskavel-contract")
    , "  " <> T.pack (absFwRoot </> "packages" </> "haskavel-core")
    , "  " <> T.pack (absFwRoot </> "packages" </> "haskavel-inertia")
    , "  " <> T.pack (absFwRoot </> "packages" </> "haskavel-test")
    , "  " <> T.pack (absFwRoot </> "packages" </> "haskavel-cli")
    , ""
    , "with-compiler: ghc-9.12.5"
    , "index-state: 2026-12-12T23:23:31Z"
    , ""
    , "tests: True"
    , "benchmarks: False"
    , "optimization: 1"
    , ""
    , "package haskavel-contract"
    , "  optimization: False"
    , ""
    , "package haskavel-core"
    , "  optimization: False"
    , ""
    , "package haskavel-inertia"
    , "  optimization: False"
    , ""
    , "package haskavel-test"
    , "  optimization: False"
    , ""
    , "package haskavel-cli"
    , "  optimization: False"
    , ""
    , "package " <> pkgName
    , "  optimization: False"
    ]

renderCabalProjectStandalone :: Text -> Text
renderCabalProjectStandalone pkgName =
  T.unlines
    [ "packages:"
    , "  ."
    , ""
    , "with-compiler: ghc-9.12.5"
    , "index-state: 2026-12-12T23:23:31Z"
    , ""
    , "tests: True"
    , "benchmarks: False"
    , "optimization: 1"
    , ""
    , "source-repository-package"
    , "  type: git"
    , "  location: https://github.com/georgebuilds/haskavel.git"
    , "  tag: v0.3.0.1"
    , "  subdir:"
    , "    packages/haskavel-contract"
    , "    packages/haskavel-core"
    , "    packages/haskavel-inertia"
    , "    packages/haskavel-test"
    , "    packages/haskavel-cli"
    , ""
    , "package " <> pkgName
    , "  optimization: False"
    ]

renderCabalFile :: Text -> Text
renderCabalFile = renderCabalFileForFrontend FrontendVue

renderCabalFileForFrontend :: FrontendPreset -> Text -> Text
renderCabalFileForFrontend frontend pkgName =
  let frontendLabel =
        case frontend of
          FrontendVue -> "Vue 3"
          FrontendReact -> "React 19"
   in T.unlines
        [ "cabal-version: 3.4"
        , "name:          " <> pkgName
        , "version:       0.3.0.1"
        , "synopsis:      Haskavel full-stack application"
        , "description:   Laravel-shaped Haskell application with typed Servant routes, Inertia v3 + "
            <> frontendLabel
            <> ", Hamlet companion views, and SQL migrations."
        , "category:      Web"
        , "license:       MIT"
        , "license-file:  LICENSE"
        , "author:        Application Author"
        , "maintainer:    author@example.test"
        , "build-type:    Simple"
        , "extra-source-files:"
        , "  .env.example"
        , "  database/migrations/*.sql"
        , "  database/migrations/sqlite/*.sql"
        , "  resources/views/layouts/*.hamlet"
        , "  resources/views/partials/*.hamlet"
        , "  resources/views/posts/*.hamlet"
        , "  test/Fixtures/Contracts/*.json"
        , ""
        , "common shared-opts"
        , "  default-language: GHC2021"
        , "  default-extensions:"
        , "    DataKinds"
        , "    DerivingStrategies"
        , "    DerivingVia"
        , "    DuplicateRecordFields"
        , "    NoFieldSelectors"
        , "    OverloadedRecordDot"
        , "    OverloadedStrings"
        , "    StrictData"
        , "    TypeFamilies"
        , "  ghc-options:"
        , "    -Wall"
        , "    -Wcompat"
        , "    -Widentities"
        , "    -Wincomplete-record-updates"
        , "    -Wincomplete-uni-patterns"
        , "    -Wpartial-fields"
        , "    -Wredundant-constraints"
        , ""
        , "library"
        , "  import:          shared-opts"
        , "  hs-source-dirs:  app, database/seeders"
        , "  exposed-modules:"
        , "    Application"
        , "    Config"
        , "    Database.Seeders.Starter"
        , "    Dev"
        , "    Domain.Posts"
        , "    Http.Controllers.Posts"
        , "    Http.Requests.StorePost"
        , "    Models.Accounts"
        , "    Models.Attachments"
        , "    Models.Publishing"
        , "    Policies.Post"
        , "    Routes.Api"
        , "    Routes.Web"
        , "    Views.InertiaRoot"
        , "    Views.Posts"
        , "    Views.Routes"
        , "  build-depends:"
        , "    , aeson                 >= 2.2  && < 2.4"
        , "    , base                  >= 4.18 && < 4.22"
        , "    , blaze-html            >= 0.9  && < 0.10"
        , "    , blaze-markup          >= 0.8  && < 0.9"
        , "    , bytestring            >= 0.11 && < 0.13"
        , "    , containers            >= 0.6  && < 0.8"
        , "    , esqueleto             >= 3.5  && < 3.8"
        , "    , http-api-data         >= 0.5  && < 0.7"
        , "    , http-types            >= 0.12 && < 0.13"
        , "    , haskavel-core       >= 0.3  && < 0.4"
        , "    , haskavel-inertia    >= 0.3  && < 0.4"
        , "    , mtl                   >= 2.2  && < 2.4"
        , "    , persistent            >= 2.14 && < 2.19"
        , "    , persistent-postgresql >= 2.13 && < 2.19"
        , "    , postgresql-simple     >= 0.7  && < 0.8"
        , "    , resource-pool         >= 0.4  && < 0.6"
        , "    , servant               >= 0.20 && < 0.22"
        , "    , servant-server        >= 0.20 && < 0.22"
        , "    , shakespeare           >= 2.1  && < 2.2"
        , "    , stm                   >= 2.5  && < 2.6"
        , "    , text                  >= 2.0  && < 2.2"
        , "    , time                  >= 1.12 && < 1.16"
        , "    , wai                   >= 3.2  && < 3.3"
        , "    , wai-extra             >= 3.1  && < 3.2"
        , ""
        , "executable " <> pkgName
        , "  import:         shared-opts"
        , "  hs-source-dirs: cmd"
        , "  main-is:        Main.hs"
        , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N -T\""
        , "  build-depends:"
        , "    , " <> pkgName
        , "    , base            >= 4.18 && < 4.22"
        , "    , haskavel-core >= 0.3  && < 0.4"
        , ""
        , "executable " <> pkgName <> "-cli"
        , "  import:         shared-opts"
        , "  hs-source-dirs: cmd"
        , "  main-is:        CliMain.hs"
        , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N\""
        , "  build-depends:"
        , "    , " <> pkgName
        , "    , base               >= 4.18 && < 4.22"
        , "    , filepath           >= 1.4  && < 1.6"
        , "    , haskavel-cli     >= 0.3  && < 0.4"
        , "    , haskavel-core    >= 0.3  && < 0.4"
        , "    , haskavel-inertia >= 0.3  && < 0.4"
        , "    , text               >= 2.0  && < 2.2"
        , ""
        , "test-suite " <> pkgName <> "-test"
        , "  import:         shared-opts"
        , "  type:           exitcode-stdio-1.0"
        , "  hs-source-dirs: test"
        , "  main-is:        Main.hs"
        , "  other-modules:"
        , "    Feature.SmokeSpec"
        , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N\""
        , "  build-depends:"
        , "    , " <> pkgName
        , "    , base            >= 4.18 && < 4.22"
        , "    , hspec           >= 2.11 && < 2.13"
        , "    , http-types      >= 0.12 && < 0.13"
        , "    , haskavel-core >= 0.3  && < 0.4"
        , "    , haskavel-test >= 0.3  && < 0.4"
        , "    , text            >= 2.0  && < 2.2"
        , "    , wai             >= 3.2  && < 3.3"
        , "    , wai-extra       >= 3.1  && < 3.2"
        ]

renderHieYaml :: Text -> Text
renderHieYaml pkgName =
  T.unlines
    [ "cradle:"
    , "  cabal:"
    , "    - path: \"./app\""
    , "      component: \"lib:" <> pkgName <> "\""
    , "    - path: \"./database/seeders\""
    , "      component: \"lib:" <> pkgName <> "\""
    , "    - path: \"./cmd/Main.hs\""
    , "      component: \"exe:" <> pkgName <> "\""
    , "    - path: \"./cmd/CliMain.hs\""
    , "      component: \"exe:" <> pkgName <> "-cli\""
    , "    - path: \"./test\""
    , "      component: \"test:" <> pkgName <> "-test\""
    ]

renderGitignore :: Text
renderGitignore =
  T.unlines
    [ "dist-newstyle/"
    , ".dist-newstyle/"
    , "node_modules/"
    , "public/build/"
    , "storage/"
    , ".env"
    , "database/*.sqlite"
    , "database/*.sqlite-wal"
    , "database/*.sqlite-shm"
    , "database/*.sqlite-journal"
    , "database/*.migrate.lock"
    , "*.swp"
    , "*~"
    , ".DS_Store"
    ]

-- openTempFile creates an owner-only file. Rename it after writing so a
-- forced scaffold also replaces an existing .env with those permissions.
writePrivateEnv :: FilePath -> Text -> IO ()
writePrivateEnv dest content =
  bracketOnError
    (openTempFile (takeDirectory dest) ".env.tmp")
    (\(tmp, handle) -> hClose handle `finally` removeFile tmp)
    (\(tmp, handle) -> TIO.hPutStr handle content >> hClose handle >> renameFile tmp dest)

renderDotEnv :: DbDialect -> Text -> Text -> Text -> Text
renderDotEnv dialect pkgName secretHex demoPassword =
  let dbSlug = T.replace "-" "_" pkgName
      pgUrl = "postgresql://postgres:postgres@127.0.0.1:5432/" <> dbSlug <> "_dev"
      dbSection =
        case dialect of
          DbSqlite ->
            [ "# Database backend (sqlite for zero-config local dev; postgres for staging/production)"
            , "DB_CONNECTION=sqlite"
            , "DB_DATABASE=database/database.sqlite"
            , "DB_SQLITE_BUSY_TIMEOUT_MS=5000"
            , "# Switch to PostgreSQL 16 by uncommenting below and setting DB_CONNECTION=postgres:"
            , "# DB_CONNECTION=postgres"
            , "# DATABASE_URL=" <> pgUrl
            ]
          DbPostgres ->
            [ "# Database backend (postgres for staging/production; sqlite for zero-config local dev)"
            , "DB_CONNECTION=postgres"
            , "DATABASE_URL=" <> pgUrl
            , "# Switch to local SQLite by uncommenting below:"
            , "# DB_CONNECTION=sqlite"
            , "# DB_DATABASE=database/database.sqlite"
            , "# DB_SQLITE_BUSY_TIMEOUT_MS=5000"
            ]
      poolMaxLine =
        case dialect of
          DbSqlite -> "DB_POOL_MAX_CONNECTIONS=2"
          DbPostgres -> "DB_POOL_MAX_CONNECTIONS=4"
   in T.unlines $
        [ "# Application identity and mode (development | test | production)"
        , "APP_ENV=development"
        , "APP_NAME=\"Haskavel\""
        , "APP_BASE_URL=http://127.0.0.1:3000"
        , ""
        , "# HTTP server and resilience limits"
        , "HTTP_HOST=127.0.0.1"
        , "PORT=3000"
        , "HTTP_REQUEST_TIMEOUT_SECONDS=30"
        , "HTTP_MAX_BODY_BYTES=1048576"
        , "SHUTDOWN_TIMEOUT_SECONDS=15"
        , "TRUST_PROXY_HEADERS=false"
        , ""
        ]
          <> dbSection
          <> [ ""
             , "# Session secret (generated via CSPRNG in .env; replace in production)"
             , "SESSION_SECRET=" <> secretHex
             , "# Private password for the single-user development Posts editor (username: editor)"
             , "DEMO_EDITOR_PASSWORD=" <> demoPassword
             , "ASSET_VERSION=dev"
             , ""
             , "# Connection pool and logging"
             , poolMaxLine
             , "DB_POOL_IDLE_SECONDS=30"
             , "LOG_LEVEL=debug"
             , ""
             , "# Starter application-specific settings"
             , "SUPPORT_EMAIL=support@example.test"
             , "POSTS_PER_PAGE=20"
             , ""
             , "# Vite frontend assets and development template settings"
             , "VITE_DEV_SERVER_URL=http://127.0.0.1:5173"
             , "VITE_MANIFEST_PATH=public/build/manifest.json"
             , "VITE_BUILD_DIR=public/build"
             , "DEV_RUNTIME_TEMPLATES=0"
             ]

renderPackageJson :: Text -> Text
renderPackageJson pkgName =
  T.unlines
    [ "{"
    , "  \"name\": \"" <> pkgName <> "\","
    , "  \"private\": true,"
    , "  \"engines\": { \"node\": \"^20.19.0 || >=22.12.0\" },"
    , "  \"license\": \"MIT\","
    , "  \"type\": \"module\","
    , "  \"scripts\": {"
    , "    \"dev\": \"vite\","
    , "    \"build\": \"vite build\","
    , "    \"typecheck\": \"vue-tsc --noEmit\""
    , "  },"
    , "  \"dependencies\": {"
    , "    \"@inertiajs/vue3\": \"^3.12.0\","
    , "    \"vue\": \"^3.5.48\""
    , "  },"
    , "  \"devDependencies\": {"
    , "    \"@vitejs/plugin-vue\": \"^6.1.2\","
    , "    \"typescript\": \"^6.0.3\","
    , "    \"vite\": \"^8.4.6\","
    , "    \"vue-tsc\": \"^3.4.4\""
    , "  }"
    , "}"
    ]

renderApplicationHs :: Text
renderApplicationHs =
  T.unlines
    [ "{-# LANGUAGE TypeOperators #-}"
    , ""
    , "module Application ("
    , "  allStarterEntityDefs,"
    , "  starterExtensionList,"
    , "  starterRegistry,"
    , "  starterExtensions,"
    , "  starterJobRegistry,"
    , "  starterScheduleRegistry,"
    , "  starterRateLimitRules,"
    , "  starterPrincipalLoader,"
    , "  starterAppMounts,"
    , "  healthRoutesMeta,"
    , "  acquireStarterAppEnv,"
    , "  acquireStarterWorkerAppEnv,"
    , "  buildStarterAppEnv,"
    , "  buildWaiApplication,"
    , "  buildWaiApplicationWithViews,"
    , "  withDemoWriteAccess,"
    , "  mkStarterWaiApp,"
    , "  mkStarterWaiAppWithViews,"
    , "  mkStarterWaiAppFromConfig,"
    , "  starterDevHooks,"
    , "  devReload,"
    , "  devReloadJson,"
    , "  devTriggerGc,"
    , "  devShutdown,"
    , "  withDevApp,"
    , "  runTinker,"
    , "  runTinkerTx,"
    , ") where"
    , ""
    , "import Config ("
    , "  StarterConfig (..),"
    , "  loadStarterConfig,"
    , "  resolveStarterAssetVersion,"
    , "  starterViteToViteConfig,"
    , " )"
    , "import Data.Aeson (Value, encode, object, (.=))"
    , "import Data.Aeson.KeyMap qualified as KM"
    , "import Data.ByteString (ByteString)"
    , "import Data.ByteString.Lazy qualified as LBS"
    , "import Data.Maybe (maybeToList)"
    , "import Data.Pool (Pool)"
    , "import Data.Proxy (Proxy (..))"
    , "import Data.Text (Text)"
    , "import Data.Text qualified as T"
    , "import Data.Text.Encoding qualified as TE"
    , "import Data.Word (Word64)"
    , "import Database.Persist (EntityDef)"
    , "import Database.Persist.Sql (SqlBackend)"
    , "import Haskavel.Auth.Policy ("
    , "  Access,"
    , "  AccessContext (..),"
    , "  PolicyError (..),"
    , "  RouteAccessLevel (..),"
    , "  assertAllRoutesDeclareAccess,"
    , " )"
    , "import Haskavel.Config ("
    , "  AppEnvMode (Development),"
    , "  CoreConfig (..),"
    , "  MailConfig (..),"
    , "  ObservabilityConfig (..),"
    , "  RateLimitConfig,"
    , "  ServerConfig (..),"
    , "  computeConfigFingerprint,"
    , "  renderConfigErrors,"
    , "  renderRedactedSummary,"
    , " )"
    , "import Haskavel.Config.Secret (Secret, eqSecretBytes, mkSecret)"
    , "import Haskavel.Core.App ("
    , "  AppEnv (..),"
    , "  AppM,"
    , "  AppResources (..),"
    , "  PrincipalLoader,"
    , "  RequestContext (..),"
    , "  WebM,"
    , "  acquireCoreResources,"
    , "  acquireExtensions,"
    , "  hoistAppMToHandler,"
    , "  hoistWebMToHandler,"
    , "  mkLazyRequestContext,"
    , " )"
    , "import Haskavel.Core.Dev ("
    , "  DevHooks (..),"
    , "  ReloadOutcome,"
    , " )"
    , "import Haskavel.Core.Dev qualified as CoreDev"
    , "import Haskavel.Core.Lifecycle ("
    , "  ResourceScope,"
    , "  withRequestTimeout,"
    , " )"
    , "import Haskavel.Data.Tx (TxM, runTxPool)"
    , "import Haskavel.Extension ("
    , "  Extension (..),"
    , "  ExtensionError,"
    , "  ExtensionRegistry,"
    , "  MountedWai (..),"
    , "  composeExtensions,"
    , " )"
    , "import Haskavel.Inertia (InertiaRuntime (..))"
    , "import Haskavel.Jobs (JobRegistry, emptyJobRegistry, registerMailSendJob)"
    , "import Haskavel.Mail (devMailPreviewMount, mailerFromConfig)"
    , "import Haskavel.Observability ("
    , "  RequestObservabilityRuntime (..),"
    , "  defaultErrorPageRenderer,"
    , "  healthzResponse,"
    , "  readyzWaiApp,"
    , "  withRequestObservabilityMiddleware,"
    , " )"
    , "import Haskavel.RateLimit ("
    , "  RateLimitRule,"
    , "  defaultApiRateLimitRule,"
    , "  defaultWebRateLimitRule,"
    , "  principalOrIpRateLimitKey,"
    , "  withRateLimitMiddleware,"
    , " )"
    , "import Haskavel.Routing ("
    , "  RouteMeta (..),"
    , "  mountSubApp,"
    , "  mountWai,"
    , "  validateMountedPrefixes,"
    , " )"
    , "import Haskavel.Schedule (ScheduleRegistry, emptyScheduleRegistry)"
    , "import Haskavel.Services ("
    , "  Clock (..),"
    , "  localDiskStorage,"
    , "  logInfo,"
    , "  systemClock,"
    , " )"
    , "import Haskavel.Views ("
    , "  ViteConfig (..),"
    , "  resolveViteRuntime,"
    , "  viteStaticAssetsMount,"
    , " )"
    , "import Haskavel.Web.Security ("
    , "  BrowserSecurityConfig (..),"
    , "  defaultBrowserSecurityConfig,"
    , "  defaultSecretAuditConfig,"
    , "  effectiveSecureCookies,"
    , "  isRequestSessionAuthenticated,"
    , "  parseTrustedProxyCidrs,"
    , "  withBrowserCsrfAndBodyLimits,"
    , "  withSecurityHeaders,"
    , " )"
    , "import Haskavel.Web.Session (withRequestSessionMemoization)"
    , "import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)"
    , "import Http.Controllers.Posts qualified as PostsController"
    , "import Models.Accounts qualified as Accounts"
    , "import Models.Attachments qualified as Attachments"
    , "import Models.Publishing qualified as Publishing"
    , "import Network.HTTP.Types (hContentType, methodGet, methodHead, status200, status403)"
    , "import Network.Wai qualified as Wai"
    , "import Network.Wai.Middleware.HttpAuth (basicAuth)"
    , "import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiRouteInventory)"
    , "import Routes.Web ("
    , "  HtmlPostsWebRoutes (..),"
    , "  PostsWebRoutes (..),"
    , "  WebRoutes (..),"
    , "  webRouteInventory,"
    , " )"
    , "import Servant.API (Get, JSON, NamedRoutes, (:<|>) (..), (:>))"
    , "import Servant.Server ("
    , "  Context (..),"
    , "  Handler,"
    , "  ServerError (..),"
    , "  ServerT,"
    , "  err401,"
    , "  err403,"
    , "  hoistServerWithContext,"
    , "  serveWithContext,"
    , " )"
    , "import Servant.Server.Generic (AsServerT)"
    , "import Views.InertiaRoot (InertiaRootViewModel (..), renderInertiaRoot)"
    , ""
    , "allStarterEntityDefs :: [EntityDef]"
    , "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs <> Attachments.entityDefs"
    , ""
    , "starterExtensionList :: [Extension]"
    , "starterExtensionList = []"
    , ""
    , "starterRegistry :: Either [ExtensionError] ExtensionRegistry"
    , "starterRegistry = composeExtensions starterExtensionList"
    , ""
    , "starterExtensions :: ExtensionRegistry"
    , "starterExtensions ="
    , "  case starterRegistry of"
    , "    Left errs -> error (\"Invalid starter extension configuration: \" <> show errs)"
    , "    Right reg -> reg"
    , ""
    , "starterJobRegistry :: JobRegistry"
    , "starterJobRegistry ="
    , "  case registerMailSendJob emptyJobRegistry of"
    , "    Left err -> error (\"Invalid starter job registry: \" <> show err)"
    , "    Right reg -> reg"
    , ""
    , "starterScheduleRegistry :: ScheduleRegistry"
    , "starterScheduleRegistry = emptyScheduleRegistry"
    , ""
    , "starterRateLimitRules :: RateLimitConfig -> (Wai.Request -> IO Text) -> [RateLimitRule]"
    , "starterRateLimitRules rlCfg keyFn ="
    , "  [ defaultApiRateLimitRule rlCfg keyFn"
    , "  , defaultWebRateLimitRule rlCfg keyFn"
    , "  ]"
    , ""
    , "starterPrincipalLoader :: Maybe (Pool SqlBackend) -> PrincipalLoader"
    , "starterPrincipalLoader mPool acctId ="
    , "  case mPool of"
    , "    Nothing -> pure Nothing"
    , "    Just pool -> do"
    , "      res <- runTxPool pool (Right @() <$> Accounts.loadPrincipalByAccountIdTx acctId)"
    , "      pure (either (\\() -> Nothing) id res)"
    , ""
    , "internalPingApp :: Wai.Application"
    , "internalPingApp req respond ="
    , "  respond $"
    , "    Wai.responseLBS"
    , "      status200"
    , "      [(hContentType, \"application/json; charset=utf-8\")]"
    , "      ( encode"
    , "          ( object"
    , "              [ \"mount\" .= (\"internal-ping\" :: Text)"
    , "              , \"pathInfo\" .= Wai.pathInfo req"
    , "              , \"rawPathInfo\" .= TE.decodeUtf8Lenient (Wai.rawPathInfo req)"
    , "              , \"rawQueryString\" .= TE.decodeUtf8Lenient (Wai.rawQueryString req)"
    , "              , \"status\" .= (\"ok\" :: Text)"
    , "              ]"
    , "          )"
    , "      )"
    , ""
    , "starterAppMounts :: [MountedWai]"
    , "starterAppMounts ="
    , "  [ mountWai [\"internal\", \"ping\"] \"internal-ping\" internalPingApp"
    , "  , viteStaticAssetsMount \"public/build\""
    , "  ]"
    , ""
    , "type RootApi ="
    , "  (Access 'PublicAccess :> \"healthz\" :> Get '[JSON] Value)"
    , "    :<|> (Access 'PublicAccess :> \"readyz\" :> Get '[JSON] Value)"
    , "    :<|> (Access 'PublicAccess :> \"api\" :> \"health\" :> Get '[JSON] Value)"
    , "    :<|> NamedRoutes WebRoutes"
    , "    :<|> NamedRoutes ApiRoutes"
    , ""
    , "healthRoutesMeta :: [RouteMeta]"
    , "healthRoutesMeta ="
    , "  [ RouteMeta \"GET\" [Left \"healthz\"] [] [\"healthz\"] \"api:json\" \"public\" Nothing Nothing Nothing"
    , "  , RouteMeta \"GET\" [Left \"readyz\"] [] [\"readyz\"] \"api:json\" \"public\" Nothing Nothing Nothing"
    , "  , RouteMeta"
    , "      \"GET\""
    , "      [Left \"api\", Left \"health\"]"
    , "      []"
    , "      [\"api\", \"health\"]"
    , "      \"api:json\""
    , "      \"public\""
    , "      Nothing"
    , "      Nothing"
    , "      Nothing"
    , "  ]"
    , ""
    , "buildStarterAppEnv :: AppResources -> IO AppEnv"
    , "buildStarterAppEnv resources = do"
    , "  storage <- localDiskStorage \"storage/app\""
    , "  mailer <- mailerFromConfig resources.coreConfig.mail systemClock resources.logger"
    , "  pure"
    , "    AppEnv"
    , "      { config = resources.coreConfig"
    , "      , dbPool = resources.dbPool"
    , "      , clock = systemClock"
    , "      , logger = resources.logger"
    , "      , mailer = mailer"
    , "      , storage = storage"
    , "      , sessionStore = resources.sessionStore"
    , "      , passwordHasher = resources.passwordHasher"
    , "      , loginThrottle = resources.loginThrottle"
    , "      , cache = resources.cache"
    , "      , rateLimiter = resources.rateLimiter"
    , "      , tracer = resources.tracer"
    , "      , metrics = resources.metrics"
    , "      , principalLoader = starterPrincipalLoader resources.dbPool"
    , "      , shutdown = resources.shutdown"
    , "      , assetVersion = resources.assetVersion"
    , "      }"
    , ""
    , "acquireStarterAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv"
    , "acquireStarterAppEnv scope cfg = do"
    , "  let viteCfg = starterViteToViteConfig cfg.vite"
    , "  viteRes <- resolveViteRuntime viteCfg"
    , "  mManifest <-"
    , "    case viteRes of"
    , "      Left err -> ioError (userError (\"Failed to load Vite manifest: \" <> show err))"
    , "      Right m -> pure m"
    , "  let resolvedAssetVer = resolveStarterAssetVersion cfg.explicitAssetVersion viteCfg mManifest"
    , "  resources <- acquireCoreResources scope cfg.core"
    , "  acquireExtensions starterExtensions cfg.core scope"
    , "  let resourcesWithVersion ="
    , "        AppResources"
    , "          { coreConfig = resources.coreConfig"
    , "          , configFingerprint = resources.configFingerprint"
    , "          , dbPool = resources.dbPool"
    , "          , sessionStore = resources.sessionStore"
    , "          , passwordHasher = resources.passwordHasher"
    , "          , loginThrottle = resources.loginThrottle"
    , "          , cache = resources.cache"
    , "          , rateLimiter = resources.rateLimiter"
    , "          , tracer = resources.tracer"
    , "          , metrics = resources.metrics"
    , "          , logger = resources.logger"
    , "          , shutdown = resources.shutdown"
    , "          , assetVersion = resolvedAssetVer"
    , "          }"
    , "  env <- buildStarterAppEnv resourcesWithVersion"
    , "  logInfo env.logger Nothing (renderRedactedSummary cfg.core)"
    , "  pure env"
    , ""
    , "acquireStarterWorkerAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv"
    , "acquireStarterWorkerAppEnv scope cfg = do"
    , "  resources <- acquireCoreResources scope cfg.core"
    , "  acquireExtensions starterExtensions cfg.core scope"
    , "  env <- buildStarterAppEnv resources"
    , "  logInfo env.logger Nothing (renderRedactedSummary cfg.core)"
    , "  pure env"
    , ""
    , "webRoutesServer ::"
    , "  PostsController.PostStore ->"
    , "  StarterViewRuntime ->"
    , "  WebRoutes (AsServerT WebM)"
    , "webRoutesServer postStore viewRt ="
    , "  WebRoutes"
    , "    { posts ="
    , "        PostsWebRoutes"
    , "          { index = PostsController.index postStore viewRt"
    , "          , create = PostsController.create"
    , "          , store = PostsController.store postStore"
    , "          , edit = PostsController.edit postStore"
    , "          , update = PostsController.update postStore"
    , "          , destroy = PostsController.destroy postStore"
    , "          }"
    , "    , htmlPosts ="
    , "        HtmlPostsWebRoutes"
    , "          { index = PostsController.htmlIndex postStore viewRt"
    , "          , create = PostsController.htmlCreate viewRt"
    , "          , store = PostsController.htmlStore postStore viewRt"
    , "          , edit = PostsController.htmlEdit postStore viewRt"
    , "          , update = PostsController.htmlUpdate postStore viewRt"
    , "          }"
    , "    }"
    , ""
    , "apiRoutesServer :: PostsController.PostStore -> ApiRoutes (AsServerT AppM)"
    , "apiRoutesServer postStore ="
    , "  ApiRoutes"
    , "    { posts ="
    , "        PostsApiRoutes"
    , "          { show = PostsController.apiShow postStore"
    , "          , patch = PostsController.apiPatch postStore"
    , "          }"
    , "    }"
    , ""
    , "buildWaiApplication ::"
    , "  AppEnv ->"
    , "  [Extension] ->"
    , "  [MountedWai] ->"
    , "  IO Wai.Application"
    , "buildWaiApplication env = buildWaiApplicationWithViews env defaultStarterViewRuntime"
    , ""
    , "buildWaiApplicationWithViews ::"
    , "  AppEnv ->"
    , "  StarterViewRuntime ->"
    , "  [Extension] ->"
    , "  [MountedWai] ->"
    , "  IO Wai.Application"
    , "buildWaiApplicationWithViews = buildWithDemoPassword Nothing"
    , ""
    , "-- The generated publishing demo has one local editor. Deployed applications"
    , "-- must supply their own account and ownership policies before enabling writes."
    , "withDemoWriteAccess :: AppEnvMode -> Maybe (Secret ByteString) -> Wai.Middleware"
    , "withDemoWriteAccess mode password app req respond ="
    , "  let path = filter (not . T.null) (Wai.pathInfo req)"
    , "      postRoute = case path of"
    , "        \"posts\" : _ -> True"
    , "        \"html\" : \"posts\" : _ -> True"
    , "        \"api\" : \"posts\" : _ -> True"
    , "        _ -> False"
    , "      safeRead = Wai.requestMethod req `elem` [methodGet, methodHead]"
    , "      editorPage = case reverse path of"
    , "        \"create\" : _ -> True"
    , "        \"edit\" : _ -> True"
    , "        _ -> False"
    , "   in if postRoute && (editorPage || not safeRead)"
    , "        then case (mode, password) of"
    , "          (Development, Just expected) ->"
    , "            basicAuth"
    , "              (\\user supplied -> pure (user == \"editor\" && eqSecretBytes expected (mkSecret supplied)))"
    , "              \"Haskavel local editor\""
    , "              app"
    , "              req"
    , "              respond"
    , "          _ -> respond (Wai.responseLBS status403 [] \"The demo editor is disabled.\")"
    , "        else app req respond"
    , ""
    , "buildWithDemoPassword ::"
    , "  Maybe (Secret ByteString) ->"
    , "  AppEnv ->"
    , "  StarterViewRuntime ->"
    , "  [Extension] ->"
    , "  [MountedWai] ->"
    , "  IO Wai.Application"
    , "buildWithDemoPassword demoPassword env viewRt extensions appMounts = do"
    , "  let extMounts = concatMap (.extRoutes) extensions"
    , "      hasBuildMount = any (\\m -> m.mountPrefix == [\"build\"]) (extMounts <> appMounts)"
    , "      viteMountList ="
    , "        if hasBuildMount"
    , "          then []"
    , "          else [viteStaticAssetsMount viewRt.viteConfig.viteBuildDir]"
    , "      hasDevMailMount = any (\\m -> m.mountPrefix == [\"_dev\", \"mail\"]) (extMounts <> appMounts)"
    , "      devMailMountList ="
    , "        if hasDevMailMount"
    , "          then []"
    , "          else maybeToList (devMailPreviewMount env.config.appEnv env.config.mail.mailCaptureDir)"
    , "      allMounts = extMounts <> appMounts <> viteMountList <> devMailMountList"
    , "      servantRoutes = healthRoutesMeta <> webRouteInventory <> apiRouteInventory"
    , "  case assertAllRoutesDeclareAccess servantRoutes of"
    , "    Left errs -> ioError (userError (T.unpack (T.unlines errs)))"
    , "    Right () -> pure ()"
    , "  case validateMountedPrefixes allMounts servantRoutes of"
    , "    Left errs -> ioError (userError (T.unpack (T.unlines errs)))"
    , "    Right () -> pure ()"
    , "  postStore <- PostsController.newStarterPostStore"
    , "  startedMonoNsec <- env.clock.monotonicNsec"
    , "  let trustedCidrs ="
    , "        either (const []) id (parseTrustedProxyCidrs env.config.server.trustedProxyCidrs)"
    , "      isRequestAuthenticated :: Wai.Request -> IO Bool"
    , "      isRequestAuthenticated = isRequestSessionAuthenticated env.config env.sessionStore"
    , "      baseAuditCfg = defaultSecretAuditConfig env.config"
    , "      secCfg ="
    , "        defaultBrowserSecurityConfig"
    , "          env.config"
    , "          trustedCidrs"
    , "          env.sessionStore"
    , "          env.logger"
    , "          isRequestAuthenticated"
    , "      rlKeyFn = principalOrIpRateLimitKey env.config env.sessionStore trustedCidrs"
    , "      rlRules = starterRateLimitRules env.config.rateLimit rlKeyFn"
    , "      obsRuntime ="
    , "        RequestObservabilityRuntime"
    , "          { obsAppEnv = env.config.appEnv"
    , "          , obsConfig = env.config.observability"
    , "          , obsClock = env.clock"
    , "          , obsLogger = env.logger"
    , "          , obsTracer = env.tracer"
    , "          , obsMetrics = env.metrics"
    , "          , obsSecretAudit = baseAuditCfg"
    , "          , obsErrorRenderer = defaultErrorPageRenderer env.config.appName"
    , "          }"
    , "      healthzHandler :: Handler Value"
    , "      healthzHandler = pure (object [\"status\" .= (\"ok\" :: Text), \"app\" .= env.config.appName])"
    , "      readyzHandler :: Handler Value"
    , "      readyzHandler = pure (object [\"status\" .= (\"ready\" :: Text), \"app\" .= env.config.appName])"
    , "      apiHealthHandler :: Handler Value"
    , "      apiHealthHandler = pure (object [\"status\" .= (\"ok\" :: Text)])"
    , "      renderShell pageVal mComp ="
    , "        renderInertiaRoot"
    , "          InertiaRootViewModel"
    , "            { pageTitle = env.config.appName"
    , "            , viteConfig = viewRt.viteConfig"
    , "            , viteManifest = viewRt.viteManifest"
    , "            , encodedPageJson = encode pageVal"
    , "            , companionHtml = mComp"
    , "            }"
    , "      mkAccessContext :: RequestContext -> AccessContext"
    , "      mkAccessContext reqCtx ="
    , "        AccessContext"
    , "          { accessPrincipal = reqCtx.principal"
    , "          , accessRenderError = \\_req _level policyErr ->"
    , "              case policyErr of"
    , "                PolicyUnauthenticated _ ->"
    , "                  pure (err401 {errBody = \"{\\\"error\\\":\\\"Unauthenticated\\\"}\"})"
    , "                PolicyForbidden _ _ ->"
    , "                  pure (err403 {errBody = \"{\\\"error\\\":\\\"Forbidden\\\"}\"})"
    , "          }"
    , "      primaryServantApp :: Wai.Application"
    , "      primaryServantApp req respond"
    , "        | (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)"
    , "            && Wai.pathInfo req == [\"healthz\"] = do"
    , "            nowMono <- env.clock.monotonicNsec"
    , "            let uptimeSecs :: Double"
    , "                uptimeSecs ="
    , "                  if nowMono >= startedMonoNsec"
    , "                    then fromIntegral (nowMono - startedMonoNsec) / 1_000_000_000.0"
    , "                    else 0.0"
    , "                fullResp = healthzResponse env.config.observability.obsServiceName uptimeSecs"
    , "            if Wai.requestMethod req == methodHead"
    , "              then"
    , "                respond (Wai.responseLBS (Wai.responseStatus fullResp) (Wai.responseHeaders fullResp) LBS.empty)"
    , "              else respond fullResp"
    , "        | (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)"
    , "            && Wai.pathInfo req == [\"readyz\"] ="
    , "            readyzWaiApp env.config.observability env.clock env.shutdown env.dbPool req respond"
    , "        | Wai.requestMethod req == methodGet && Wai.pathInfo req == [\"api\", \"health\"] ="
    , "            respond $"
    , "              Wai.responseLBS"
    , "                status200"
    , "                [(hContentType, \"application/json; charset=utf-8\")]"
    , "                (encode (object [\"status\" .= (\"ok\" :: Text)]))"
    , "        | otherwise = do"
    , "            reqCtx <- mkLazyRequestContext env req"
    , "            let secureC = effectiveSecureCookies env.config.appEnv reqCtx.isHttpsRequest"
    , "                runtime ="
    , "                  InertiaRuntime"
    , "                    { assetVersion = env.assetVersion"
    , "                    , appEnvMode = env.config.appEnv"
    , "                    , sessionHandle = reqCtx.sessionHandle"
    , "                    , csrfToken = reqCtx.csrfToken"
    , "                    , principal = reqCtx.principal"
    , "                    , extraSharedProps = const (pure KM.empty)"
    , "                    , secureCookies = secureC"
    , "                    , secretAudit = Nothing"
    , "                    , htmlCompanionShell = const (pure Nothing)"
    , "                    , renderRootShell = renderShell"
    , "                    , ssrRender = Nothing"
    , "                    }"
    , "                accessCtx = mkAccessContext reqCtx"
    , "                ctx = runtime :. accessCtx :. EmptyContext"
    , "                ctxProxy = Proxy :: Proxy '[InertiaRuntime, AccessContext]"
    , "                webServer :: ServerT (NamedRoutes WebRoutes) Handler"
    , "                webServer ="
    , "                  hoistServerWithContext"
    , "                    (Proxy @(NamedRoutes WebRoutes))"
    , "                    ctxProxy"
    , "                    (hoistWebMToHandler env reqCtx)"
    , "                    (webRoutesServer postStore viewRt)"
    , "                apiServer :: ServerT (NamedRoutes ApiRoutes) Handler"
    , "                apiServer ="
    , "                  hoistServerWithContext"
    , "                    (Proxy @(NamedRoutes ApiRoutes))"
    , "                    ctxProxy"
    , "                    (hoistAppMToHandler env)"
    , "                    (apiRoutesServer postStore)"
    , "                rootServer ="
    , "                  healthzHandler"
    , "                    :<|> readyzHandler"
    , "                    :<|> apiHealthHandler"
    , "                    :<|> webServer"
    , "                    :<|> apiServer"
    , "            serveWithContext (Proxy @RootApi) ctx rootServer req respond"
    , "  pure"
    , "    $ withRequestSessionMemoization"
    , "      . withSecurityHeaders secCfg.securityHeaders secCfg.isRequestAuthed"
    , "      . withRequestObservabilityMiddleware obsRuntime"
    , "      . withRateLimitMiddleware env.rateLimiter env.clock env.logger rlRules"
    , "      . withBrowserCsrfAndBodyLimits secCfg"
    , "      . withRequestTimeout env.config.server.requestTimeout env.logger"
    , "    $ mountSubApp allMounts (withDemoWriteAccess env.config.appEnv demoPassword primaryServantApp)"
    , ""
    , "mkStarterWaiApp :: AppEnv -> IO Wai.Application"
    , "mkStarterWaiApp env = buildWaiApplication env starterExtensionList starterAppMounts"
    , ""
    , "mkStarterWaiAppWithViews :: AppEnv -> StarterViewRuntime -> IO Wai.Application"
    , "mkStarterWaiAppWithViews env viewRt ="
    , "  let nonBuildMounts = filter (\\m -> m.mountPrefix /= [\"build\"]) starterAppMounts"
    , "   in buildWaiApplicationWithViews env viewRt starterExtensionList nonBuildMounts"
    , ""
    , "mkStarterWaiAppFromConfig :: AppEnv -> StarterConfig -> IO Wai.Application"
    , "mkStarterWaiAppFromConfig env cfg = do"
    , "  let viteCfg = starterViteToViteConfig cfg.vite"
    , "  viteRes <- resolveViteRuntime viteCfg"
    , "  mManifest <-"
    , "    case viteRes of"
    , "      Left err -> ioError (userError (\"Failed to load Vite manifest: \" <> show err))"
    , "      Right m -> pure m"
    , "  let viewRt ="
    , "        StarterViewRuntime"
    , "          { viteConfig = viteCfg"
    , "          , viteManifest = mManifest"
    , "          , devRuntimeTemplates = cfg.devRuntimeTemplates"
    , "          , runtimeEditTemplatePath = \"resources/views/posts/edit-runtime.hamlet\""
    , "          , postsPerPage = cfg.postsPerPage"
    , "          }"
    , "  let nonBuildMounts = filter (\\m -> m.mountPrefix /= [\"build\"]) starterAppMounts"
    , "  buildWithDemoPassword cfg.demoEditorPassword env viewRt starterExtensionList nonBuildMounts"
    , ""
    , "starterDevHooks :: DevHooks"
    , "starterDevHooks ="
    , "  DevHooks"
    , "    { devLoadCoreConfig = do"
    , "        res <- loadStarterConfig starterExtensions"
    , "        case res of"
    , "          Right starterCfg -> pure starterCfg.core"
    , "          Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))"
    , "    , devConfigFingerprint = computeConfigFingerprint"
    , "    , devEntityDefs = allStarterEntityDefs"
    , "    , devAcquireResources = \\scope coreCfg -> do"
    , "        resources <- acquireCoreResources scope coreCfg"
    , "        acquireExtensions starterExtensions coreCfg scope"
    , "        pure resources"
    , "    , devBuildAppEnv = buildStarterAppEnv"
    , "    , devBuildWaiApp = \\env -> do"
    , "        res <- loadStarterConfig starterExtensions"
    , "        case res of"
    , "          Right starterCfg -> mkStarterWaiAppFromConfig env starterCfg"
    , "          Left errs -> ioError (userError (T.unpack (renderConfigErrors errs)))"
    , "    , devDrainTimeoutUs = 5_000_000"
    , "    }"
    , ""
    , "devReload :: IO ReloadOutcome"
    , "devReload = CoreDev.devReload starterDevHooks"
    , ""
    , "devReloadJson :: IO ()"
    , "devReloadJson = CoreDev.devReloadJson starterDevHooks"
    , ""
    , "devTriggerGc :: IO Word64"
    , "devTriggerGc = CoreDev.devTriggerGc"
    , ""
    , "devShutdown :: IO ()"
    , "devShutdown = CoreDev.devShutdown"
    , ""
    , "withDevApp :: (AppEnv -> IO a) -> IO a"
    , "withDevApp = CoreDev.withDevApp starterDevHooks"
    , ""
    , "runTinker :: AppM a -> IO a"
    , "runTinker = CoreDev.runTinker starterDevHooks"
    , ""
    , "runTinkerTx :: TxM a -> IO a"
    , "runTinkerTx = CoreDev.runTinkerTx starterDevHooks"
    ]

renderCliMainHs :: Text
renderCliMainHs =
  T.unlines
    [ "module Main (main) where"
    , ""
    , "import Application ("
    , "  acquireStarterWorkerAppEnv,"
    , "  allStarterEntityDefs,"
    , "  healthRoutesMeta,"
    , "  starterAppMounts,"
    , "  starterExtensionList,"
    , "  starterExtensions,"
    , "  starterJobRegistry,"
    , "  starterScheduleRegistry,"
    , " )"
    , "import Config (StarterConfig (..), loadStarterConfig)"
    , "import Control.Exception (throwIO)"
    , "import Data.Foldable (foldlM)"
    , "import Data.Text (Text)"
    , "import Data.Text qualified as T"
    , "import Data.Text.IO qualified as TIO"
    , "import Haskavel.Auth.Policy (assertAllRoutesDeclareAccess)"
    , "import Haskavel.Cli.Command ("
    , "  ContractGenConfig (..),"
    , "  MigrateCliConfig (..),"
    , "  QueueCliConfig (..),"
    , "  ScheduleCliConfig (..),"
    , "  contractGenerateCommand,"
    , "  dispatchCli,"
    , "  emptyCommandRegistry,"
    , "  migrationCommands,"
    , "  queueCommands,"
    , "  registerCommand,"
    , "  registerExtensionCommands,"
    , "  routeListCommand,"
    , "  scheduleCommands,"
    , " )"
    , "import Haskavel.Config (CoreConfig (..), renderConfigErrors)"
    , "import Haskavel.Core.App (AppEnv)"
    , "import Haskavel.Core.Lifecycle (ResourceScope)"
    , "import Haskavel.Data.Migrations ("
    , "  MigrationConfig (..),"
    , "  MigrationError (..),"
    , "  MigrationSource (..),"
    , "  defaultMigrationConfig,"
    , "  withExtensionMigrations,"
    , " )"
    , "import Haskavel.Extension (Extension (..))"
    , "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)"
    , "import Routes.Api (apiRouteInventory)"
    , "import Routes.Web (starterPageRegistry, webRouteInventory)"
    , "import System.Environment (getArgs)"
    , "import System.Exit (ExitCode (..), exitWith)"
    , "import System.FilePath (normalise, (</>))"
    , "import System.IO (stderr)"
    , ""
    , "loadAppMigrationConfig :: FilePath -> IO MigrationConfig"
    , "loadAppMigrationConfig migrationsDir = do"
    , "  loaded <- loadStarterConfig starterExtensions"
    , "  case loaded of"
    , "    Left errs -> throwIO (InvalidMigrationConfig (renderConfigErrors errs))"
    , "    Right cfg -> do"
    , "      let base = defaultMigrationConfig cfg.core.databaseUrl"
    , "      pure $"
    , "        withExtensionMigrations"
    , "          starterExtensions"
    , "          MigrationConfig"
    , "            { databaseUrl = base.databaseUrl"
    , "            , migrationSources = [MigrationDirectory migrationsDir]"
    , "            , targetSchema = base.targetSchema"
    , "            , lockTimeoutMs = base.lockTimeoutMs"
    , "            }"
    , ""
    , "loadAppWorkerAppEnv :: ResourceScope -> IO (Either Text AppEnv)"
    , "loadAppWorkerAppEnv scope = do"
    , "  loaded <- loadStarterConfig starterExtensions"
    , "  case loaded of"
    , "    Left errs -> pure (Left (renderConfigErrors errs))"
    , "    Right cfg -> Right <$> acquireStarterWorkerAppEnv scope cfg"
    , ""
    , "main :: IO ()"
    , "main = do"
    , "  args <- map T.pack <$> getArgs"
    , "  let appRoot = \".\""
    , "      allRoutes = webRouteInventory <> apiRouteInventory"
    , "      allDeclaredRoutes = healthRoutesMeta <> allRoutes"
    , "      allMounts = concatMap (.extRoutes) starterExtensionList <> starterAppMounts"
    , "  case assertAllRoutesDeclareAccess allDeclaredRoutes of"
    , "    Left errs -> do"
    , "      TIO.hPutStrLn stderr (T.unlines errs)"
    , "      exitWith (ExitFailure 1)"
    , "    Right () -> pure ()"
    , "  let genCfg ="
    , "        ContractGenConfig"
    , "          { cgProjectRoot = appRoot"
    , "          , cgDefaultOutDir = appRoot </> \"resources\" </> \"js\" </> \"generated\""
    , "          , cgRoutes = allRoutes"
    , "          , cgPageRegistry = starterPageRegistry"
    , "          , cgExtraDecls = starterExtraDecls"
    , "          , cgManualContracts = starterManualContracts"
    , "          }"
    , "      migrationsDir = normalise (appRoot </> \"database\" </> \"migrations\")"
    , "      migCliCfg ="
    , "        MigrateCliConfig"
    , "          { loadMigrationConfig = loadAppMigrationConfig migrationsDir"
    , "          , appEntityDefs = allStarterEntityDefs"
    , "          , extraFrameworkTables = []"
    , "          , defaultMigrationsDir = migrationsDir"
    , "          }"
    , "      queueCliCfg ="
    , "        QueueCliConfig"
    , "          { qccLoadAppEnv = loadAppWorkerAppEnv"
    , "          , qccJobRegistry = starterJobRegistry"
    , "          }"
    , "      scheduleCliCfg ="
    , "        ScheduleCliConfig"
    , "          { sccLoadAppEnv = loadAppWorkerAppEnv"
    , "          , sccRegistry = starterScheduleRegistry"
    , "          }"
    , "      builtIns ="
    , "        [ routeListCommand allDeclaredRoutes allMounts"
    , "        , contractGenerateCommand genCfg"
    , "        ]"
    , "          <> migrationCommands migCliCfg"
    , "          <> queueCommands queueCliCfg"
    , "          <> scheduleCommands scheduleCliCfg"
    , "      regResult ="
    , "        foldlM (flip registerCommand) emptyCommandRegistry builtIns"
    , "          >>= registerExtensionCommands starterExtensionList"
    , "  case regResult of"
    , "    Left err -> do"
    , "      TIO.hPutStrLn stderr (\"Failed to build project CLI command registry: \" <> err)"
    , "      exitWith (ExitFailure 1)"
    , "    Right registry -> do"
    , "      rc <- dispatchCli registry args"
    , "      exitWith rc"
    ]

renderTestMainHs :: Text
renderTestMainHs =
  T.unlines
    [ "module Main (main) where"
    , ""
    , "import Feature.SmokeSpec qualified as SmokeSpec"
    , "import Test.Hspec (hspec)"
    , ""
    , "main :: IO ()"
    , "main = hspec SmokeSpec.spec"
    ]

renderSmokeSpecHs :: Text
renderSmokeSpecHs =
  T.unlines
    [ "module Feature.SmokeSpec (spec) where"
    , ""
    , "import Application (buildWaiApplication, starterAppMounts, withDemoWriteAccess)"
    , "import Data.Either (isRight)"
    , "import Database.Seeders.Starter (SeedSummary (..), seedStarterData)"
    , "import Domain.Posts (mkPostTitle, unPostTitle)"
    , "import Haskavel.Config (AppEnvMode (..))"
    , "import Haskavel.Config.Secret (mkSecret)"
    , "import Haskavel.Core.App (AppEnv (..), runAppM)"
    , "import Haskavel.Data (OffsetPage (..), defaultOffsetParams)"
    , "import Haskavel.Data.Tx (runTxPool, transaction_)"
    , "import Haskavel.Services (Clock (..))"
    , "import Haskavel.Test ("
    , "  TestDbEnv (..),"
    , "  defaultSqliteTestConfig,"
    , "  mkTestAppEnv,"
    , "  withSqliteTestDb,"
    , " )"
    , "import Models.Publishing (listPostsOffset, postsSearchTitleScope)"
    , "import Network.HTTP.Types (methodGet, methodPost, mkStatus, status200, status401, status403)"
    , "import Network.Wai qualified as Wai"
    , "import Network.Wai.Test ("
    , "  SRequest (..),"
    , "  SResponse (..),"
    , "  defaultRequest,"
    , "  runSession,"
    , "  setPath,"
    , "  srequest,"
    , " )"
    , "import Routes.Web (starterPageRegistry)"
    , "import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)"
    , ""
    , "spec :: Spec"
    , "spec = describe \"Scaffolded Application Smoke\" $ do"
    , "  it \"requires the local editor credential for demo mutations and disables them outside development\" $ do"
    , "    let next _ respond = respond (Wai.responseLBS status200 [] \"\")"
    , "        probe method mode credential headers path = do"
    , "          let req ="
    , "                (setPath defaultRequest path)"
    , "                  { Wai.requestMethod = method"
    , "                  , Wai.requestHeaders = headers"
    , "                  }"
    , "          simpleStatus"
    , "            <$> runSession (srequest (SRequest req \"\")) (withDemoWriteAccess mode credential next)"
    , "        password = Just (mkSecret \"test\")"
    , "        editor = [(\"Authorization\", \"Basic ZWRpdG9yOnRlc3Q=\")]"
    , "        other = [(\"Authorization\", \"Basic b3RoZXI6dGVzdA==\")]"
    , "    probe methodPost Development password [] \"/posts\" `shouldReturn` status401"
    , "    probe methodPost Development password other \"/api/posts/1\" `shouldReturn` status401"
    , "    probe methodPost Development password editor \"/html/posts\" `shouldReturn` status200"
    , "    probe methodPost Production password editor \"/posts/1\" `shouldReturn` status403"
    , "    probe methodPost Development Nothing [] \"/html/posts\" `shouldReturn` status403"
    , "    probe methodGet Development password [] \"/html/posts/create/\" `shouldReturn` status401"
    , "    probe methodGet Development password [] \"/html/posts/1/edit/\" `shouldReturn` status401"
    , "    probe methodGet Development password [] \"/posts/create/\" `shouldReturn` status401"
    , "    probe methodGet Development password editor \"/html/posts/create/\" `shouldReturn` status200"
    , "    probe methodGet Production password editor \"/html/posts/1/edit/\" `shouldReturn` status403"
    , "    probe methodGet Development password [] \"/html/posts/\" `shouldReturn` status200"
    , ""
    , "  it \"validates domain post titles and Inertia page registry\" $ do"
    , "    fmap unPostTitle (mkPostTitle \"Hello Haskavel\") `shouldBe` Right \"Hello Haskavel\""
    , "    starterPageRegistry `shouldSatisfy` isRight"
    , ""
    , "  it \"serves GET /healthz with HTTP 200 and security headers, and enforces CSRF 419\" $ do"
    , "    (env, _) <- mkTestAppEnv"
    , "    app <- buildWaiApplication env [] starterAppMounts"
    , "    resp <-"
    , "      runSession"
    , "        ( srequest"
    , "            SRequest"
    , "              { simpleRequest = (setPath defaultRequest \"/healthz\") {Wai.requestMethod = methodGet}"
    , "              , simpleRequestBody = \"\""
    , "              }"
    , "        )"
    , "        app"
    , "    simpleStatus resp `shouldBe` status200"
    , "    lookup \"X-Content-Type-Options\" (simpleHeaders resp) `shouldBe` Just \"nosniff\""
    , "    lookup \"X-Frame-Options\" (simpleHeaders resp) `shouldBe` Just \"DENY\""
    , "    lookup \"Referrer-Policy\" (simpleHeaders resp) `shouldBe` Just \"strict-origin-when-cross-origin\""
    , "    csrfResp <-"
    , "      runSession"
    , "        ( srequest"
    , "            SRequest"
    , "              { simpleRequest = (setPath defaultRequest \"/posts\") {Wai.requestMethod = methodPost}"
    , "              , simpleRequestBody = \"{}\""
    , "              }"
    , "        )"
    , "        app"
    , "    simpleStatus csrfResp `shouldBe` mkStatus 419 \"Page Expired\""
    , "    lookup \"X-Content-Type-Options\" (simpleHeaders csrfResp) `shouldBe` Just \"nosniff\""
    , ""
    , "  it \"migrates, searches seeded SQLite with literal wildcards, and serves GET /readyz\" $ do"
    , "    cfg <- defaultSqliteTestConfig"
    , "    withSqliteTestDb cfg $ \\tenv -> do"
    , "      now <- tenv.appEnv.clock.nowUtc"
    , "      seedRes <- runTxPool tenv.dbPool (Right @String <$> seedStarterData now)"
    , "      seedRes `shouldBe` Right (SeedSummary 2 0 2 0)"
    , "      let countMatches needle ="
    , "            length . (.items)"
    , "              <$> runAppM"
    , "                tenv.appEnv"
    , "                (transaction_ (listPostsOffset [postsSearchTitleScope needle] defaultOffsetParams))"
    , "      countMatches \"HASKAVEL\" `shouldReturn` 1"
    , "      traverse countMatches [\"%\", \"_\", \"\\\\\"] `shouldReturn` [0, 0, 0]"
    , "      app <- buildWaiApplication tenv.appEnv [] starterAppMounts"
    , "      readyResp <-"
    , "        runSession"
    , "          ( srequest"
    , "              SRequest"
    , "                { simpleRequest = (setPath defaultRequest \"/readyz\") {Wai.requestMethod = methodGet}"
    , "                , simpleRequestBody = \"\""
    , "                }"
    , "          )"
    , "          app"
    , "      simpleStatus readyResp `shouldBe` status200"
    ]
