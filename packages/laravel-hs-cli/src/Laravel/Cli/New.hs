module Laravel.Cli.New (
  NewOptions (..),
  NewProjectResult (..),
  isValidCabalPackageName,
  derivePackageNameFromPath,
  parseNewOptions,
  newUsageText,
  renderCabalFile,
  renderCabalProjectStandalone,
  renderCabalProjectWithFramework,
  runNewCommand,
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Char (isAsciiLower, isDigit, toLower)
import Data.Foldable (for_)
import Data.List (sort)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Laravel.Cli.New.Templates (staticStarterFiles)
import Laravel.Cli.Skills (starterSkillFiles)
import System.Directory (
  canonicalizePath,
  createDirectoryIfMissing,
  doesDirectoryExist,
  doesFileExist,
  listDirectory,
 )
import System.Exit (ExitCode (..))
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))
import System.IO (hFlush, stderr)

data NewOptions = NewOptions
  { newTargetDir :: !FilePath
  , newPackageName :: !(Maybe Text)
  , newFrameworkPath :: !(Maybe FilePath)
  , newForce :: !Bool
  , newJson :: !Bool
  , newHelp :: !Bool
  }
  deriving stock (Eq, Show)

data NewProjectResult = NewProjectResult
  { resTargetDir :: !FilePath
  , resPackageName :: !Text
  , resCreatedFiles :: ![Text]
  }
  deriving stock (Eq, Show)

instance ToJSON NewProjectResult where
  toJSON r =
    object
      [ "createdCount" .= length r.resCreatedFiles
      , "createdFiles" .= r.resCreatedFiles
      , "packageName" .= r.resPackageName
      , "schemaVersion" .= schemaVersion
      , "targetDir" .= T.pack r.resTargetDir
      ]

newUsageText :: Text
newUsageText =
  T.unlines
    [ "Usage: laravel-hs new <target-dir> [OPTIONS]"
    , ""
    , "Options:"
    , "  --name <cabal-pkg-name>         Cabal package name (default: hyphenated basename)"
    , "  --framework-path <repo-root>    Pin local packages/laravel-hs-* and copy freeze constraints"
    , "  --force                         Allow writing into an existing non-empty directory"
    , "  --json                          Emit schemaVersion: 1 manifest of created files to stdout"
    , "  -h, --help                      Show this help message"
    ]

reservedPackageNames :: Set Text
reservedPackageNames =
  Set.fromList
    [ "base"
    , "main"
    , "laravel-hs"
    , "laravel-hs-core"
    , "laravel-hs-cli"
    , "laravel-hs-inertia"
    , "laravel-hs-test"
    , "laravel-hs-driver-s3"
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

parseNewOptions :: [Text] -> Either Text NewOptions
parseNewOptions = go Nothing Nothing Nothing False False False
  where
    go mTarget mName mFw force asJson help []
      | help = Right (NewOptions "" mName mFw force asJson True)
      | otherwise =
          case mTarget of
            Nothing ->
              Left
                "Usage: laravel-hs new <target-dir> [--name <cabal-pkg-name>] [--framework-path <repo-root>] [--force] [--json]"
            Just t -> Right (NewOptions t mName mFw force asJson False)
    go mTarget mName mFw force asJson _ ("--help" : rest) =
      go mTarget mName mFw force asJson True rest
    go mTarget mName mFw force asJson _ ("-h" : rest) =
      go mTarget mName mFw force asJson True rest
    go mTarget _ mFw force asJson help ("--name" : val : rest) =
      go mTarget (Just val) mFw force asJson help rest
    go _ _ _ _ _ _ ["--name"] =
      Left "--name requires a Cabal package name"
    go mTarget mName _ force asJson help ("--framework-path" : val : rest) =
      go mTarget mName (Just (T.unpack val)) force asJson help rest
    go _ _ _ _ _ _ ["--framework-path"] =
      Left "--framework-path requires a repository path"
    go mTarget mName mFw _ asJson help ("--force" : rest) =
      go mTarget mName mFw True asJson help rest
    go mTarget mName mFw force _ help ("--json" : rest) =
      go mTarget mName mFw force True help rest
    go mTarget mName mFw force asJson help (arg : rest)
      | Just val <- T.stripPrefix "--name=" arg =
          go mTarget (Just val) mFw force asJson help rest
      | Just val <- T.stripPrefix "--framework-path=" arg =
          go mTarget mName (Just (T.unpack val)) force asJson help rest
      | "-" `T.isPrefixOf` arg =
          Left ("Unknown option for new: " <> arg)
      | Nothing <- mTarget =
          go (Just (T.unpack arg)) mName mFw force asJson help rest
      | otherwise =
          Left ("Unexpected extra argument for new: " <> arg)

requiredFrameworkSubdirs :: [FilePath]
requiredFrameworkSubdirs =
  [ "packages/laravel-hs-core"
  , "packages/laravel-hs-inertia"
  , "packages/laravel-hs-test"
  , "packages/laravel-hs-cli"
  ]

runNewCommand :: NewOptions -> IO ExitCode
runNewCommand opts = do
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
                      let (cabalProjContent, mFreezeContent) =
                            case mFwInfo of
                              Nothing -> (renderCabalProjectStandalone pkgName, Nothing)
                              Just (absFwRoot, mFreeze) ->
                                (renderCabalProjectWithFramework pkgName absFwRoot, mFreeze)
                          cabalRelPath = T.unpack pkgName <> ".cabal"
                          dynamicFiles :: [(FilePath, Text)]
                          dynamicFiles =
                            [ ("cabal.project", cabalProjContent)
                            , (cabalRelPath, renderCabalFile pkgName)
                            , ("hie.yaml", renderHieYaml pkgName)
                            , (".gitignore", renderGitignore)
                            , ("package.json", renderPackageJson pkgName)
                            , ("app/Application.hs", renderApplicationHs)
                            , ("app/Jobs/.gitkeep", "")
                            , ("cmd/CliMain.hs", renderCliMainHs)
                            , ("test/Main.hs", renderTestMainHs)
                            , ("test/Feature/SmokeSpec.hs", renderSmokeSpecHs)
                            ]
                              <> maybe [] (\frz -> [("cabal.project.freeze", frz)]) mFreezeContent
                          allFiles =
                            dynamicFiles
                              <> staticStarterFiles
                              <> starterSkillFiles
                      for_ allFiles $ \(relPath, content) -> do
                        let destPath = absTarget </> relPath
                        createDirectoryIfMissing True (takeDirectory destPath)
                        TIO.writeFile destPath content
                      let createdSorted = sort (map (T.pack . fst) allFiles)
                          result =
                            NewProjectResult
                              { resTargetDir = absTarget
                              , resPackageName = pkgName
                              , resCreatedFiles = createdSorted
                              }
                      if opts.newJson
                        then writeCanonicalJson result
                        else do
                          TIO.hPutStrLn
                            stderr
                            ( "Created Laravel Haskell project '"
                                <> pkgName
                                <> "' in "
                                <> T.pack absTarget
                                <> " ("
                                <> T.pack (show (length createdSorted))
                                <> " files)."
                            )
                          TIO.hPutStrLn stderr "Next steps:"
                          TIO.hPutStrLn stderr ("  cd " <> T.pack absTarget)
                          TIO.hPutStrLn stderr "  cp .env.example .env"
                          TIO.hPutStrLn stderr "  npm install"
                          TIO.hPutStrLn stderr "  laravel-hs migrate"
                          TIO.hPutStrLn stderr "  laravel-hs dev"
                          hFlush stderr
                      pure ExitSuccess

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
    , "  " <> T.pack (absFwRoot </> "packages" </> "laravel-hs-core")
    , "  " <> T.pack (absFwRoot </> "packages" </> "laravel-hs-inertia")
    , "  " <> T.pack (absFwRoot </> "packages" </> "laravel-hs-test")
    , "  " <> T.pack (absFwRoot </> "packages" </> "laravel-hs-cli")
    , ""
    , "with-compiler: ghc-9.10.3"
    , "index-state: 2026-12-04T01:29:38Z"
    , ""
    , "tests: True"
    , "benchmarks: False"
    , "optimization: 1"
    , ""
    , "package laravel-hs-core"
    , "  optimization: False"
    , ""
    , "package laravel-hs-inertia"
    , "  optimization: False"
    , ""
    , "package laravel-hs-test"
    , "  optimization: False"
    , ""
    , "package laravel-hs-cli"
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
    , "with-compiler: ghc-9.10.3"
    , "index-state: 2026-12-04T01:29:38Z"
    , ""
    , "tests: True"
    , "benchmarks: False"
    , "optimization: 1"
    , ""
    , "source-repository-package"
    , "  type: git"
    , "  location: https://github.com/laravel-haskell/laravel-haskell.git"
    , "  tag: v0.1.0.0"
    , "  subdir:"
    , "    packages/laravel-hs-core"
    , "    packages/laravel-hs-inertia"
    , "    packages/laravel-hs-test"
    , "    packages/laravel-hs-cli"
    , ""
    , "package " <> pkgName
    , "  optimization: False"
    ]

renderCabalFile :: Text -> Text
renderCabalFile pkgName =
  T.unlines
    [ "cabal-version: 3.4"
    , "name:          " <> pkgName
    , "version:       0.1.0.0"
    , "synopsis:      Laravel Haskell full-stack application"
    , "description:   Laravel-shaped Haskell application with typed Servant routes, Inertia v3 + Vue 3, Hamlet companion views, and SQL migrations."
    , "category:      Web"
    , "license:       MIT"
    , "license-file:  LICENSE"
    , "author:        Application Author"
    , "maintainer:    author@example.test"
    , "build-type:    Simple"
    , "extra-source-files:"
    , "  .env.example"
    , "  database/migrations/*.sql"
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
    , "    Models.Publishing"
    , "    Policies.Post"
    , "    Routes.Api"
    , "    Routes.Web"
    , "    Views.InertiaRoot"
    , "    Views.Posts"
    , "    Views.Routes"
    , "  build-depends:"
    , "    , aeson                 >= 2.2  && < 2.4"
    , "    , base                  >= 4.18 && < 5"
    , "    , blaze-html            >= 0.9  && < 0.10"
    , "    , blaze-markup          >= 0.8  && < 0.9"
    , "    , bytestring            >= 0.11 && < 1.13"
    , "    , containers            >= 0.6  && < 0.8"
    , "    , esqueleto             >= 3.5  && < 3.8"
    , "    , http-api-data         >= 0.5  && < 0.7"
    , "    , http-types            >= 0.12 && < 0.13"
    , "    , laravel-hs-core       >= 0.1  && < 0.2"
    , "    , laravel-hs-inertia    >= 0.1  && < 0.2"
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
    , ""
    , "executable " <> pkgName
    , "  import:         shared-opts"
    , "  hs-source-dirs: cmd"
    , "  main-is:        Main.hs"
    , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N -T\""
    , "  build-depends:"
    , "    , " <> pkgName
    , "    , base            >= 4.18 && < 5"
    , "    , laravel-hs-core >= 0.1  && < 0.2"
    , ""
    , "executable " <> pkgName <> "-cli"
    , "  import:         shared-opts"
    , "  hs-source-dirs: cmd"
    , "  main-is:        CliMain.hs"
    , "  ghc-options:    -threaded -rtsopts \"-with-rtsopts=-N\""
    , "  build-depends:"
    , "    , " <> pkgName
    , "    , base               >= 4.18 && < 5"
    , "    , filepath           >= 1.4  && < 1.6"
    , "    , laravel-hs-cli     >= 0.1  && < 0.2"
    , "    , laravel-hs-core    >= 0.1  && < 0.2"
    , "    , laravel-hs-inertia >= 0.1  && < 0.2"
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
    , "    , base            >= 4.18 && < 5"
    , "    , hspec           >= 2.11 && < 2.13"
    , "    , http-types      >= 0.12 && < 0.13"
    , "    , laravel-hs-core >= 0.1  && < 0.2"
    , "    , laravel-hs-test >= 0.1  && < 0.2"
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
    , "*.swp"
    , "*~"
    , ".DS_Store"
    ]

renderPackageJson :: Text -> Text
renderPackageJson pkgName =
  T.unlines
    [ "{"
    , "  \"name\": \"" <> pkgName <> "\","
    , "  \"private\": true,"
    , "  \"license\": \"MIT\","
    , "  \"type\": \"module\","
    , "  \"scripts\": {"
    , "    \"dev\": \"vite\","
    , "    \"build\": \"vite build\","
    , "    \"typecheck\": \"vue-tsc --noEmit\""
    , "  },"
    , "  \"dependencies\": {"
    , "    \"@inertiajs/vue3\": \"^3.11.0\","
    , "    \"vue\": \"^3.5.13\""
    , "  },"
    , "  \"devDependencies\": {"
    , "    \"@vitejs/plugin-vue\": \"^5.2.1\","
    , "    \"typescript\": \"^5.7.2\","
    , "    \"vite\": \"^6.0.5\","
    , "    \"vue-tsc\": \"^2.2.0\""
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
    , "  starterAppMounts,"
    , "  acquireStarterAppEnv,"
    , "  buildStarterAppEnv,"
    , "  buildWaiApplication,"
    , "  buildWaiApplicationWithViews,"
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
    , "import Data.Proxy (Proxy (..))"
    , "import Data.Text (Text)"
    , "import Data.Text qualified as T"
    , "import Data.Text.Encoding qualified as TE"
    , "import Data.Word (Word64)"
    , "import Database.Persist (EntityDef)"
    , "import Http.Controllers.Posts (StarterViewRuntime (..), defaultStarterViewRuntime)"
    , "import Http.Controllers.Posts qualified as PostsController"
    , "import Laravel.Config ("
    , "  AppEnvMode (Production),"
    , "  CoreConfig (..),"
    , "  ServerConfig (..),"
    , "  computeConfigFingerprint,"
    , "  renderConfigErrors,"
    , "  renderRedactedSummary,"
    , " )"
    , "import Laravel.Core.App ("
    , "  AppEnv (..),"
    , "  AppM,"
    , "  AppResources (..),"
    , "  RequestContext (..),"
    , "  WebM,"
    , "  acquireCoreResources,"
    , "  acquireExtensions,"
    , "  hoistAppMToHandler,"
    , "  hoistWebMToHandler,"
    , "  mkRequestContext,"
    , " )"
    , "import Laravel.Core.Dev ("
    , "  DevHooks (..),"
    , "  ReloadOutcome,"
    , " )"
    , "import Laravel.Core.Dev qualified as CoreDev"
    , "import Laravel.Core.Lifecycle ("
    , "  ResourceScope,"
    , "  withMaxRequestBody,"
    , "  withRequestTimeout,"
    , " )"
    , "import Laravel.Data.Tx (TxM)"
    , "import Laravel.Extension ("
    , "  Extension (..),"
    , "  ExtensionError,"
    , "  ExtensionRegistry,"
    , "  MountedWai (..),"
    , "  composeExtensions,"
    , " )"
    , "import Laravel.Inertia (InertiaRuntime (..))"
    , "import Laravel.Routing ("
    , "  RouteMeta (..),"
    , "  mountSubApp,"
    , "  mountWai,"
    , "  validateMountedPrefixes,"
    , " )"
    , "import Laravel.Services (localDiskStorage, logCaptureMailer, logInfo, systemClock)"
    , "import Laravel.Views ("
    , "  ViteConfig (..),"
    , "  resolveViteRuntime,"
    , "  viteStaticAssetsMount,"
    , " )"
    , "import Models.Accounts qualified as Accounts"
    , "import Models.Publishing qualified as Publishing"
    , "import Network.HTTP.Types (hContentType, status200)"
    , "import Network.Wai qualified as Wai"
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
    , "  ServerT,"
    , "  hoistServerWithContext,"
    , "  serveWithContext,"
    , " )"
    , "import Servant.Server.Generic (AsServerT)"
    , "import Views.InertiaRoot (InertiaRootViewModel (..), renderInertiaRoot)"
    , ""
    , "allStarterEntityDefs :: [EntityDef]"
    , "allStarterEntityDefs = Accounts.entityDefs <> Publishing.entityDefs"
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
    , "  (\"healthz\" :> Get '[JSON] Value)"
    , "    :<|> (\"api\" :> \"health\" :> Get '[JSON] Value)"
    , "    :<|> NamedRoutes WebRoutes"
    , "    :<|> NamedRoutes ApiRoutes"
    , ""
    , "healthRoutesMeta :: [RouteMeta]"
    , "healthRoutesMeta ="
    , "  [ RouteMeta \"GET\" [Left \"healthz\"] [] [\"healthz\"] \"api:json\" Nothing Nothing Nothing"
    , "  , RouteMeta \"GET\" [Left \"api\", Left \"health\"] [] [\"api\", \"health\"] \"api:json\" Nothing Nothing Nothing"
    , "  ]"
    , ""
    , "buildStarterAppEnv :: AppResources -> IO AppEnv"
    , "buildStarterAppEnv resources = do"
    , "  storage <- localDiskStorage \"storage/app\""
    , "  let mailer = logCaptureMailer resources.logger"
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
    , "      , principalLoader = const (pure Nothing)"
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
    , "          , logger = resources.logger"
    , "          , shutdown = resources.shutdown"
    , "          , assetVersion = resolvedAssetVer"
    , "          }"
    , "  env <- buildStarterAppEnv resourcesWithVersion"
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
    , "buildWaiApplicationWithViews env viewRt extensions appMounts = do"
    , "  let extMounts = concatMap (.extRoutes) extensions"
    , "      hasBuildMount = any (\\m -> m.mountPrefix == [\"build\"]) (extMounts <> appMounts)"
    , "      viteMountList ="
    , "        if hasBuildMount"
    , "          then []"
    , "          else [viteStaticAssetsMount viewRt.viteConfig.viteBuildDir]"
    , "      allMounts = extMounts <> appMounts <> viteMountList"
    , "      servantRoutes = healthRoutesMeta <> webRouteInventory <> apiRouteInventory"
    , "  case validateMountedPrefixes allMounts servantRoutes of"
    , "    Left errs -> ioError (userError (T.unpack (T.unlines errs)))"
    , "    Right () -> pure ()"
    , "  postStore <- PostsController.newStarterPostStore"
    , "  let healthzHandler :: Handler Value"
    , "      healthzHandler = pure (object [\"status\" .= (\"ok\" :: Text), \"app\" .= env.config.appName])"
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
    , "      primaryServantApp :: Wai.Application"
    , "      primaryServantApp req respond = do"
    , "        reqCtx <- mkRequestContext env req"
    , "        let runtime ="
    , "              InertiaRuntime"
    , "                { assetVersion = env.assetVersion"
    , "                , sessionHandle = reqCtx.sessionHandle"
    , "                , csrfToken = reqCtx.csrfToken"
    , "                , principal = reqCtx.principal"
    , "                , extraSharedProps = const (pure KM.empty)"
    , "                , secureCookies = env.config.appEnv == Production"
    , "                , htmlCompanionShell = const (pure Nothing)"
    , "                , renderRootShell = renderShell"
    , "                }"
    , "            ctx = runtime :. EmptyContext"
    , "            ctxProxy = Proxy :: Proxy '[InertiaRuntime]"
    , "            webServer :: ServerT (NamedRoutes WebRoutes) Handler"
    , "            webServer ="
    , "              hoistServerWithContext"
    , "                (Proxy @(NamedRoutes WebRoutes))"
    , "                ctxProxy"
    , "                (hoistWebMToHandler env reqCtx)"
    , "                (webRoutesServer postStore viewRt)"
    , "            apiServer :: ServerT (NamedRoutes ApiRoutes) Handler"
    , "            apiServer ="
    , "              hoistServerWithContext"
    , "                (Proxy @(NamedRoutes ApiRoutes))"
    , "                ctxProxy"
    , "                (hoistAppMToHandler env)"
    , "                (apiRoutesServer postStore)"
    , "            rootServer = healthzHandler :<|> apiHealthHandler :<|> webServer :<|> apiServer"
    , "        serveWithContext (Proxy @RootApi) ctx rootServer req respond"
    , "  pure"
    , "    $ withMaxRequestBody env.config.server.maxRequestBodyBytes"
    , "      . withRequestTimeout env.config.server.requestTimeout env.logger"
    , "    $ mountSubApp allMounts primaryServantApp"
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
    , "  mkStarterWaiAppWithViews env viewRt"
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
    , "  allStarterEntityDefs,"
    , "  starterAppMounts,"
    , "  starterExtensionList,"
    , "  starterExtensions,"
    , " )"
    , "import Config (StarterConfig (..), loadStarterConfig)"
    , "import Control.Exception (throwIO)"
    , "import Data.Foldable (foldlM)"
    , "import Data.Text qualified as T"
    , "import Data.Text.IO qualified as TIO"
    , "import Http.Requests.StorePost (starterExtraDecls, starterManualContracts)"
    , "import Laravel.Cli.Command ("
    , "  ContractGenConfig (..),"
    , "  MigrateCliConfig (..),"
    , "  contractGenerateCommand,"
    , "  dispatchCli,"
    , "  emptyCommandRegistry,"
    , "  migrationCommands,"
    , "  registerCommand,"
    , "  registerExtensionCommands,"
    , "  routeListCommand,"
    , " )"
    , "import Laravel.Config (CoreConfig (..), renderConfigErrors)"
    , "import Laravel.Data.Migrations ("
    , "  MigrationConfig (..),"
    , "  MigrationError (..),"
    , "  MigrationSource (..),"
    , "  defaultMigrationConfig,"
    , "  withExtensionMigrations,"
    , " )"
    , "import Laravel.Extension (Extension (..))"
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
    , "main :: IO ()"
    , "main = do"
    , "  args <- map T.pack <$> getArgs"
    , "  let appRoot = \".\""
    , "      allRoutes = webRouteInventory <> apiRouteInventory"
    , "      allMounts = concatMap (.extRoutes) starterExtensionList <> starterAppMounts"
    , "      genCfg ="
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
    , "      builtIns ="
    , "        [ routeListCommand allRoutes allMounts"
    , "        , contractGenerateCommand genCfg"
    , "        ]"
    , "          <> migrationCommands migCliCfg"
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
    , "import Application (buildWaiApplication, starterAppMounts)"
    , "import Data.Either (isRight)"
    , "import Domain.Posts (mkPostTitle, unPostTitle)"
    , "import Laravel.Test (mkTestAppEnv)"
    , "import Network.HTTP.Types (methodGet, status200)"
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
    , "import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)"
    , ""
    , "spec :: Spec"
    , "spec = describe \"Scaffolded Application Smoke\" $ do"
    , "  it \"validates domain post titles and Inertia page registry\" $ do"
    , "    fmap unPostTitle (mkPostTitle \"Hello Laravel Haskell\") `shouldBe` Right \"Hello Laravel Haskell\""
    , "    starterPageRegistry `shouldSatisfy` isRight"
    , ""
    , "  it \"serves GET /healthz with HTTP 200 in-process\" $ do"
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
    ]
