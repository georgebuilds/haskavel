module Haskavel.Cli.SkillsSpec (spec) where

import Data.List (isSuffixOf)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Skills (
  SkillFinding (..),
  SkillsCheckReport (..),
  extractBacktickSpans,
  frameworkExposedModules,
  parseCabalExposedModules,
  starterSkillFiles,
  validateSkillsDir,
 )
import System.Directory (
  createDirectoryIfMissing,
  doesDirectoryExist,
  getCurrentDirectory,
  listDirectory,
 )
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Cli.Skills" $ do
  it "parses exposed-modules from .cabal manifests and extracts inline backticks" $ do
    let sampleCabal =
          T.unlines
            [ "library"
            , "  exposed-modules:"
            , "    Application"
            , "    Models.Accounts"
            , "    Routes.Web"
            , "  build-depends:"
            , "    , base"
            ]
    parseCabalExposedModules sampleCabal
      `shouldBe` Set.fromList ["Application", "Models.Accounts", "Routes.Web"]
    extractBacktickSpans "Run `haskavel route:list` on `app/Routes/Web.hs`."
      `shouldBe` ["haskavel route:list", "app/Routes/Web.hs"]

  it "passes with 0 findings on a valid 6-skill starter fixture" $ do
    withSystemTempDirectory "lh-skills-valid" $ \tmpDir -> do
      setupMinimalProject tmpDir
      let knownCmds =
            Set.fromList
              [ "contract:generate"
              , "dev"
              , "list"
              , "make:controller"
              , "make:job"
              , "make:model"
              , "make:request"
              , "migrate"
              , "migrate:check-drift"
              , "migrate:draft"
              , "migrate:status"
              , "new"
              , "route:list"
              , "skills:check"
              , "tinker"
              ]
      report <- validateSkillsDir tmpDir (tmpDir </> ".agents/skills") knownCmds
      report.reportCheckedSkills `shouldBe` 6
      report.reportFindings `shouldBe` []

  it
    "detects invalid frontmatter, missing paths, unknown modules, unknown commands, and forbidden tokens"
    $ do
      withSystemTempDirectory "lh-skills-broken" $ \tmpDir -> do
        setupMinimalProject tmpDir
        let brokenSkill =
              T.unlines
                [ "---"
                , "name: wrong-name"
                , "description: \"\""
                , "---"
                , "# Broken"
                , "- Missing path `app/DoesNotExist.hs`"
                , "- Missing module `Models.NonExistent`"
                , "- Unknown CLI `haskavel bogus:cmd`"
                , "- Forbidden tokens: spike-dev and Yesod and ihp-hsx and ghcid"
                ]
        TIO.writeFile (tmpDir </> ".agents/skills/appm-and-txm/SKILL.md") brokenSkill
        let knownCmds =
              Set.fromList
                [ "dev"
                , "list"
                , "route:list"
                , "skills:check"
                , "tinker"
                , "make:controller"
                , "make:request"
                , "make:model"
                , "make:job"
                , "contract:generate"
                , "migrate"
                , "migrate:status"
                , "migrate:check-drift"
                , "migrate:draft"
                ]
        report <- validateSkillsDir tmpDir (tmpDir </> ".agents/skills") knownCmds
        let rules = Set.fromList (map (.findingRule) report.reportFindings)
        rules `shouldSatisfy` Set.member "invalid-frontmatter"
        rules `shouldSatisfy` Set.member "missing-path"
        rules `shouldSatisfy` Set.member "unknown-module"
        rules `shouldSatisfy` Set.member "unknown-command"
        rules `shouldSatisfy` Set.member "forbidden-token"

  it "L-02: keeps frameworkExposedModules in exact parity with all workspace package .cabal files" $ do
    cwd <- getCurrentDirectory
    mPackagesDir <- findPackagesDir cwd
    case mPackagesDir of
      Nothing -> fail ("Could not locate workspace packages/ directory from " <> cwd)
      Just pkgRoot -> do
        pkgDirs <- listDirectory pkgRoot
        cabalFiles <-
          fmap concat $
            traverse
              ( \d -> do
                  let dirPath = pkgRoot </> d
                  isDir <- doesDirectoryExist dirPath
                  if not isDir
                    then pure []
                    else do
                      entries <- listDirectory dirPath
                      pure [dirPath </> f | f <- entries, ".cabal" `isSuffixOf` f]
              )
              pkgDirs
        workspaceMods <-
          fmap Set.unions $
            traverse (\fp -> parseCabalExposedModules <$> TIO.readFile fp) cabalFiles
        frameworkExposedModules `shouldBe` workspaceMods

findPackagesDir :: FilePath -> IO (Maybe FilePath)
findPackagesDir dir = do
  let candidate = dir </> "packages"
      coreCandidate = candidate </> "haskavel-core"
  exists <- doesDirectoryExist coreCandidate
  if exists
    then pure (Just candidate)
    else
      let parent = takeDirectory dir
       in if parent == dir
            then pure Nothing
            else findPackagesDir parent

setupMinimalProject :: FilePath -> IO ()
setupMinimalProject root = do
  TIO.writeFile
    (root </> "demo.cabal")
    ( T.unlines
        [ "cabal-version: 3.4"
        , "name: demo"
        , "library"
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
        ]
    )
  let paths =
        [ "app/Application.hs"
        , "app/Config.hs"
        , "app/Dev.hs"
        , "app/Http/Requests/StorePost.hs"
        , "app/Models/Accounts.hs"
        , "app/Models/Publishing.hs"
        , "app/Routes/Api.hs"
        , "app/Routes/Web.hs"
        , "app/Views/Posts.hs"
        , "app/Views/Routes.hs"
        , "database/migrations/0001.sql"
        , "database/seeders/Database/Seeders/Starter.hs"
        , "resources/js/generated/routes.ts"
        , "resources/js/pages/Posts/Index.vue"
        , "resources/views/posts/index.hamlet"
        , "test/Main.hs"
        ]
  mapM_
    ( \rel -> do
        let p = root </> rel
        createDirectoryIfMissing True (takeDirectory p)
        TIO.writeFile p "\n"
    )
    paths
  mapM_
    ( \(rel, content) -> do
        let p = root </> rel
        createDirectoryIfMissing True (takeDirectory p)
        TIO.writeFile p content
    )
    starterSkillFiles
