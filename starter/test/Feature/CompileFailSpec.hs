module Feature.CompileFailSpec (spec) where

import Laravel.Test (
  GhcFixtureSpec (..),
  TsChecker (..),
  TscFixtureSpec (..),
  assertGhcCompileFails,
  assertTscCompileFails,
 )
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it)

resolveStarterDir :: IO FilePath
resolveStarterDir = do
  here <- doesFileExist "application.cabal"
  pure (if here then "." else "starter")

starterGhcPkgArgs :: [String]
starterGhcPkgArgs =
  [ "-package"
  , "application"
  , "-package"
  , "laravel-hs-core"
  , "-package"
  , "laravel-hs-inertia"
  , "-package"
  , "servant"
  , "-package"
  , "servant-server"
  , "-package"
  , "text"
  ]

spec :: Spec
spec = describe "Feature.CompileFailSpec (S1.3-09, S1.3-10, S1.3-11)" $ do
  it "S1.3-09: rejects StaleHaskellLink.hs with TeamSlug and PostId mismatch diagnostics" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "StaleHaskellLink.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["TeamSlug", "PostId"]
        }

  it "S1.3-10a: rejects MismatchedPageSymbol.hs naming both Posts/Edit and Posts/Index" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "MismatchedPageSymbol.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["Posts/Edit", "Posts/Index"]
        }

  it "S1.3-10b: rejects MismatchedPageProps.hs naming PostEditProps and PostsIndexProps" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "MismatchedPageProps.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["PostEditProps", "PostsIndexProps"]
        }

  it "S1.3-10c: rejects MissingHasContract.hs with actionable HasContract and objectContract guidance" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "MissingHasContract.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["BrokenProps", "HasContract", "objectContract", "ViaContract"]
        }

  it "S1.3-11a: rejects StaleRouteAndProps.ts under tsc --noEmit with TS2345, TS2322, and TS2339" $ do
    dir <- resolveStarterDir
    assertTscCompileFails
      TscFixtureSpec
        { tscWorkDir = dir
        , tscBaseConfig = dir </> "tsconfig.json"
        , tscFixtureFiles =
            [ dir </> "test" </> "Fixtures" </> "CompileFail" </> "ts" </> "StaleRouteAndProps.ts"
            ]
        , tscChecker = RunTsc
        , tscExpectedSubstrings = ["TS2345", "TS2322", "TS2339"]
        }

  it
    "S1.3-11b: rejects StaleVuePage.vue under vue-tsc --noEmit with TS2345, TS2322, TS2375, and TS2339"
    $ do
      dir <- resolveStarterDir
      assertTscCompileFails
        TscFixtureSpec
          { tscWorkDir = dir
          , tscBaseConfig = dir </> "tsconfig.json"
          , tscFixtureFiles =
              [ dir </> "test" </> "Fixtures" </> "CompileFail" </> "ts" </> "StaleVuePage.vue"
              ]
          , tscChecker = RunVueTsc
          , tscExpectedSubstrings = ["TS2345", "TS2322", "TS2375", "TS2339"]
          }

  it "S2.2-03: rejects ValidationNoMonadFail.hs because Validation omits a Monad instance" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "ValidationNoMonadFail.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["Monad", "Validation"]
        }

  it "S2.2-05: rejects ForgeOpaqueDomainFail.hs because opaque domain types hide raw constructors" $ do
    dir <- resolveStarterDir
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = dir </> "test" </> "Fixtures" </> "CompileFail" </> "ForgeOpaqueDomainFail.hs"
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings =
            [ "PostTitle"
            , "PostSlug"
            , "PostSubtitle"
            , "WordBudget"
            , "ExpectedVersion"
            , "EmailAddress"
            ]
        }

  it "S2.2-10: rejects InvalidPatchUsage.ts under tsc --noEmit with TS2375 and TS2322" $ do
    dir <- resolveStarterDir
    assertTscCompileFails
      TscFixtureSpec
        { tscWorkDir = dir
        , tscBaseConfig = dir </> "tsconfig.json"
        , tscFixtureFiles =
            [ dir </> "test" </> "Fixtures" </> "CompileFail" </> "ts" </> "InvalidPatchUsage.ts"
            ]
        , tscChecker = RunTsc
        , tscExpectedSubstrings = ["TS2375", "TS2322"]
        }

  it "S2.2-14: rejects SecretToJsonFail.hs because Secret forbids ToJSON serialization" $ do
    dir <- resolveStarterDir
    let coreFixture =
          if dir == "."
            then
              ".." </> "packages" </> "laravel-hs-core" </> "test" </> "CompileFail" </> "SecretToJsonFail.hs"
            else "packages" </> "laravel-hs-core" </> "test" </> "CompileFail" </> "SecretToJsonFail.hs"
    assertGhcCompileFails
      GhcFixtureSpec
        { ghcFixturePath = coreFixture
        , ghcExtraArgs = starterGhcPkgArgs
        , ghcExpectedSubstrings = ["Secret", "ToJSON"]
        }
