module Haskavel.Test.CompileFail (
  GhcFixtureSpec (..),
  TsChecker (..),
  TscFixtureSpec (..),
  assertGhcCompileFails,
  assertTscCompileFails,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (canonicalizePath, doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hPutStr)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (Expectation, expectationFailure)

data GhcFixtureSpec = GhcFixtureSpec
  { ghcFixturePath :: !FilePath
  , ghcExtraArgs :: ![String]
  , ghcExpectedSubstrings :: ![Text]
  }
  deriving stock (Eq, Show)

data TsChecker
  = RunTsc
  | RunVueTsc
  deriving stock (Eq, Show)

data TscFixtureSpec = TscFixtureSpec
  { tscWorkDir :: !FilePath
  , tscBaseConfig :: !FilePath
  , tscFixtureFiles :: ![FilePath]
  , tscChecker :: !TsChecker
  , tscExpectedSubstrings :: ![Text]
  }
  deriving stock (Eq, Show)

sharedGhcExtensions :: [String]
sharedGhcExtensions =
  [ "-XGHC2021"
  , "-XDataKinds"
  , "-XDerivingStrategies"
  , "-XDerivingVia"
  , "-XDuplicateRecordFields"
  , "-XNoFieldSelectors"
  , "-XOverloadedRecordDot"
  , "-XOverloadedStrings"
  , "-XStrictData"
  , "-XTypeFamilies"
  ]

detectCabalOverlayArgs :: IO [String]
detectCabalOverlayArgs = do
  exePath <- getExecutablePath
  if "dist-newstyle-drivers" `isInfixOf` exePath
    then pure ["--project-file=cabal.project.drivers", "--builddir=dist-newstyle-drivers"]
    else pure []

findCabalProjectRoot :: FilePath -> IO FilePath
findCabalProjectRoot startDir = go startDir
  where
    go dir = do
      hasProject <- doesFileExist (dir </> "cabal.project")
      if hasProject
        then pure dir
        else
          let parent = takeDirectory dir
           in if parent == dir then pure startDir else go parent

data ResolvedGhcEnv = ResolvedGhcEnv
  { resolvedGhcBin :: !FilePath
  , resolvedEnvText :: !String
  }

{-# NOINLINE ghcEnvCache #-}
ghcEnvCache :: MVar (Map (FilePath, [String]) (Maybe ResolvedGhcEnv))
ghcEnvCache = unsafePerformIO (newMVar Map.empty)

resolveGhcEnv :: FilePath -> [String] -> IO (Maybe ResolvedGhcEnv)
resolveGhcEnv projectRoot overlayArgs =
  modifyMVar ghcEnvCache $ \cache ->
    case Map.lookup cacheKey cache of
      Just cached -> pure (cache, cached)
      Nothing -> do
        resolved <- probeGhcEnv projectRoot overlayArgs
        pure (Map.insert cacheKey resolved cache, resolved)
  where
    cacheKey = (projectRoot, overlayArgs)

probeGhcEnv :: FilePath -> [String] -> IO (Maybe ResolvedGhcEnv)
probeGhcEnv projectRoot overlayArgs = do
  let probeScript =
        "GHC_BIN=$(command -v ghc) && [ -n \"$GHC_BIN\" ] && [ -n \"${GHC_ENVIRONMENT:-}\" ] && [ -f \"$GHC_ENVIRONMENT\" ] && printf '%s\\n' \"$GHC_BIN\" && cat \"$GHC_ENVIRONMENT\""
      cabalArgs = ["exec", "-v0"] <> overlayArgs <> ["--", "sh", "-c", probeScript]
      cp = (proc "cabal" cabalArgs) {cwd = Just projectRoot}
  (exitCode, outStr, _) <- readCreateProcessWithExitCode cp ""
  pure $
    case exitCode of
      ExitSuccess ->
        case lines outStr of
          (ghcBin : rest)
            | not (null ghcBin) && not (null rest) ->
                Just
                  ResolvedGhcEnv
                    { resolvedGhcBin = ghcBin
                    , resolvedEnvText = unlines rest
                    }
          _ -> Nothing
      ExitFailure _ -> Nothing

runGhcCompileCheck :: FilePath -> [String] -> [String] -> IO (ExitCode, String, String)
runGhcCompileCheck projectRoot overlayArgs ghcArgs = do
  mResolved <- resolveGhcEnv projectRoot overlayArgs
  case mResolved of
    Just resolved ->
      withSystemTempFile "lh-ghc-env" $ \envPath envHandle -> do
        hPutStr envHandle resolved.resolvedEnvText
        hClose envHandle
        let cp =
              (proc resolved.resolvedGhcBin ("-package-env" : envPath : ghcArgs))
                { cwd = Just projectRoot
                }
        readCreateProcessWithExitCode cp ""
    Nothing -> do
      let cabalArgs = ["exec", "-v0"] <> overlayArgs <> ["--", "ghc"] <> ghcArgs
          cp = (proc "cabal" cabalArgs) {cwd = Just projectRoot}
      readCreateProcessWithExitCode cp ""

{- | Invokes GHC with -fno-code on an isolated negative fixture and verifies non-zero exit
plus every expected diagnostic substring.
-}
assertGhcCompileFails :: GhcFixtureSpec -> Expectation
assertGhcCompileFails spec = do
  absFixture <- canonicalizePath spec.ghcFixturePath
  projectRoot <- findCabalProjectRoot (takeDirectory absFixture)
  overlayArgs <- detectCabalOverlayArgs
  let ghcArgs =
        [ "-fno-code"
        , "-fno-diagnostics-show-caret"
        ]
          <> sharedGhcExtensions
          <> spec.ghcExtraArgs
          <> [absFixture]
  (exitCode, outStr, errStr) <- runGhcCompileCheck projectRoot overlayArgs ghcArgs
  let combined = T.pack (outStr <> "\n" <> errStr)
  case exitCode of
    ExitSuccess ->
      expectationFailure
        ( "Expected GHC to reject fixture "
            <> spec.ghcFixturePath
            <> ", but it compiled cleanly.\nOutput:\n"
            <> T.unpack combined
        )
    ExitFailure _ ->
      for_ spec.ghcExpectedSubstrings $ \needle ->
        if needle `T.isInfixOf` combined
          then pure ()
          else
            expectationFailure
              ( "Expected GHC diagnostic for "
                  <> spec.ghcFixturePath
                  <> " to contain "
                  <> show needle
                  <> ", but got:\n"
                  <> T.unpack combined
              )

{- | Writes an isolated temporary tsconfig extending tscBaseConfig, invokes tsc or vue-tsc
with --noEmit, and asserts non-zero exit plus every expected diagnostic substring.
-}
assertTscCompileFails :: TscFixtureSpec -> Expectation
assertTscCompileFails spec =
  withSystemTempDirectory "lh-tsc-compile-fail" $ \tmpDir -> do
    absWorkDir <- canonicalizePath spec.tscWorkDir
    absBaseCfg <- canonicalizePath spec.tscBaseConfig
    absFixtures <- traverse canonicalizePath spec.tscFixtureFiles
    let tmpCfgPath = tmpDir </> "tsconfig.neg.json"
        includeGlobs =
          [T.pack (absWorkDir </> "resources" </> "js" </> "**" </> "*.ts")]
            <> map T.pack absFixtures
        cfgJson =
          object
            [ "extends" .= T.pack absBaseCfg
            , "include" .= includeGlobs
            , "exclude" .= ([] :: [Text])
            ]
    LBS.writeFile tmpCfgPath (Aeson.encode cfgJson)
    let binName =
          case spec.tscChecker of
            RunTsc -> "tsc"
            RunVueTsc -> "vue-tsc"
        localBin = absWorkDir </> "node_modules" </> ".bin" </> binName
    hasLocal <- doesFileExist localBin
    let cp =
          if hasLocal
            then (proc localBin ["--noEmit", "-p", tmpCfgPath]) {cwd = Just absWorkDir}
            else (proc "npx" ["--no-install", binName, "--noEmit", "-p", tmpCfgPath]) {cwd = Just absWorkDir}
    (exitCode, outStr, errStr) <- readCreateProcessWithExitCode cp ""
    let combined = T.pack (outStr <> "\n" <> errStr)
    case exitCode of
      ExitSuccess ->
        expectationFailure
          ( "Expected "
              <> binName
              <> " to reject fixtures "
              <> show spec.tscFixtureFiles
              <> ", but it succeeded.\nOutput:\n"
              <> T.unpack combined
          )
      ExitFailure _ ->
        for_ spec.tscExpectedSubstrings $ \needle ->
          if needle `T.isInfixOf` combined
            then pure ()
            else
              expectationFailure
                ( "Expected "
                    <> binName
                    <> " diagnostic for "
                    <> show spec.tscFixtureFiles
                    <> " to contain "
                    <> show needle
                    <> ", but got:\n"
                    <> T.unpack combined
                )
