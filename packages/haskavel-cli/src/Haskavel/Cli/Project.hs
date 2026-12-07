module Haskavel.Cli.Project (
  ProjectContext (..),
  ProjectDiscoveryError (..),
  discoverProject,
  delegateToProjectCli,
  delegateToProjectCliWith,
  runProjectCliCaptureJson,
  runProjectCliCaptureJsonWith,
  execProjectBinary,
) where

import Control.Concurrent.Async (concurrently)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Char (isSpace)
import Data.List (find, isSuffixOf, sort)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (
  canonicalizePath,
  doesDirectoryExist,
  doesFileExist,
  getCurrentDirectory,
  listDirectory,
 )
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hGetContents, stderr)
import System.Process (
  CreateProcess (..),
  StdStream (..),
  createProcess,
  proc,
  waitForProcess,
 )

data ProjectContext = ProjectContext
  { projRoot :: !FilePath
  , projCabalProjectRoot :: !FilePath
  , projCabalFile :: !FilePath
  , projPackageName :: !Text
  , projLibTarget :: !Text
  , projCliTarget :: !Text
  , projServerTarget :: !Text
  , projHasVite :: !Bool
  }
  deriving stock (Eq, Show)

data ProjectDiscoveryError
  = ProjectNotFound !FilePath
  | MissingCliExecutable !FilePath
  | InvalidCabalManifest !FilePath !Text
  deriving stock (Eq, Show)

discoverProject :: Maybe FilePath -> IO (Either ProjectDiscoveryError ProjectContext)
discoverProject explicitDir = do
  mStart <- resolveStartDir explicitDir
  case mStart of
    Left err -> pure (Left err)
    Right startDir -> walkUp startDir startDir Nothing

resolveStartDir :: Maybe FilePath -> IO (Either ProjectDiscoveryError FilePath)
resolveStartDir (Just rawPath) = checkExistingDir rawPath
resolveStartDir Nothing = do
  mEnv <- lookupEnv "HASKAVEL_PROJECT_DIR"
  case mEnv of
    Just envDir
      | not (null (trimString envDir)) -> checkExistingDir envDir
    _ -> Right <$> getCurrentDirectory

checkExistingDir :: FilePath -> IO (Either ProjectDiscoveryError FilePath)
checkExistingDir rawPath = do
  isDir <- doesDirectoryExist rawPath
  if isDir
    then Right <$> canonicalizePath rawPath
    else pure (Left (ProjectNotFound rawPath))

walkUp ::
  FilePath ->
  FilePath ->
  Maybe ProjectDiscoveryError ->
  IO (Either ProjectDiscoveryError ProjectContext)
walkUp originDir dir firstErr = do
  directRes <- tryInspectProjectDir dir
  case directRes of
    Right ctx -> pure (Right ctx)
    Left directErr -> do
      let nextErr =
            case (firstErr, directErr) of
              (Just existing, _) -> Just existing
              (Nothing, ProjectNotFound _) -> Nothing
              (Nothing, specific) -> Just specific
      monorepoRes <- tryMonorepoStarter dir
      case monorepoRes of
        Just (Right ctx) -> pure (Right ctx)
        Just (Left monoErr) -> pure (Left monoErr)
        Nothing -> do
          let parent = takeDirectory dir
          if parent == dir
            then pure (Left (fromMaybe (ProjectNotFound originDir) nextErr))
            else walkUp originDir parent nextErr

tryMonorepoStarter :: FilePath -> IO (Maybe (Either ProjectDiscoveryError ProjectContext))
tryMonorepoStarter dir = do
  hasProject <- doesFileExist (dir </> "cabal.project")
  let starterDir = dir </> "starter"
      starterCabal = starterDir </> "application.cabal"
  hasStarter <- doesFileExist starterCabal
  if hasProject && hasStarter
    then Just <$> inspectCabalManifest starterDir starterCabal
    else pure Nothing

tryInspectProjectDir :: FilePath -> IO (Either ProjectDiscoveryError ProjectContext)
tryInspectProjectDir dir = do
  entries <- listDirectory dir
  let cabalFiles = sort (filter (".cabal" `isSuffixOf`) entries)
  case cabalFiles of
    [] -> pure (Left (ProjectNotFound dir))
    (cabalFile : _) -> inspectCabalManifest dir (dir </> cabalFile)

inspectCabalManifest :: FilePath -> FilePath -> IO (Either ProjectDiscoveryError ProjectContext)
inspectCabalManifest projDir cabalFile = do
  content <- TIO.readFile cabalFile
  case parseCabalManifest cabalFile content of
    Left err -> pure (Left err)
    Right (pkgName, cliExe, serverExe) -> do
      cabalRoot <- findCabalProjectRoot projDir
      hasPkgJson <- doesFileExist (projDir </> "package.json")
      hasViteCfg <- doesFileExist (projDir </> "vite.config.ts")
      pure
        ( Right
            ProjectContext
              { projRoot = projDir
              , projCabalProjectRoot = cabalRoot
              , projCabalFile = cabalFile
              , projPackageName = pkgName
              , projLibTarget = "lib:" <> pkgName
              , projCliTarget = "exe:" <> cliExe
              , projServerTarget = "exe:" <> serverExe
              , projHasVite = hasPkgJson && hasViteCfg
              }
        )

findCabalProjectRoot :: FilePath -> IO FilePath
findCabalProjectRoot startDir = go startDir
  where
    go dir = do
      hasProject <- doesFileExist (dir </> "cabal.project")
      if hasProject
        then pure dir
        else
          let parent = takeDirectory dir
           in if parent == dir
                then pure startDir
                else go parent

parseCabalManifest :: FilePath -> Text -> Either ProjectDiscoveryError (Text, Text, Text)
parseCabalManifest cabalFile content = do
  let rawLines = T.lines content
      pkgName = findPackageName rawLines
      executables = findExecutables rawLines
  name <-
    case pkgName of
      Nothing -> Left (InvalidCabalManifest cabalFile "Missing top-level 'name:' field")
      Just n -> Right n
  cliExe <-
    case pickCliExecutable name executables of
      Nothing -> Left (MissingCliExecutable cabalFile)
      Just exeName -> Right exeName
  let serverExe =
        fromMaybe
          name
          ( find (== name) executables
              `orElse` find (\exe -> exe /= cliExe) executables
          )
  Right (name, cliExe, serverExe)

findPackageName :: [Text] -> Maybe Text
findPackageName =
  go
  where
    go [] = Nothing
    go (line : rest)
      | isTopLevelLine line =
          let lower = T.toLower line
           in if "name:" `T.isPrefixOf` lower
                then
                  let val = T.strip (T.drop 5 line)
                   in if T.null val then go rest else Just val
                else go rest
      | otherwise = go rest

findExecutables :: [Text] -> [Text]
findExecutables =
  concatMap extractExe
  where
    extractExe line
      | isTopLevelLine line =
          case T.words line of
            (kw : exeName : _)
              | T.toLower kw == "executable" && not (T.null exeName) -> [exeName]
            _ -> []
      | otherwise = []

isTopLevelLine :: Text -> Bool
isTopLevelLine line =
  case T.uncons line of
    Nothing -> False
    Just (c, _) -> not (isSpace c) && not ("--" `T.isPrefixOf` line)

pickCliExecutable :: Text -> [Text] -> Maybe Text
pickCliExecutable pkgName exes =
  find (== "starter-cli") exes
    `orElse` find (== (pkgName <> "-cli")) exes
    `orElse` find (\exe -> "-cli" `T.isSuffixOf` exe) exes

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y

resolveProjectCliBin :: FilePath -> ProjectContext -> IO (Either Text FilePath)
resolveProjectCliBin cabalBin ctx = do
  let target = T.unpack ctx.projCliTarget
      buildProc =
        (proc cabalBin ["build", "-v0", target])
          { cwd = Just ctx.projCabalProjectRoot
          , std_in = NoStream
          , std_out = UseHandle stderr
          , std_err = UseHandle stderr
          }
  (_, _, _, buildPh) <- createProcess buildProc
  buildRc <- waitForProcess buildPh
  case buildRc of
    ExitFailure code ->
      pure
        ( Left
            ( "Failed to build project CLI target "
                <> ctx.projCliTarget
                <> " (exit "
                <> T.pack (show code)
                <> ")"
            )
        )
    ExitSuccess -> do
      let listBinProc =
            (proc cabalBin ["list-bin", "-v0", target])
              { cwd = Just ctx.projCabalProjectRoot
              , std_in = NoStream
              , std_out = CreatePipe
              , std_err = UseHandle stderr
              }
      (_, mOut, _, listPh) <- createProcess listBinProc
      outStr <-
        case mOut of
          Nothing -> pure ""
          Just h -> do
            txt <- hGetContents h
            length txt `seq` hClose h
            pure txt
      listRc <- waitForProcess listPh
      case listRc of
        ExitFailure code ->
          pure
            ( Left
                ( "Failed to resolve project CLI binary "
                    <> ctx.projCliTarget
                    <> " (exit "
                    <> T.pack (show code)
                    <> ")"
                )
            )
        ExitSuccess ->
          let nonEmptyLines = filter (not . null) (map trimString (lines outStr))
           in case reverse nonEmptyLines of
                (binPath : _) -> pure (Right binPath)
                [] -> pure (Left ("cabal list-bin returned empty path for " <> ctx.projCliTarget))

execProjectBinary :: FilePath -> FilePath -> [Text] -> IO ExitCode
execProjectBinary workDir binPath args = do
  let runProc =
        (proc binPath (map T.unpack args))
          { cwd = Just workDir
          , std_in = Inherit
          , std_out = Inherit
          , std_err = Inherit
          }
  (_, _, _, ph) <- createProcess runProc
  waitForProcess ph

delegateToProjectCli :: ProjectContext -> [Text] -> IO ExitCode
delegateToProjectCli = delegateToProjectCliWith "cabal"

delegateToProjectCliWith :: FilePath -> ProjectContext -> [Text] -> IO ExitCode
delegateToProjectCliWith cabalBin ctx args = do
  resolved <- resolveProjectCliBin cabalBin ctx
  case resolved of
    Left errMsg -> do
      TIO.hPutStrLn stderr errMsg
      pure (ExitFailure 1)
    Right binPath ->
      execProjectBinary ctx.projRoot binPath args

runProjectCliCaptureJson :: ProjectContext -> [Text] -> IO (Either Text LazyByteString)
runProjectCliCaptureJson = runProjectCliCaptureJsonWith "cabal"

runProjectCliCaptureJsonWith ::
  FilePath ->
  ProjectContext ->
  [Text] ->
  IO (Either Text LazyByteString)
runProjectCliCaptureJsonWith cabalBin ctx args = do
  resolved <- resolveProjectCliBin cabalBin ctx
  case resolved of
    Left errMsg -> pure (Left errMsg)
    Right binPath -> do
      let runProc =
            (proc binPath (map T.unpack args))
              { cwd = Just ctx.projRoot
              , std_in = NoStream
              , std_out = CreatePipe
              , std_err = CreatePipe
              }
      (_, mOut, mErr, ph) <- createProcess runProc
      let drainOut =
            case mOut of
              Nothing -> pure BL.empty
              Just h -> do
                bs <- BL.hGetContents h
                BL.length bs `seq` hClose h
                pure bs
          drainErr =
            case mErr of
              Nothing -> pure ""
              Just h -> do
                txt <- hGetContents h
                length txt `seq` hClose h
                pure txt
      (outBytes, errStr) <- concurrently drainOut drainErr
      rc <- waitForProcess ph
      case rc of
        ExitSuccess -> pure (Right outBytes)
        ExitFailure code ->
          let detail = trimString errStr
              suffix = if null detail then "" else ": " <> T.pack detail
           in pure (Left ("Project CLI exited with code " <> T.pack (show code) <> suffix))

trimString :: String -> String
trimString = dropWhile isSpace . reverse . dropWhile isSpace . reverse
