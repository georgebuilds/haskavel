module Haskavel.Cli.Dev (
  CompileErrorPolicy (..),
  DevOptions (..),
  defaultDevOptions,
  parseDevOptions,
  devUsageText,
  ChangeKind (..),
  SupervisorState (..),
  initialSupervisorState,
  classifyWatchedPath,
  parseGhcDiagnostic,
  parseRecompiledModules,
  reloadHeaderValue,
  injectStaleBanner,
  renderPausedErrorPage,
  renderPausedErrorJson,
  renderReloadStatusJson,
  parseHostPortFromUrl,
  buildDevChildEnv,
  buildProxyWireRequest,
  maxDevProxyBodyBytes,
  readBoundedRequestBody,
  outerGateApp,
  runDevCommand,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, async, cancel, race_)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM (
  TMVar,
  TVar,
  atomically,
  check,
  modifyTVar',
  newEmptyTMVarIO,
  newTVarIO,
  orElse,
  readTVar,
  readTVarIO,
  registerDelay,
  swapTVar,
  takeTMVar,
  tryPutTMVar,
  writeTVar,
 )
import Control.Exception (
  IOException,
  SomeAsyncException,
  SomeException,
  bracket,
  bracket_,
  catch,
  finally,
  fromException,
  mask,
  throwIO,
  try,
 )
import Control.Monad (forever, unless, void, when)
import Data.Aeson (Value (..), eitherDecode, object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.Char (isDigit, isSpace, toLower)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.Cli.Json (encodeCanonicalJson)
import Haskavel.Cli.Project (ProjectContext (..))
import Haskavel.Config (ConfigSource (..), loadConfigSource)
import Haskavel.Core.Dev.BootStore (
  CompileDiagnostic (..),
  ReloadMode (..),
  ReloadStatus (..),
 )
import Network.HTTP.Types (
  Header,
  HeaderName,
  Status (..),
  hAccept,
  hConnection,
  hContentLength,
  hContentType,
  methodGet,
  methodHead,
  methodPost,
  mkStatus,
  status200,
  status404,
  status413,
  status503,
 )
import Network.Socket (
  AddrInfo (..),
  Socket,
  SocketType (Stream),
  close,
  connect,
  defaultHints,
  getAddrInfo,
  openSocket,
 )
import Network.Socket.ByteString qualified as NBS
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FSNotify (Event (..), eventPath, watchDir, watchTree, withManager)
import System.FilePath (splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO (
  BufferMode (LineBuffering, NoBuffering),
  Handle,
  hClose,
  hFlush,
  hGetLine,
  hIsEOF,
  hPutStr,
  hSetBuffering,
  stderr,
 )
import System.Posix.Signals (
  Handler (Catch),
  installHandler,
  sigINT,
  sigKILL,
  sigTERM,
  signalProcessGroup,
 )
import System.Process (
  CreateProcess (..),
  ProcessHandle,
  StdStream (CreatePipe, Inherit, NoStream),
  createProcess,
  getPid,
  getProcessExitCode,
  proc,
  readProcessWithExitCode,
  terminateProcess,
  waitForProcess,
 )
import Text.Printf (printf)
import Text.Read (readMaybe)

promptSentinel :: Text
promptSentinel = "@@HASKAVEL_PROMPT@@"

reloadJsonPrefix :: Text
reloadJsonPrefix = "@@HASKAVEL_RELOAD_JSON@@"

data CompileErrorPolicy
  = PauseOnError
  | ServeStaleOnError
  deriving stock (Eq, Show)

data DevOptions = DevOptions
  { devHost :: !Text
  , devPort :: !(Maybe Int)
  , devViteUrl :: !(Maybe Text)
  , devOnError :: !(Maybe CompileErrorPolicy)
  , devNoVite :: !Bool
  , devDrainTimeoutMs :: !Int
  , devHelp :: !Bool
  }
  deriving stock (Eq, Show)

defaultDevOptions :: DevOptions
defaultDevOptions =
  DevOptions
    { devHost = "127.0.0.1"
    , devPort = Nothing
    , devViteUrl = Nothing
    , devOnError = Nothing
    , devNoVite = False
    , devDrainTimeoutMs = 5000
    , devHelp = False
    }

devUsageText :: Text
devUsageText =
  T.unlines
    [ "Usage: haskavel dev [OPTIONS]"
    , ""
    , "Options:"
    , "  --host <addr>                  Outer HTTP gate bind address (default: 127.0.0.1)"
    , "  --port <port>                  Outer HTTP gate port (default: PORT env var or 3000)"
    , "  --vite-url <url>               Vite HMR origin (default: VITE_DEV_SERVER_URL or http://127.0.0.1:5173)"
    , "  --on-error <pause|serve-stale> Compile-error policy (default: DEV_ON_COMPILE_ERROR or pause)"
    , "  --no-vite                      Skip Vite child process supervision"
    , "  --drain-timeout-ms <ms>        In-flight request drain budget in milliseconds (default: 5000)"
    , "  --project <dir>                Optional project directory override"
    , "  -h, --help                     Show this help message"
    ]

parseDevOptions :: [Text] -> Either Text DevOptions
parseDevOptions = go defaultDevOptions
  where
    go opts [] = Right opts
    go opts ("--help" : rest) = go (opts {devHelp = True}) rest
    go opts ("-h" : rest) = go (opts {devHelp = True}) rest
    go opts ("--no-vite" : rest) = go (opts {devNoVite = True}) rest
    go opts ("--host" : val : rest) =
      if T.null (T.strip val)
        then Left "--host requires a non-empty address"
        else go (opts {devHost = T.strip val}) rest
    go _ ["--host"] = Left "--host requires an address value"
    go opts ("--port" : val : rest) = do
      p <- parsePort val
      go (opts {devPort = Just p}) rest
    go _ ["--port"] = Left "--port requires a port number"
    go opts ("--vite-url" : val : rest) =
      if T.null (T.strip val)
        then Left "--vite-url requires a non-empty URL"
        else go (opts {devViteUrl = Just (T.strip val)}) rest
    go _ ["--vite-url"] = Left "--vite-url requires a URL value"
    go opts ("--on-error" : val : rest) = do
      pol <- parsePolicy val
      go (opts {devOnError = Just pol}) rest
    go _ ["--on-error"] = Left "--on-error requires pause or serve-stale"
    go opts ("--drain-timeout-ms" : val : rest) = do
      ms <- parsePositiveInt "--drain-timeout-ms" val
      go (opts {devDrainTimeoutMs = ms}) rest
    go _ ["--drain-timeout-ms"] = Left "--drain-timeout-ms requires a positive integer"
    go opts (arg : rest)
      | Just val <- T.stripPrefix "--host=" arg =
          if T.null (T.strip val)
            then Left "--host requires a non-empty address"
            else go (opts {devHost = T.strip val}) rest
      | Just val <- T.stripPrefix "--port=" arg = do
          p <- parsePort val
          go (opts {devPort = Just p}) rest
      | Just val <- T.stripPrefix "--vite-url=" arg =
          if T.null (T.strip val)
            then Left "--vite-url requires a non-empty URL"
            else go (opts {devViteUrl = Just (T.strip val)}) rest
      | Just val <- T.stripPrefix "--on-error=" arg = do
          pol <- parsePolicy val
          go (opts {devOnError = Just pol}) rest
      | Just val <- T.stripPrefix "--drain-timeout-ms=" arg = do
          ms <- parsePositiveInt "--drain-timeout-ms" val
          go (opts {devDrainTimeoutMs = ms}) rest
      | otherwise =
          Left ("Unknown option for dev: " <> arg)

    parsePort raw =
      case readMaybe @Int (T.unpack (T.strip raw)) of
        Just p | p >= 1 && p <= 65535 -> Right p
        _ -> Left ("Invalid --port value (expected 1..65535): " <> raw)

    parsePolicy raw =
      case T.toLower (T.strip raw) of
        "pause" -> Right PauseOnError
        "serve-stale" -> Right ServeStaleOnError
        _ -> Left ("Invalid --on-error value (expected pause or serve-stale): " <> raw)

    parsePositiveInt flagName raw =
      case readMaybe @Int (T.unpack (T.strip raw)) of
        Just n | n > 0 -> Right n
        _ -> Left ("Invalid " <> flagName <> " value (expected positive integer): " <> raw)

data ChangeKind
  = ChangedHaskell
  | ChangedHamlet
  | ChangedDotEnv
  | ChangedCabal
  deriving stock (Eq, Ord, Show)

data GhciChild = GhciChild
  { childIn :: !Handle
  , childOut :: !Handle
  , childProc :: !ProcessHandle
  , childPid :: !Int
  , childGhcPid :: !Int
  }

data ViteChild = ViteChild
  { viteProc :: !ProcessHandle
  , vitePid :: !Int
  , viteOut :: !Handle
  , viteErr :: !Handle
  , viteOutReader :: !(Async ())
  , viteErrReader :: !(Async ())
  }

data SupervisorState = SupervisorState
  { reloadStatus :: !ReloadStatus
  , lastGoodGen :: !Int
  , innerPort :: !Int
  , poolRevision :: !Int
  , lastReloadMode :: !ReloadMode
  , recompiledModules :: ![Text]
  , recompLines :: ![Text]
  , lastDetectMs :: !Double
  , lastGhcMs :: !Double
  , lastSwapMs :: !Double
  , lastDurationMs :: !Double
  , lastDiagnostic :: !(Maybe CompileDiagnostic)
  , ghciPid :: !Int
  , ghcLiveBytes :: !Word64
  , activeScopedWorkers :: !Int
  , inFlightRequests :: !Int
  }
  deriving stock (Eq, Show)

data InnerStats = InnerStats
  { statsInFlight :: !Int
  , statsActiveWorkers :: !Int
  , statsGhcLiveBytes :: !Word64
  , statsPoolRevision :: !Int
  }
  deriving stock (Eq, Show)

data ParsedReloadOutcome = ParsedReloadOutcome
  { parsedGen :: !Int
  , parsedMode :: !ReloadMode
  , parsedInnerPort :: !Int
  , parsedPoolRevision :: !Int
  , parsedSwapMs :: !Double
  , parsedWorkers :: !Int
  }
  deriving stock (Eq, Show)

initialSupervisorState :: SupervisorState
initialSupervisorState =
  SupervisorState
    { reloadStatus = Booting
    , lastGoodGen = 0
    , innerPort = 0
    , poolRevision = 0
    , lastReloadMode = InitialBoot
    , recompiledModules = []
    , recompLines = []
    , lastDetectMs = 0
    , lastGhcMs = 0
    , lastSwapMs = 0
    , lastDurationMs = 0
    , lastDiagnostic = Nothing
    , ghciPid = 0
    , ghcLiveBytes = 0
    , activeScopedWorkers = 0
    , inFlightRequests = 0
    }

classifyWatchedPath :: FilePath -> FilePath -> Maybe ChangeKind
classifyWatchedPath projRoot rawPath =
  let rel = relativizePath projRoot rawPath
      dirs = filter (/= ".") (splitDirectories rel)
      fname = takeFileName rel
      parentDir = takeDirectory rel
   in if rel == ".env" || rawPath == (projRoot </> ".env")
        then Just ChangedDotEnv
        else
          if hasIgnoredDir dirs || isFrontendAssetDir dirs || isTempFile fname
            then Nothing
            else
              if takeExtension rel == ".cabal" && (parentDir == "." || parentDir == projRoot)
                then Just ChangedCabal
                else
                  if takeExtension rel == ".hs"
                    then Just ChangedHaskell
                    else
                      if takeExtension rel == ".hamlet"
                        then Just ChangedHamlet
                        else Nothing
  where
    relativizePath root p =
      let cleanRoot = stripTrailingSlash root
          prefix = cleanRoot <> "/"
       in if not (null cleanRoot) && prefix `isPrefixOf` p
            then drop (length prefix) p
            else p

    stripTrailingSlash s =
      case reverse s of
        ('/' : rest) | not (null rest) -> stripTrailingSlash (reverse rest)
        _ -> s

    hasIgnoredDir ds =
      any
        (\d -> d == "dist-newstyle" || d == ".dist-newstyle" || d == ".git" || d == "node_modules")
        ds

    isFrontendAssetDir ds =
      case ds of
        ("resources" : "js" : _) -> True
        ("resources" : "css" : _) -> True
        _ -> False

    isTempFile name =
      let lowerName = map toLower name
       in null name
            || "." `isPrefixOf` name
            || "~" `isSuffixOf` name
            || ".swp" `isSuffixOf` lowerName
            || ".tmp" `isSuffixOf` lowerName
            || ".bak" `isSuffixOf` lowerName
            || ".sqlite" `isSuffixOf` lowerName
            || ".sqlite-wal" `isSuffixOf` lowerName
            || ".sqlite-shm" `isSuffixOf` lowerName
            || ".sqlite-journal" `isSuffixOf` lowerName
            || ".sqlite3" `isSuffixOf` lowerName
            || ".sqlite3-wal" `isSuffixOf` lowerName
            || ".sqlite3-shm" `isSuffixOf` lowerName
            || ".sqlite3-journal" `isSuffixOf` lowerName
            || ".migrate.lock" `isSuffixOf` lowerName

parseRecompiledModules :: [Text] -> [Text]
parseRecompiledModules = fst . extractRecompiledModules

extractRecompiledModules :: [Text] -> ([Text], [Text])
extractRecompiledModules ls =
  let matching = filter isCompileLine ls
      mods = foldr extractMod [] matching
   in (mods, map T.strip matching)
  where
    isCompileLine l =
      let s = T.strip l
       in "[" `T.isPrefixOf` s && " Compiling " `T.isInfixOf` s

    extractMod l acc =
      case T.breakOn " Compiling " l of
        (_, rest)
          | not (T.null rest) ->
              let after = T.stripStart (T.drop (T.length " Compiling ") rest)
                  modName = T.takeWhile (not . isSpace) after
               in if T.null modName then acc else modName : acc
        _ -> acc

parseGhcDiagnostic :: [Text] -> Maybe CompileDiagnostic
parseGhcDiagnostic ls =
  let cleaned = filter (not . T.null) (map T.stripEnd ls)
      errorLines = dropWhile (not . isErrorLine) cleaned
      primaryLoc = firstMatch parseErrorLoc cleaned
      fallbackLoc = firstMatch parseAnySourceLoc cleaned
      chosenLoc =
        case primaryLoc of
          Just loc -> Just loc
          Nothing -> fallbackLoc
      msgLines =
        if null errorLines
          then take 30 cleaned
          else take 30 errorLines
      msg = T.strip (T.unlines msgLines)
   in case chosenLoc of
        Nothing -> Nothing
        Just (fp, ln, col) ->
          Just
            CompileDiagnostic
              { filePath = fp
              , lineNum = ln
              , colNum = col
              , message = msg
              }
  where
    isErrorLine l = ": error:" `T.isInfixOf` l || "error:" `T.isInfixOf` l

    firstMatch _ [] = Nothing
    firstMatch f (x : xs) =
      case f x of
        Just r -> Just r
        Nothing -> firstMatch f xs

    parseErrorLoc l =
      let s = T.stripStart l
       in if ": error:" `T.isInfixOf` s
            then parseLocTriple s
            else Nothing

    parseAnySourceLoc l =
      let s = T.stripStart l
       in if ".hs:" `T.isInfixOf` s || ".hamlet:" `T.isInfixOf` s
            then parseLocTriple s
            else Nothing

    parseLocTriple s =
      case T.splitOn ":" s of
        (fp : lnTxt : colTxt : _) -> do
          ln <- readMaybe @Int (T.unpack lnTxt)
          col <- readMaybe @Int (T.unpack (T.takeWhile isDigit colTxt))
          pure (fp, ln, col)
        _ -> Nothing

parseCompileDiagnosticOrFallback :: [Text] -> CompileDiagnostic
parseCompileDiagnosticOrFallback ls =
  case parseGhcDiagnostic ls of
    Just diag -> diag
    Nothing ->
      let cleaned = filter (not . T.null) (map T.stripEnd ls)
       in CompileDiagnostic
            { filePath = "unknown"
            , lineNum = 0
            , colNum = 0
            , message = T.strip (T.unlines (take 30 cleaned))
            }

reloadHeaderValue :: ReloadStatus -> ByteString
reloadHeaderValue st =
  case st of
    Booting -> "booting; last-good-gen=0"
    BootFailed _ -> "boot-failed; last-good-gen=0"
    ShuttingDown -> "shutting-down"
    Reloading gen -> "reloading; last-good-gen=" <> BS8.pack (show gen)
    DrainingAndRebuilding gen -> "draining-rebuilding; last-good-gen=" <> BS8.pack (show gen)
    FailedPaused gen _ -> "failed-paused; last-good-gen=" <> BS8.pack (show gen)
    FailedServingStale gen _ -> "failed-serving-stale; stale-gen=" <> BS8.pack (show gen)
    ServingCurrent gen mode ->
      let modeTok =
            case mode of
              DrainedRebuild -> "rebuilt"
              _ -> "compatible"
       in "serving-current; gen=" <> BS8.pack (show gen) <> "; mode=" <> modeTok

injectStaleBanner :: LazyByteString -> CompileDiagnostic -> LazyByteString
injectStaleBanner rawBody diag =
  let banner =
        "<div id=\"haskavel-stale-banner\" style=\"position:fixed;top:0;left:0;right:0;z-index:99999;background:#b91c1c;color:#fff;padding:10px 16px;font-family:monospace;font-size:13px;\">"
          <> "WARNING: Serving stale code because compile failed in "
          <> escapeHtml diag.filePath
          <> ":"
          <> T.pack (show diag.lineNum)
          <> ":"
          <> T.pack (show diag.colNum)
          <> "</div>"
      txt = TE.decodeUtf8Lenient (LBS.toStrict rawBody)
   in LBS.fromStrict (TE.encodeUtf8 (insertAfterBodyOpen banner txt))
  where
    insertAfterBodyOpen banner doc =
      case T.breakOn "<body" doc of
        (_, rest)
          | T.null rest -> banner <> doc
        (beforeBody, fromBody) ->
          case T.breakOn ">" fromBody of
            (_, afterGt)
              | T.null afterGt -> banner <> doc
            (openTagPrefix, gtAndTail) ->
              beforeBody <> openTagPrefix <> ">" <> banner <> T.drop 1 gtAndTail

renderPausedErrorPage :: Int -> CompileDiagnostic -> LazyByteString
renderPausedErrorPage lastGen diag =
  renderDiagnosticHtml "Reload paused due to compile error" lastGen diag

renderDiagnosticHtml :: Text -> Int -> CompileDiagnostic -> LazyByteString
renderDiagnosticHtml heading lastGen diag =
  let html =
        "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>"
          <> escapeHtml heading
          <> "</title></head><body style=\"font-family:monospace;padding:24px;background:#111;color:#f5f5f5;\">"
          <> "<h1>"
          <> escapeHtml heading
          <> "</h1>"
          <> "<p><strong>Location:</strong> "
          <> escapeHtml diag.filePath
          <> ":"
          <> T.pack (show diag.lineNum)
          <> ":"
          <> T.pack (show diag.colNum)
          <> " (last good gen #"
          <> T.pack (show lastGen)
          <> ")</p>"
          <> "<pre style=\"white-space:pre-wrap;background:#1f2937;padding:16px;border-radius:6px;\">"
          <> escapeHtml diag.message
          <> "</pre></body></html>"
   in LBS.fromStrict (TE.encodeUtf8 html)

renderPausedErrorJson :: Int -> CompileDiagnostic -> LazyByteString
renderPausedErrorJson lastGen diag =
  renderDiagnosticJson "Reload paused due to compile error" lastGen diag

renderDiagnosticJson :: Text -> Int -> CompileDiagnostic -> LazyByteString
renderDiagnosticJson heading lastGen diag =
  encodeCanonicalJson $
    object
      [ "colNum" .= diag.colNum
      , "error" .= heading
      , "filePath" .= diag.filePath
      , "lastGoodGen" .= lastGen
      , "lineNum" .= diag.lineNum
      , "message" .= diag.message
      ]

renderReloadStatusJson :: SupervisorState -> Bool -> LazyByteString
renderReloadStatusJson st viteReady =
  let statusName :: Text
      statusName =
        case st.reloadStatus of
          Booting -> "Booting"
          ServingCurrent _ _ -> "ServingCurrent"
          Reloading _ -> "Reloading"
          DrainingAndRebuilding _ -> "DrainingAndRebuilding"
          FailedPaused _ _ -> "FailedPaused"
          FailedServingStale _ _ -> "FailedServingStale"
          BootFailed _ -> "BootFailed"
          ShuttingDown -> "ShuttingDown"
      modeName :: Text
      modeName =
        case st.lastReloadMode of
          InitialBoot -> "initial"
          CompatibleSwap -> "compatible"
          DrainedRebuild -> "rebuilt"
      diagVal :: Value
      diagVal =
        case st.lastDiagnostic of
          Nothing -> Null
          Just d ->
            object
              [ "colNum" .= d.colNum
              , "filePath" .= d.filePath
              , "lineNum" .= d.lineNum
              , "message" .= d.message
              ]
   in encodeCanonicalJson $
        object
          [ "activeScopedWorkers" .= st.activeScopedWorkers
          , "generation" .= st.lastGoodGen
          , "ghcLiveBytes" .= st.ghcLiveBytes
          , "ghciPid" .= st.ghciPid
          , "inFlightRequests" .= st.inFlightRequests
          , "lastDetectMs" .= st.lastDetectMs
          , "lastDiagnostic" .= diagVal
          , "lastDurationMs" .= st.lastDurationMs
          , "lastGhcMs" .= st.lastGhcMs
          , "lastReloadMode" .= modeName
          , "lastSwapMs" .= st.lastSwapMs
          , "poolRevision" .= st.poolRevision
          , "recompLines" .= st.recompLines
          , "recompiledModules" .= st.recompiledModules
          , "status" .= statusName
          , "viteReady" .= viteReady
          ]

data RuntimeDevConfig = RuntimeDevConfig
  { rtHost :: !Text
  , rtPort :: !Int
  , rtViteUrl :: !Text
  , rtOnError :: !CompileErrorPolicy
  , rtDrainTimeoutUs :: !Int
  , rtRuntimeTemplates :: !Bool
  }

resolveRuntimeConfig :: ProjectContext -> DevOptions -> IO RuntimeDevConfig
resolveRuntimeConfig ctx opts = do
  mPortEnv <- lookupEnv "PORT"
  mViteEnv <- lookupEnv "VITE_DEV_SERVER_URL"
  mPolicyEnv <- lookupEnv "DEV_ON_COMPILE_ERROR"
  mRtEnv <- lookupEnv "DEV_RUNTIME_TEMPLATES"
  mAppEnv <- lookupEnv "APP_ENV"
  dotEnvSrc <- loadProjectDotEnv ctx
  let lookupDotEnv k =
        case dotEnvSrc of
          Nothing -> Nothing
          Just src -> snd <$> src.lookupConfigKey k
      port =
        fromMaybe
          3000
          ( opts.devPort
              `orMaybe` (mPortEnv >>= readMaybe @Int)
              `orMaybe` (lookupDotEnv "PORT" >>= readMaybe @Int . T.unpack . T.strip)
          )
      viteUrl =
        fromMaybe
          "http://127.0.0.1:5173"
          ( opts.devViteUrl
              `orMaybe` (T.pack <$> mViteEnv)
              `orMaybe` lookupDotEnv "VITE_DEV_SERVER_URL"
          )
      policy =
        fromMaybe
          PauseOnError
          ( opts.devOnError
              `orMaybe` (mPolicyEnv >>= parsePolicyText . T.pack)
              `orMaybe` (lookupDotEnv "DEV_ON_COMPILE_ERROR" >>= parsePolicyText)
          )
      appEnvVal =
        T.toLower . T.strip $
          fromMaybe
            "development"
            ((T.pack <$> mAppEnv) `orMaybe` lookupDotEnv "APP_ENV")
      rtTplFlag =
        fromMaybe
          False
          ( (mRtEnv >>= parseBoolText . T.pack)
              `orMaybe` (lookupDotEnv "DEV_RUNTIME_TEMPLATES" >>= parseBoolText)
          )
      rtTplEnabled = appEnvVal == "development" && rtTplFlag
  pure
    RuntimeDevConfig
      { rtHost = opts.devHost
      , rtPort = port
      , rtViteUrl = viteUrl
      , rtOnError = policy
      , rtDrainTimeoutUs = opts.devDrainTimeoutMs * 1000
      , rtRuntimeTemplates = rtTplEnabled
      }
  where
    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y

    parsePolicyText t =
      case T.toLower (T.strip t) of
        "serve-stale" -> Just ServeStaleOnError
        "pause" -> Just PauseOnError
        _ -> Nothing

    parseBoolText t =
      case T.toLower (T.strip t) of
        "1" -> Just True
        "true" -> Just True
        "yes" -> Just True
        "0" -> Just False
        "false" -> Just False
        "no" -> Just False
        _ -> Nothing

loadProjectDotEnv :: ProjectContext -> IO (Maybe ConfigSource)
loadProjectDotEnv ctx = do
  let envPath = ctx.projRoot </> ".env"
  exists <- doesFileExist envPath
  if not exists
    then pure Nothing
    else do
      res <- loadConfigSource (Just envPath)
      case res of
        Right src -> pure (Just src)
        Left _ -> pure Nothing

parseHostPortFromUrl :: Text -> (String, Int)
parseHostPortFromUrl rawUrl =
  let trimmed = T.strip rawUrl
      (isHttps, withoutScheme) =
        case T.stripPrefix "https://" trimmed of
          Just rest -> (True, rest)
          Nothing ->
            case T.stripPrefix "http://" trimmed of
              Just rest -> (False, rest)
              Nothing -> (False, trimmed)
      authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') withoutScheme
      defaultPort = if isHttps then 443 else 80
   in if T.null authority
        then ("127.0.0.1", 5173)
        else case T.stripPrefix "[" authority of
          Just rest ->
            case T.breakOn "]" rest of
              (hostPart, afterBracket) ->
                let portPart = T.dropWhile (== ':') (T.drop 1 afterBracket)
                    portNum = fromMaybe defaultPort (readMaybe @Int (T.unpack portPart))
                 in (if T.null hostPart then "::1" else T.unpack hostPart, portNum)
          Nothing ->
            case T.breakOnEnd ":" authority of
              ("", hostOnly) ->
                (T.unpack hostOnly, defaultPort)
              (hostWithColon, portTxt) ->
                let hostPart = T.dropEnd 1 hostWithColon
                    portNum = fromMaybe defaultPort (readMaybe @Int (T.unpack portTxt))
                 in (if T.null hostPart then "127.0.0.1" else T.unpack hostPart, portNum)

buildDevChildEnv :: [(String, String)] -> Text -> Text -> Int -> [(String, String)]
buildDevChildEnv baseEnv viteUrl host port =
  let appOrigin = "http://" <> T.unpack host <> ":" <> show port
      filtered = filter (\(k, _) -> k /= "VITE_DEV_SERVER_URL" && k /= "APP_BASE_URL") baseEnv
   in ("VITE_DEV_SERVER_URL", T.unpack viteUrl)
        : ("APP_BASE_URL", appOrigin)
        : filtered

runDevCommand :: ProjectContext -> DevOptions -> IO ExitCode
runDevCommand ctx opts = do
  hSetBuffering stderr LineBuffering
  rtCfg <- resolveRuntimeConfig ctx opts
  let shouldRunVite = not opts.devNoVite && ctx.projHasVite
  if opts.devNoVite
    then logInfo "Vite child disabled (--no-vite); running GHCi reload supervisor only."
    else
      if not ctx.projHasVite
        then
          logInfo
            ( "Vite configuration (package.json and vite.config.ts) was not detected in "
                <> T.pack ctx.projRoot
                <> "; running GHCi reload supervisor only."
            )
        else
          logInfo
            ( "Starting Vite 6 HMR child process (target "
                <> rtCfg.rtViteUrl
                <> ") in "
                <> T.pack ctx.projRoot
            )

  stateVar <- newTVarIO initialSupervisorState
  outerInFlightVar <- newTVarIO (0 :: Int)
  childVar <- newTVarIO (Nothing :: Maybe GhciChild)
  viteChildVar <- newTVarIO (Nothing :: Maybe ViteChild)
  viteReadyVar <- newTVarIO False
  exitCodeVar <- newTVarIO ExitSuccess
  reloadLock <- newMVar ()
  pendingChangesVar <- newTVarIO (Nothing :: Maybe (Word64, Set ChangeKind))
  shutdownSignal <- newEmptyTMVarIO

  let triggerShutdown = void (atomically (tryPutTMVar shutdownSignal ()))
  _ <- installHandler sigINT (Catch triggerShutdown) Nothing
  _ <- installHandler sigTERM (Catch triggerShutdown) Nothing

  mViteStartErr <-
    if shouldRunVite
      then do
        spawnRes <- try @SomeException (spawnViteChild ctx rtCfg)
        case spawnRes of
          Left ex -> do
            logInfo ("Failed to start Vite child process: " <> T.pack (show ex))
            pure (Just (ExitFailure 1))
          Right vc -> do
            atomically (writeTVar viteChildVar (Just vc))
            pure Nothing
      else pure Nothing

  case mViteStartErr of
    Just failCode -> pure failCode
    Nothing -> do
      logInfo
        ( "Starting haskavel dev outer HTTP gate on http://"
            <> rtCfg.rtHost
            <> ":"
            <> T.pack (show rtCfg.rtPort)
            <> " (target "
            <> ctx.projLibTarget
            <> ")"
        )

      let warpSettings =
            Warp.setPort rtCfg.rtPort $
              Warp.setHost (fromString (T.unpack rtCfg.rtHost)) Warp.defaultSettings

          shutdownAll = do
            atomically $
              modifyTVar' stateVar (\s -> s {reloadStatus = ShuttingDown})
            drainOuterInFlight (min 3_000_000 rtCfg.rtDrainTimeoutUs) outerInFlightVar
            mVite <- readTVarIO viteChildVar
            case mVite of
              Nothing -> pure ()
              Just vc -> do
                stopViteChild vc
                atomically $ do
                  writeTVar viteChildVar Nothing
                  writeTVar viteReadyVar False
            withMVar reloadLock $ \_ -> do
              mChild <- readTVarIO childVar
              case mChild of
                Nothing -> pure ()
                Just ch -> do
                  stopGhciChild ch
                  atomically (writeTVar childVar Nothing)

      withManager $ \fsMgr -> do
        let appDir = ctx.projRoot </> "app"
            viewsDir = ctx.projRoot </> "resources" </> "views"

            recordEvent :: Event -> IO ()
            recordEvent ev =
              case classifyWatchedPath ctx.projRoot (eventPath ev) of
                Nothing -> pure ()
                Just kind -> do
                  nowNs <- getMonotonicTimeNSec
                  atomically $
                    modifyTVar' pendingChangesVar $ \mCur ->
                      case mCur of
                        Nothing -> Just (nowNs, Set.singleton kind)
                        Just (firstNs, ks) -> Just (firstNs, Set.insert kind ks)

        hasApp <- doesDirectoryExist appDir
        when hasApp (void (watchTree fsMgr appDir (const True) recordEvent))
        hasViews <- doesDirectoryExist viewsDir
        when hasViews (void (watchTree fsMgr viewsDir (const True) recordEvent))
        void (watchDir fsMgr ctx.projRoot (const True) recordEvent)

        viteMonitorAsync <-
          async $ do
            mVite <- readTVarIO viteChildVar
            case mVite of
              Nothing -> pure ()
              Just vc ->
                monitorViteChild vc rtCfg viteReadyVar stateVar exitCodeVar shutdownSignal

        bootAsync <- async $
          withMVar reloadLock $ \_ ->
            spawnAndBootChild ctx rtCfg stateVar childVar

        watcherAsync <- async $
          debounceLoop pendingChangesVar $ \firstEventNs kinds ->
            withMVar reloadLock $ \_ -> do
              latestRtCfg <- resolveRuntimeConfig ctx opts
              handleChangeBatch ctx latestRtCfg stateVar childVar firstEventNs kinds

        let cleanup = do
              cancel viteMonitorAsync
              cancel watcherAsync
              cancel bootAsync
              shutdownAll
              logInfo "Development server stopped cleanly."

            runHttpServer =
              Warp.runSettings
                warpSettings
                (outerGateApp stateVar outerInFlightVar rtCfg.rtDrainTimeoutUs viteReadyVar)

        finally
          (race_ runHttpServer (atomically (takeTMVar shutdownSignal)))
          cleanup
      readTVarIO exitCodeVar

debounceLoop ::
  TVar (Maybe (Word64, Set ChangeKind)) -> (Word64 -> Set ChangeKind -> IO ()) -> IO ()
debounceLoop pendingVar onBatch = forever $ do
  (firstNs, _) <- atomically $ do
    mVal <- readTVar pendingVar
    case mVal of
      Nothing -> check False >> pure (0, Set.empty)
      Just x -> pure x
  threadDelay 50_000
  mBatch <- atomically (swapTVar pendingVar Nothing)
  case mBatch of
    Nothing -> pure ()
    Just (_, kinds) ->
      onBatch firstNs kinds `catch` \(ex :: SomeException) ->
        case fromException @SomeAsyncException ex of
          Just _ -> throwIO ex
          Nothing -> logInfo ("Reload worker caught exception: " <> T.pack (show ex))

spawnViteChild :: ProjectContext -> RuntimeDevConfig -> IO ViteChild
spawnViteChild ctx rtCfg = do
  baseEnv <- getEnvironment
  let (vHost, vPort) = parseHostPortFromUrl rtCfg.rtViteUrl
      childEnv = buildDevChildEnv baseEnv rtCfg.rtViteUrl rtCfg.rtHost rtCfg.rtPort
      cp =
        (proc "npm" ["run", "dev", "--", "--host", vHost, "--port", show vPort, "--strictPort"])
          { cwd = Just ctx.projRoot
          , env = Just childEnv
          , std_in = NoStream
          , std_out = CreatePipe
          , std_err = CreatePipe
          , create_group = True
          }
  (_, mOut, mErr, ph) <- createProcess cp
  hOut <- maybe (fail "Missing Vite stdout handle") pure mOut
  hErr <- maybe (fail "Missing Vite stderr handle") pure mErr
  hSetBuffering hOut LineBuffering
  hSetBuffering hErr LineBuffering
  mPid <- getPid ph
  let vPid = maybe 0 fromIntegral mPid
  outReader <- async (pumpViteHandle hOut)
  errReader <- async (pumpViteHandle hErr)
  pure
    ViteChild
      { viteProc = ph
      , vitePid = vPid
      , viteOut = hOut
      , viteErr = hErr
      , viteOutReader = outReader
      , viteErrReader = errReader
      }

pumpViteHandle :: Handle -> IO ()
pumpViteHandle h = loop `catch` \(_ :: SomeException) -> pure ()
  where
    loop = do
      eof <- hIsEOF h
      unless eof $ do
        line <- T.pack <$> hGetLine h
        logVite line
        loop

monitorViteChild ::
  ViteChild ->
  RuntimeDevConfig ->
  TVar Bool ->
  TVar SupervisorState ->
  TVar ExitCode ->
  TMVar () ->
  IO ()
monitorViteChild vc rtCfg viteReadyVar stateVar exitCodeVar shutdownSignal = do
  let (vHost, vPort) = parseHostPortFromUrl rtCfg.rtViteUrl
      pollReadiness :: Int -> IO Bool
      pollReadiness attemptsLeft
        | attemptsLeft <= 0 = do
            failVite
              ( "Vite 6 child failed to bind "
                  <> rtCfg.rtViteUrl
                  <> " within 15.0s; shutting down dev server."
              )
            pure False
        | otherwise = do
            mExit <- getProcessExitCode vc.viteProc
            case mExit of
              Just rc -> do
                st <- readTVarIO stateVar
                unless (st.reloadStatus == ShuttingDown) $
                  failVite
                    ( "Vite 6 child exited prematurely with "
                        <> renderExitCode rc
                        <> " before becoming ready on "
                        <> rtCfg.rtViteUrl
                        <> " (check whether the port is already in use under strictPort: true); shutting down dev server."
                    )
                pure False
              Nothing -> do
                ready <- checkTcpReady vHost vPort
                if ready
                  then do
                    atomically (writeTVar viteReadyVar True)
                    logInfo ("Vite 6 HMR ready on " <> rtCfg.rtViteUrl)
                    pure True
                  else do
                    threadDelay 100_000
                    pollReadiness (attemptsLeft - 1)
  isReady <- pollReadiness (150 :: Int)
  when isReady $ do
    rc <- waitForProcess vc.viteProc
    st <- readTVarIO stateVar
    atomically (writeTVar viteReadyVar False)
    unless (st.reloadStatus == ShuttingDown) $
      failVite
        ( "Vite 6 child exited unexpectedly with "
            <> renderExitCode rc
            <> "; shutting down dev server."
        )
  where
    failVite msg = do
      logInfo msg
      atomically $ do
        writeTVar viteReadyVar False
        writeTVar exitCodeVar (ExitFailure 1)
        void (tryPutTMVar shutdownSignal ())

    renderExitCode ExitSuccess = "exit code 0"
    renderExitCode (ExitFailure n) = "exit code " <> T.pack (show n)

checkTcpReady :: String -> Int -> IO Bool
checkTcpReady host port = do
  res <- try @SomeException $ do
    let hints = defaultHints {addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just host) (Just (show port))
    case addrs of
      [] -> pure False
      (addr : _) ->
        bracket (openSocket addr) close $ \sock -> do
          connect sock (addrAddress addr)
          pure True
  case res of
    Right True -> pure True
    _ -> pure False

stopViteChild :: ViteChild -> IO ()
stopViteChild vc = do
  mExit <- getProcessExitCode vc.viteProc
  case mExit of
    Just _ -> pure ()
    Nothing -> do
      when (vc.vitePid > 0) $
        void (try @SomeException (signalProcessGroup sigTERM (fromIntegral vc.vitePid)))
      exitedTerm <- waitForExitWithTimeout vc.viteProc 2_000_000
      unless exitedTerm $ do
        when (vc.vitePid > 0) $
          void (try @SomeException (signalProcessGroup sigKILL (fromIntegral vc.vitePid)))
        void (try @SomeException (terminateProcess vc.viteProc))
      void (try @SomeException (waitForProcess vc.viteProc))
  void (try @SomeException (hClose vc.viteOut))
  void (try @SomeException (hClose vc.viteErr))
  void (try @SomeException (cancel vc.viteOutReader))
  void (try @SomeException (cancel vc.viteErrReader))

spawnGhciChild :: ProjectContext -> RuntimeDevConfig -> IO GhciChild
spawnGhciChild ctx rtCfg = do
  baseEnv <- getEnvironment
  hasProjFile <- doesFileExist (ctx.projCabalProjectRoot </> "cabal.project")
  let childEnv = buildDevChildEnv baseEnv rtCfg.rtViteUrl rtCfg.rtHost rtCfg.rtPort
      (shellCmd, shellArgs) =
        if hasProjFile
          then
            ( "exec cabal repl --project-file=\"$2\" --builddir=\"$3\" \"$1\" --repl-options=-v1 --repl-options=+RTS --repl-options=-T --repl-options=-RTS 2>&1"
            ,
              [ T.unpack ctx.projLibTarget
              , ctx.projCabalProjectRoot </> "cabal.project"
              , ctx.projCabalProjectRoot </> "dist-newstyle"
              ]
            )
          else
            ( "exec cabal repl \"$1\" --repl-options=-v1 --repl-options=+RTS --repl-options=-T --repl-options=-RTS 2>&1"
            , [T.unpack ctx.projLibTarget]
            )
      cp =
        (proc "sh" (["-c", shellCmd, "--"] <> shellArgs))
          { cwd = Just ctx.projRoot
          , env = Just childEnv
          , std_in = CreatePipe
          , std_out = CreatePipe
          , std_err = Inherit
          , create_group = True
          }
  (mIn, mOut, _, ph) <- createProcess cp
  hIn <- maybe (fail "Missing GHCi stdin handle") pure mIn
  hOut <- maybe (fail "Missing GHCi stdout handle") pure mOut
  hSetBuffering hIn NoBuffering
  hSetBuffering hOut LineBuffering
  mPid <- getPid ph
  let rootPid = maybe 0 fromIntegral mPid
  pure
    GhciChild
      { childIn = hIn
      , childOut = hOut
      , childProc = ph
      , childPid = rootPid
      , childGhcPid = rootPid
      }

findLeafGhcPid :: Int -> IO Int
findLeafGhcPid rootPid
  | rootPid <= 0 = pure 0
  | otherwise = go rootPid (0 :: Int)
  where
    go pid depth
      | depth > 6 = pure pid
      | otherwise = do
          res <-
            try @SomeException (readProcessWithExitCode "pgrep" ["-P", show pid] "")
          case res of
            Left _ -> pure pid
            Right (_, out, _) ->
              case mapMaybeRead (lines out) of
                [] -> pure pid
                childPids -> go (lastPid childPids) (depth + 1)

    lastPid [x] = x
    lastPid (_ : xs) = lastPid xs
    lastPid [] = 0

    mapMaybeRead :: [String] -> [Int]
    mapMaybeRead = foldr (\s acc -> maybe acc (: acc) (readMaybe s)) []

sendGhciAndRead :: GhciChild -> Text -> IO [Text]
sendGhciAndRead ch cmd = do
  hPutStr ch.childIn (T.unpack cmd <> "\n")
  hFlush ch.childIn
  readUntilPrompt ch.childOut []

readUntilPrompt :: Handle -> [Text] -> IO [Text]
readUntilPrompt hOut acc = do
  eof <- hIsEOF hOut
  if eof
    then pure (reverse acc)
    else do
      rawLine <- T.pack <$> hGetLine hOut
      let stripped = T.strip rawLine
      if stripped == promptSentinel || promptSentinel `T.isSuffixOf` stripped
        then
          let before = T.strip (T.dropEnd (T.length promptSentinel) stripped)
              finalAcc = if T.null before then acc else before : acc
           in pure (reverse finalAcc)
        else readUntilPrompt hOut (rawLine : acc)

spawnAndBootChild ::
  ProjectContext ->
  RuntimeDevConfig ->
  TVar SupervisorState ->
  TVar (Maybe GhciChild) ->
  IO ()
spawnAndBootChild ctx rtCfg stateVar childVar = do
  tStart <- getMonotonicTimeNSec
  atomically $ modifyTVar' stateVar (\s -> s {reloadStatus = Booting})
  ch0 <- spawnGhciChild ctx rtCfg
  atomically (writeTVar childVar (Just ch0))
  bootAttempt <-
    try @IOException $ do
      bootLines <- sendGhciAndRead ch0 (":set prompt \"" <> promptSentinel <> "\\n\"")
      _ <- sendGhciAndRead ch0 ":set prompt-cont \"\""
      pure bootLines
  case bootAttempt of
    Left ex -> do
      stopGhciChild ch0
      atomically (writeTVar childVar Nothing)
      let diag =
            CompileDiagnostic
              { filePath = "app/Dev.hs"
              , lineNum = 1
              , colNum = 1
              , message = "GHCi child exited during initial boot: " <> T.pack (show ex)
              }
      atomically $
        modifyTVar' stateVar $ \s ->
          s
            { reloadStatus = BootFailed diag
            , lastDiagnostic = Just diag
            }
      logInfo $
        "INITIAL BOOT FAILED (GHCi child pipe closed). Watching for changes. Detail: "
          <> T.take 300 diag.message
    Right bootLines -> do
      ghcPidFound <- findLeafGhcPid ch0.childPid
      let ch = ch0 {childGhcPid = ghcPidFound}
      atomically $ do
        writeTVar childVar (Just ch)
        modifyTVar' stateVar (\s -> s {ghciPid = ghcPidFound})

      let (recompiled, rLines) = extractRecompiledModules bootLines
      if hasCompileSuccess bootLines
        then do
          tSwap0 <- getMonotonicTimeNSec
          reloadAttempt <- try @IOException (sendGhciAndRead ch "Dev.devReloadJson")
          case reloadAttempt of
            Left ex -> do
              stopGhciChild ch
              atomically (writeTVar childVar Nothing)
              let diag =
                    CompileDiagnostic
                      { filePath = "app/Dev.hs"
                      , lineNum = 1
                      , colNum = 1
                      , message = "GHCi child exited during devReloadJson: " <> T.pack (show ex)
                      }
              atomically $
                modifyTVar' stateVar $ \s ->
                  s
                    { reloadStatus = BootFailed diag
                    , lastDiagnostic = Just diag
                    }
              logInfo $
                "INITIAL BOOT FAILED (GHCi child exited during boot reload). Detail: "
                  <> T.take 300 diag.message
            Right reloadLines -> do
              tSwap1 <- getMonotonicTimeNSec
              let totalMs = elapsedMs tStart tSwap1
                  ghcMs = elapsedMs tStart tSwap0
              case parseReloadOutcome reloadLines of
                Right out -> do
                  atomically $
                    modifyTVar' stateVar $ \s ->
                      s
                        { reloadStatus = ServingCurrent out.parsedGen out.parsedMode
                        , lastGoodGen = out.parsedGen
                        , innerPort = out.parsedInnerPort
                        , poolRevision = out.parsedPoolRevision
                        , lastReloadMode = out.parsedMode
                        , recompiledModules = recompiled
                        , recompLines = rLines
                        , lastDetectMs = 0
                        , lastGhcMs = ghcMs
                        , lastSwapMs = out.parsedSwapMs
                        , lastDurationMs = totalMs
                        , lastDiagnostic = Nothing
                        , ghciPid = ghcPidFound
                        , activeScopedWorkers = out.parsedWorkers
                        }
                  logInfo $
                    "Reloaded gen #"
                      <> T.pack (show out.parsedGen)
                      <> " (initial boot, "
                      <> T.pack (show (length recompiled))
                      <> " modules, "
                      <> formatMs totalMs
                      <> " ms). Serving current code on http://"
                      <> rtCfg.rtHost
                      <> ":"
                      <> T.pack (show rtCfg.rtPort)
                Left errMsg -> do
                  let diag =
                        CompileDiagnostic
                          { filePath = "app/Dev.hs"
                          , lineNum = 1
                          , colNum = 1
                          , message = errMsg
                          }
                  atomically $
                    modifyTVar' stateVar $ \s ->
                      s
                        { reloadStatus = BootFailed diag
                        , lastDiagnostic = Just diag
                        }
                  logInfo $
                    "INITIAL BOOT FAILED (HTTP returns 503 diagnostic). Watching for changes. Detail: "
                      <> T.take 300 diag.message
        else do
          let diag = parseCompileDiagnosticOrFallback bootLines
          atomically $
            modifyTVar' stateVar $ \s ->
              s
                { reloadStatus = BootFailed diag
                , lastDiagnostic = Just diag
                }
          logInfo $
            "INITIAL BOOT FAILED (HTTP returns 503 diagnostic). Watching for changes. Detail: "
              <> T.take 300 diag.message

handleChangeBatch ::
  ProjectContext ->
  RuntimeDevConfig ->
  TVar SupervisorState ->
  TVar (Maybe GhciChild) ->
  Word64 ->
  Set ChangeKind ->
  IO ()
handleChangeBatch ctx rtCfg stateVar childVar firstEventNs kinds = do
  tDispatch <- getMonotonicTimeNSec
  let detectMs = elapsedMs firstEventNs tDispatch
  curState <- readTVarIO stateVar
  mChild <- readTVarIO childVar

  case mChild of
    Nothing -> spawnAndBootChild ctx rtCfg stateVar childVar
    Just ch -> do
      mChildExit <- getProcessExitCode ch.childProc
      case mChildExit of
        Just exitCode -> do
          logInfo
            ( "GHCi child process exited unexpectedly ("
                <> T.pack (show exitCode)
                <> "); restarting child GHCi session cleanly."
            )
          stopGhciChild ch
          atomically (writeTVar childVar Nothing)
          spawnAndBootChild ctx rtCfg stateVar childVar
        Nothing
          | Set.member ChangedCabal kinds -> do
              logInfo
                (T.pack (takeFileName ctx.projCabalFile) <> " changed; restarting child GHCi session cleanly.")
              stopGhciChild ch
              atomically (writeTVar childVar Nothing)
              spawnAndBootChild ctx rtCfg stateVar childVar
          | rtCfg.rtRuntimeTemplates
              && kinds == Set.singleton ChangedHamlet
              && curState.lastGoodGen > 0
              && isServingState curState.reloadStatus -> do
              tDone <- getMonotonicTimeNSec
              let nextGen = curState.lastGoodGen + 1
                  totalMs = elapsedMs firstEventNs tDone
              atomically $
                modifyTVar' stateVar $ \s ->
                  s
                    { reloadStatus = ServingCurrent nextGen CompatibleSwap
                    , lastGoodGen = nextGen
                    , lastReloadMode = CompatibleSwap
                    , recompiledModules = []
                    , recompLines = ["[runtime template mode] 0 Haskell modules recompiled"]
                    , lastDetectMs = detectMs
                    , lastGhcMs = 0
                    , lastSwapMs = 0
                    , lastDurationMs = totalMs
                    , lastDiagnostic = Nothing
                    }
              logInfo $
                "Reloaded gen #"
                  <> T.pack (show nextGen)
                  <> " (runtime template swap, 0 modules, "
                  <> formatMs totalMs
                  <> " ms). Serving current code on http://"
                  <> rtCfg.rtHost
                  <> ":"
                  <> T.pack (show rtCfg.rtPort)
          | kinds == Set.singleton ChangedDotEnv
              && curState.lastGoodGen > 0
              && isServingState curState.reloadStatus ->
              recoverOnChildIoError ch $ do
                atomically $
                  modifyTVar' stateVar (\s -> s {reloadStatus = DrainingAndRebuilding s.lastGoodGen})
                reloadLines <- sendGhciAndRead ch "Dev.devReloadJson"
                tEnd <- getMonotonicTimeNSec
                let totalMs = elapsedMs firstEventNs tEnd
                applyReloadOutcome
                  rtCfg
                  stateVar
                  curState.lastGoodGen
                  reloadLines
                  []
                  []
                  detectMs
                  0
                  totalMs
          | otherwise ->
              recoverOnChildIoError ch $ do
                atomically $
                  modifyTVar' stateVar (\s -> s {reloadStatus = Reloading s.lastGoodGen})
                tGhc0 <- getMonotonicTimeNSec
                ghciLines <- sendGhciAndRead ch ":reload"
                tGhc1 <- getMonotonicTimeNSec
                let ghcMs = elapsedMs tGhc0 tGhc1
                    (recompiled, rLines) = extractRecompiledModules ghciLines

                if any isBootStoreModule recompiled
                  then do
                    logInfo "BootStore recompiled (shell ABI change); restarting child GHCi session cleanly."
                    stopGhciChild ch
                    atomically (writeTVar childVar Nothing)
                    spawnAndBootChild ctx rtCfg stateVar childVar
                  else
                    if hasCompileSuccess ghciLines
                      then do
                        reloadLines <- sendGhciAndRead ch "Dev.devReloadJson"
                        tEnd <- getMonotonicTimeNSec
                        let totalMs = elapsedMs firstEventNs tEnd
                        applyReloadOutcome
                          rtCfg
                          stateVar
                          curState.lastGoodGen
                          reloadLines
                          recompiled
                          rLines
                          detectMs
                          ghcMs
                          totalMs
                      else do
                        let diag = parseCompileDiagnosticOrFallback ghciLines
                        applyCompileFailure
                          stateVar
                          rtCfg.rtOnError
                          curState.lastGoodGen
                          diag
                          recompiled
                          rLines
                          detectMs
                          ghcMs
  where
    isBootStoreModule modName =
      modName == "BootStore" || ".BootStore" `T.isSuffixOf` modName

    recoverOnChildIoError :: GhciChild -> IO () -> IO ()
    recoverOnChildIoError ch action =
      action `catch` \(ex :: IOException) -> do
        logInfo
          ( "GHCi child pipe failed ("
              <> T.pack (show ex)
              <> "); restarting child GHCi session cleanly."
          )
        stopGhciChild ch
        atomically (writeTVar childVar Nothing)
        spawnAndBootChild ctx rtCfg stateVar childVar

applyReloadOutcome ::
  RuntimeDevConfig ->
  TVar SupervisorState ->
  Int ->
  [Text] ->
  [Text] ->
  [Text] ->
  Double ->
  Double ->
  Double ->
  IO ()
applyReloadOutcome rtCfg stateVar lastGen reloadLines recompiled rLines detectMs ghcMs totalMs =
  case parseReloadOutcome reloadLines of
    Right out -> do
      let modeLabel =
            case out.parsedMode of
              InitialBoot -> "initial boot"
              CompatibleSwap -> "compatible swap"
              DrainedRebuild -> "drained rebuild"
      atomically $
        modifyTVar' stateVar $ \s ->
          s
            { reloadStatus = ServingCurrent out.parsedGen out.parsedMode
            , lastGoodGen = out.parsedGen
            , innerPort = out.parsedInnerPort
            , poolRevision = out.parsedPoolRevision
            , lastReloadMode = out.parsedMode
            , recompiledModules = recompiled
            , recompLines = rLines
            , lastDetectMs = detectMs
            , lastGhcMs = ghcMs
            , lastSwapMs = out.parsedSwapMs
            , lastDurationMs = totalMs
            , lastDiagnostic = Nothing
            , activeScopedWorkers = out.parsedWorkers
            }
      logInfo $
        "Reloaded gen #"
          <> T.pack (show out.parsedGen)
          <> " ("
          <> modeLabel
          <> ", "
          <> T.pack (show (length recompiled))
          <> " module(s), "
          <> formatMs totalMs
          <> " ms). Serving current code on http://"
          <> rtCfg.rtHost
          <> ":"
          <> T.pack (show rtCfg.rtPort)
    Left errMsg -> do
      let diag =
            CompileDiagnostic
              { filePath = "app/Dev.hs"
              , lineNum = 1
              , colNum = 1
              , message = errMsg
              }
      applyCompileFailure stateVar rtCfg.rtOnError lastGen diag recompiled rLines detectMs ghcMs

applyCompileFailure ::
  TVar SupervisorState ->
  CompileErrorPolicy ->
  Int ->
  CompileDiagnostic ->
  [Text] ->
  [Text] ->
  Double ->
  Double ->
  IO ()
applyCompileFailure stateVar policy lastGen diag recompiled rLines detectMs ghcMs = do
  let loc = diag.filePath <> ":" <> T.pack (show diag.lineNum) <> ":" <> T.pack (show diag.colNum)
  if lastGen <= 0
    then do
      atomically $
        modifyTVar' stateVar $ \s ->
          s
            { reloadStatus = BootFailed diag
            , recompiledModules = recompiled
            , recompLines = rLines
            , lastDetectMs = detectMs
            , lastGhcMs = ghcMs
            , lastDiagnostic = Just diag
            }
      logInfo "INITIAL BOOT FAILED (HTTP returns 503 diagnostic). Watching for changes."
    else case policy of
      ServeStaleOnError -> do
        atomically $
          modifyTVar' stateVar $ \s ->
            s
              { reloadStatus = FailedServingStale lastGen diag
              , recompiledModules = recompiled
              , recompLines = rLines
              , lastDetectMs = detectMs
              , lastGhcMs = ghcMs
              , lastDiagnostic = Just diag
              }
        logInfo $
          "RELOAD FAILED in "
            <> loc
            <> ". WARNING: Last good app (gen #"
            <> T.pack (show lastGen)
            <> ") is STILL SERVING STALE CODE. Fix compile error to advance to gen #"
            <> T.pack (show (lastGen + 1))
            <> "."
      PauseOnError -> do
        atomically $
          modifyTVar' stateVar $ \s ->
            s
              { reloadStatus = FailedPaused lastGen diag
              , recompiledModules = recompiled
              , recompLines = rLines
              , lastDetectMs = detectMs
              , lastGhcMs = ghcMs
              , lastDiagnostic = Just diag
              }
        logInfo $
          "RELOAD FAILED in "
            <> loc
            <> ". Application PAUSED (gen #"
            <> T.pack (show lastGen)
            <> " is NOT serving; HTTP returns 503 diagnostic). Waiting for file save."

stopGhciChild :: GhciChild -> IO ()
stopGhciChild ch = do
  void $
    try @SomeException $ do
      hPutStr ch.childIn "Dev.devShutdown\n:quit\n"
      hFlush ch.childIn
  exitedCleanly <- waitForExitWithTimeout ch.childProc 3_000_000
  unless exitedCleanly $ do
    when (ch.childPid > 0) $
      void (try @SomeException (signalProcessGroup sigTERM (fromIntegral ch.childPid)))
    exitedTerm <- waitForExitWithTimeout ch.childProc 2_000_000
    unless exitedTerm $ do
      when (ch.childPid > 0) $
        void (try @SomeException (signalProcessGroup sigKILL (fromIntegral ch.childPid)))
      void (try @SomeException (terminateProcess ch.childProc))
    void (try @SomeException (waitForProcess ch.childProc))
  void (try @SomeException (hClose ch.childIn))
  void (try @SomeException (hClose ch.childOut))

waitForExitWithTimeout :: ProcessHandle -> Int -> IO Bool
waitForExitWithTimeout ph totalMicros = go (max 1 (totalMicros `div` 50_000))
  where
    go n
      | n <= 0 = pure False
      | otherwise = do
          mCode <- getProcessExitCode ph
          case mCode of
            Just _ -> pure True
            Nothing -> threadDelay 50_000 >> go (n - 1)

drainOuterInFlight :: Int -> TVar Int -> IO ()
drainOuterInFlight timeoutMicros var = do
  timedOut <- registerDelay (max 1 timeoutMicros)
  atomically $
    (readTVar var >>= \n -> check (n <= 0))
      `orElse` (readTVar timedOut >>= check)

isServingState :: ReloadStatus -> Bool
isServingState (ServingCurrent _ _) = True
isServingState _ = False

hasCompileSuccess :: [Text] -> Bool
hasCompileSuccess ls =
  any ("Ok," `T.isPrefixOf`) (map T.strip ls)
    && not (any ("Failed," `T.isPrefixOf`) (map T.strip ls))

parseReloadOutcome :: [Text] -> Either Text ParsedReloadOutcome
parseReloadOutcome ls =
  case filter (reloadJsonPrefix `T.isPrefixOf`) (map T.strip ls) of
    [] -> Left (T.strip (T.unlines (take 20 ls)))
    (line : _) ->
      let rawJson = LBS.fromStrict (TE.encodeUtf8 (T.drop (T.length reloadJsonPrefix) line))
       in case eitherDecode @Value rawJson of
            Left err -> Left ("Failed to decode devReloadJson output: " <> T.pack err)
            Right val ->
              case parseEither parseObj val of
                Left err -> Left (T.pack err)
                Right out -> Right out
  where
    parseObj :: Value -> Parser ParsedReloadOutcome
    parseObj (Object o) = do
      gen <- o .: "generation"
      modeTxt <- o .: "mode" :: Parser Text
      iPort <- o .: "innerPort"
      pRev <- o .: "poolRevision"
      sMs <- o .: "swapMs"
      workers <- o .: "activeScopedWorkers"
      let mode =
            case modeTxt of
              "initial" -> InitialBoot
              "rebuilt" -> DrainedRebuild
              _ -> CompatibleSwap
      pure
        ParsedReloadOutcome
          { parsedGen = gen
          , parsedMode = mode
          , parsedInnerPort = iPort
          , parsedPoolRevision = pRev
          , parsedSwapMs = sMs
          , parsedWorkers = workers
          }
    parseObj _ = fail "Expected JSON object from devReloadJson"

outerGateApp :: TVar SupervisorState -> TVar Int -> Int -> TVar Bool -> Wai.Application
outerGateApp stateVar outerInFlightVar drainTimeoutUs viteReadyVar req respond =
  case (Wai.requestMethod req, Wai.pathInfo req) of
    (m, ["__dev", "reload-status"])
      | m == methodGet -> do
          st <- readTVarIO stateVar
          viteReady <- readTVarIO viteReadyVar
          mStats <-
            if st.innerPort > 0
              then fetchInnerStats st.innerPort
              else pure Nothing
          let enriched =
                case mStats of
                  Nothing -> st
                  Just stats ->
                    st
                      { poolRevision = stats.statsPoolRevision
                      , ghcLiveBytes = stats.statsGhcLiveBytes
                      , activeScopedWorkers = stats.statsActiveWorkers
                      , inFlightRequests = stats.statsInFlight
                      }
          respond $
            Wai.responseLBS
              status200
              [(hContentType, "application/json; charset=utf-8")]
              (renderReloadStatusJson enriched viteReady)
    (m, ["__dev", "gc"])
      | m == methodPost -> do
          st <- readTVarIO stateVar
          if st.innerPort <= 0
            then
              respond $
                Wai.responseLBS
                  status503
                  [(hContentType, "application/json; charset=utf-8")]
                  (encodeCanonicalJson (object ["error" .= ("Inner server is not booted" :: Text)]))
            else do
              res <- proxyHttpLocal st.innerPort "POST" "/__inner/gc" [] ""
              case res of
                Left err ->
                  respond $
                    Wai.responseLBS
                      status503
                      [(hContentType, "application/json; charset=utf-8")]
                      (encodeCanonicalJson (object ["error" .= err]))
                Right (stCode, hdrs, body) ->
                  let cleaned = filter (not . isHopByHop . fst) hdrs
                   in respond (Wai.responseLBS stCode cleaned body)
    (_, "__inner" : _) ->
      respond $
        Wai.responseLBS
          status404
          [(hContentType, "text/plain; charset=utf-8")]
          "Not Found"
    _ -> do
      st <- waitWhileTransitioning stateVar drainTimeoutUs
      if isSseProxyRequest req
        then dispatchByState stateVar st req respond
        else
          bracket_
            (atomically (modifyTVar' outerInFlightVar (+ 1)))
            (atomically (modifyTVar' outerInFlightVar (subtract 1)))
            (dispatchByState stateVar st req respond)

isSseProxyRequest :: Wai.Request -> Bool
isSseProxyRequest req =
  Wai.pathInfo req == ["broadcasting", "stream"]
    || maybe
      False
      (\v -> "text/event-stream" `BS8.isInfixOf` BS8.map toLower v)
      (lookup hAccept (Wai.requestHeaders req))

waitWhileTransitioning :: TVar SupervisorState -> Int -> IO SupervisorState
waitWhileTransitioning stateVar timeoutMicros = do
  timedOut <- registerDelay (max 1 timeoutMicros)
  atomically $ do
    st <- readTVar stateVar
    case st.reloadStatus of
      Reloading _ -> do
        done <- readTVar timedOut
        check done
        pure st
      DrainingAndRebuilding _ -> do
        done <- readTVar timedOut
        check done
        pure st
      _ -> pure st

dispatchByState :: TVar SupervisorState -> SupervisorState -> Wai.Application
dispatchByState stateVar st req respond =
  let reloadHdr = ("X-Haskavel-Reload", reloadHeaderValue st.reloadStatus)
   in case st.reloadStatus of
        ShuttingDown ->
          respond $
            Wai.responseLBS
              status503
              [ (hContentType, "text/plain; charset=utf-8")
              , (hConnection, "close")
              , reloadHdr
              ]
              "Development server is shutting down."
        Booting ->
          respond $
            Wai.responseLBS
              status503
              [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
              "Development server is booting GHCi..."
        BootFailed diag ->
          respondDiagnostic req reloadHdr "Initial boot failed" 0 diag respond
        FailedPaused gen diag ->
          respondDiagnostic req reloadHdr "Reload paused due to compile error" gen diag respond
        Reloading _ ->
          respond $
            Wai.responseLBS
              status503
              [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
              "Reload in progress..."
        DrainingAndRebuilding _ ->
          respond $
            Wai.responseLBS
              status503
              [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
              "Draining in-flight requests and rebuilding resources..."
        ServingCurrent _ _ ->
          proxyForward stateVar st.innerPort reloadHdr Nothing req respond
        FailedServingStale _ diag ->
          proxyForward stateVar st.innerPort reloadHdr (Just diag) req respond

maxDevProxyBodyBytes :: Int64
maxDevProxyBodyBytes = 16 * 1024 * 1024

readBoundedRequestBody :: Int64 -> Wai.Request -> IO (Either () LazyByteString)
readBoundedRequestBody maxBytes req =
  case Wai.requestBodyLength req of
    Wai.KnownLength len
      | toInteger len > toInteger maxBytes -> pure (Left ())
    _ -> go 0 []
  where
    go :: Int64 -> [ByteString] -> IO (Either () LazyByteString)
    go accBytes accChunks = do
      chunk <- Wai.getRequestBodyChunk req
      if BS.null chunk
        then pure (Right (LBS.fromChunks (reverse accChunks)))
        else
          let nextBytes = accBytes + fromIntegral (BS.length chunk)
           in if nextBytes > maxBytes
                then pure (Left ())
                else go nextBytes (chunk : accChunks)

proxyForward :: TVar SupervisorState -> Int -> Header -> Maybe CompileDiagnostic -> Wai.Application
proxyForward stateVar innerPort reloadHdr mStaleDiag req respond = do
  bodyRes <- readBoundedRequestBody maxDevProxyBodyBytes req
  case bodyRes of
    Left () ->
      respond $
        Wai.responseLBS
          status413
          [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
          "Request body exceeds development proxy limit."
    Right body -> do
      let targetPath = Wai.rawPathInfo req <> Wai.rawQueryString req
          wireReq = buildProxyWireRequest innerPort (Wai.requestMethod req) targetPath (Wai.requestHeaders req) body
      openRes <- openInnerSocketAndReadHead innerPort wireReq
      case openRes of
        Left err ->
          respond $
            Wai.responseLBS
              status503
              [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
              (LBS.fromStrict (TE.encodeUtf8 ("Inner dev server unreachable: " <> err)))
        Right (sock, stCode, respHdrs, leftover) -> do
          closedRef <- newIORef False
          let closeOnce = do
                already <- atomicModifyIORef' closedRef (\c -> (True, c))
                unless already (void (try @IOException (close sock)))
              cleanedHdrs = reloadHdr : filter (not . isHopByHop . fst) respHdrs
              isHtml =
                maybe False (\v -> "text/html" `BS8.isInfixOf` BS8.map toLower v) (lookup hContentType respHdrs)
              isEventStream =
                maybe
                  False
                  (\v -> "text/event-stream" `BS8.isInfixOf` BS8.map toLower v)
                  (lookup hContentType respHdrs)
              isChunked =
                any
                  (\(k, v) -> k == "transfer-encoding" && "chunked" `BS8.isInfixOf` BS8.map toLower v)
                  respHdrs
          ( if Wai.requestMethod req == methodHead
              then do
                closeOnce
                respond (Wai.responseLBS stCode cleanedHdrs LBS.empty)
              else case (mStaleDiag, isHtml) of
                (Just diag, True) -> do
                  restBytes <- recvAll sock `finally` closeOnce
                  let fullRaw = leftover <> restBytes
                      respBody = if isChunked then decodeChunked fullRaw else LBS.fromStrict fullRaw
                      finalBody = injectStaleBanner respBody diag
                  respond (Wai.responseLBS stCode cleanedHdrs finalBody)
                _ ->
                  respond $
                    Wai.responseStream stCode cleanedHdrs $ \write flush -> do
                      let streamBody =
                            if isChunked
                              then streamChunkedFromSocket sock leftover write flush
                              else streamRawFromSocket sock leftover write flush
                      ( if isEventStream
                          then race_ (waitForSseTeardown stateVar) streamBody
                          else streamBody
                        )
                        `finally` closeOnce
            )
            `finally` closeOnce

waitForSseTeardown :: TVar SupervisorState -> IO ()
waitForSseTeardown stateVar =
  atomically $ do
    st <- readTVar stateVar
    case st.reloadStatus of
      ShuttingDown -> pure ()
      Reloading _ -> pure ()
      DrainingAndRebuilding _ -> pure ()
      _ -> check False

openInnerSocketAndReadHead ::
  Int ->
  ByteString ->
  IO (Either Text (Socket, Status, [Header], ByteString))
openInnerSocketAndReadHead port wireReq =
  mask $ \restore -> do
    res <- try @SomeException $ do
      let hints = defaultHints {addrSocketType = Stream}
      addrs <- restore (getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port)))
      addr <- case addrs of
        a : _ -> pure a
        [] -> fail "Cannot resolve 127.0.0.1"
      sock <- openSocket addr
      ( do
          restore (connect sock (addrAddress addr))
          restore (NBS.sendAll sock wireReq)
          headRes <- restore (readHttpResponseHead sock)
          case headRes of
            Left err -> do
              void (try @IOException (close sock))
              pure (Left err)
            Right (stCode, hdrs, leftover) ->
              pure (Right (sock, stCode, hdrs, leftover))
        )
        `catch` \(ex :: SomeException) -> do
          void (try @IOException (close sock))
          throwIO ex
    case res of
      Left ex ->
        case fromException @SomeAsyncException ex of
          Just _ -> throwIO ex
          Nothing -> pure (Left (T.pack (show ex)))
      Right r -> pure r

readHttpResponseHead :: Socket -> IO (Either Text (Status, [Header], ByteString))
readHttpResponseHead sock = go BS.empty
  where
    maxHeaderBytes = 65536
    go buf =
      case BS.breakSubstring "\r\n\r\n" buf of
        (headPart, rest)
          | not (BS.null rest) ->
              let afterHead = BS.drop 4 rest
               in case parseResponseHeadBlock headPart of
                    Left err -> pure (Left err)
                    Right (code, hdrs)
                      | code >= 100 && code < 200 -> go afterHead
                      | otherwise -> pure (Right (mkStatus code "", hdrs, afterHead))
          | BS.length buf > maxHeaderBytes ->
              pure (Left "Inner server HTTP response headers exceeded 64 KiB")
          | otherwise -> do
              chunk <- NBS.recv sock 16384
              if BS.null chunk
                then pure (Left "Malformed HTTP response from inner server")
                else go (buf <> chunk)

streamRawFromSocket :: Socket -> ByteString -> (BB.Builder -> IO ()) -> IO () -> IO ()
streamRawFromSocket sock initial write flush = do
  unless (BS.null initial) $ do
    write (BB.byteString initial)
    flush
  loop
  where
    loop = do
      chunk <- NBS.recv sock 16384
      unless (BS.null chunk) $ do
        write (BB.byteString chunk)
        flush
        loop

streamChunkedFromSocket :: Socket -> ByteString -> (BB.Builder -> IO ()) -> IO () -> IO ()
streamChunkedFromSocket sock initial write flush = loop initial
  where
    loop buf = do
      mLine <- takeLine buf
      case mLine of
        Nothing -> pure ()
        Just (sizeLine, rest) ->
          let sizeClean = BS8.takeWhile (/= ';') (BS8.strip sizeLine)
           in case readMaybe @Int ("0x" <> BS8.unpack sizeClean) of
                Just n | n > 0 -> do
                  mAfter <- forwardExact n rest
                  case mAfter of
                    Nothing -> pure ()
                    Just afterChunk -> do
                      mNext <- dropCrlf afterChunk
                      case mNext of
                        Nothing -> pure ()
                        Just nextBuf -> loop nextBuf
                _ -> pure ()

    takeLine buf =
      case BS.breakSubstring "\r\n" buf of
        (line, rest)
          | not (BS.null rest) -> pure (Just (line, BS.drop 2 rest))
          | BS.length buf > 4096 -> pure Nothing
          | otherwise -> do
              more <- NBS.recv sock 4096
              if BS.null more
                then pure Nothing
                else takeLine (buf <> more)

    forwardExact remaining buf
      | remaining <= 0 = pure (Just buf)
      | not (BS.null buf) =
          let (takePart, rest) = BS.splitAt remaining buf
           in do
                write (BB.byteString takePart)
                flush
                forwardExact (remaining - BS.length takePart) rest
      | otherwise = do
          more <- NBS.recv sock (min 16384 remaining)
          if BS.null more
            then pure Nothing
            else forwardExact remaining more

    dropCrlf buf
      | BS.length buf >= 2 = pure (Just (BS.drop 2 buf))
      | otherwise = do
          more <- NBS.recv sock 4096
          if BS.null more
            then pure Nothing
            else dropCrlf (buf <> more)

respondDiagnostic ::
  Wai.Request ->
  Header ->
  Text ->
  Int ->
  CompileDiagnostic ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
respondDiagnostic req reloadHdr heading lastGen diag respond = do
  let hdrs = Wai.requestHeaders req
      wantsJson =
        lookup "X-Inertia" hdrs == Just "true"
          || maybe False ("application/json" `BS8.isInfixOf`) (lookup hAccept hdrs)
  if wantsJson
    then
      respond $
        Wai.responseLBS
          status503
          [(hContentType, "application/json; charset=utf-8"), reloadHdr]
          (renderDiagnosticJson heading lastGen diag)
    else
      respond $
        Wai.responseLBS
          status503
          [(hContentType, "text/html; charset=utf-8"), reloadHdr]
          (renderDiagnosticHtml heading lastGen diag)

fetchInnerStats :: Int -> IO (Maybe InnerStats)
fetchInnerStats innerPort = do
  res <- proxyHttpLocal innerPort methodGet "/__inner/stats" [] ""
  case res of
    Left _ -> pure Nothing
    Right (_, _, body) ->
      case eitherDecode @Value body of
        Left _ -> pure Nothing
        Right val ->
          case parseEither parseStats val of
            Left _ -> pure Nothing
            Right s -> pure (Just s)
  where
    parseStats (Object o) = do
      inf <- o .:? "inFlightRequests"
      wrk <- o .:? "activeScopedWorkers"
      lb <- o .:? "ghcLiveBytes"
      pr <- o .:? "poolRevision"
      pure
        InnerStats
          { statsInFlight = fromMaybe 0 inf
          , statsActiveWorkers = fromMaybe 0 wrk
          , statsGhcLiveBytes = fromMaybe 0 lb
          , statsPoolRevision = fromMaybe 0 pr
          }
    parseStats _ = fail "Expected object"

buildProxyWireRequest ::
  Int ->
  ByteString ->
  ByteString ->
  [Header] ->
  LazyByteString ->
  ByteString
buildProxyWireRequest port method targetPath reqHdrs reqBody =
  let bodyStrict = LBS.toStrict reqBody
      effectiveHost =
        fromMaybe ("127.0.0.1:" <> BS8.pack (show port)) (lookup "host" reqHdrs)
      fwdHdrs =
        filter
          ( \(k, _) ->
              k /= hConnection
                && k /= "host"
                && k /= hContentLength
                && k /= "transfer-encoding"
                && k /= "expect"
          )
          reqHdrs
      hdrLines =
        [ method <> " " <> targetPath <> " HTTP/1.1"
        , "Host: " <> effectiveHost
        , "Connection: close"
        , "Content-Length: " <> BS8.pack (show (BS.length bodyStrict))
        ]
          <> [CI.original k <> ": " <> v | (k, v) <- fwdHdrs]
   in BS8.intercalate "\r\n" hdrLines <> "\r\n\r\n" <> bodyStrict

proxyHttpLocal ::
  Int ->
  ByteString ->
  ByteString ->
  [Header] ->
  LazyByteString ->
  IO (Either Text (Status, [Header], LazyByteString))
proxyHttpLocal port method targetPath reqHdrs reqBody = do
  res <- try @SomeException $ do
    let hints = defaultHints {addrSocketType = Stream}
    addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
    addr <- case addrs of
      a : _ -> pure a
      [] -> fail "Cannot resolve 127.0.0.1"
    bracket (openSocket addr) close $ \sock -> do
      connect sock (addrAddress addr)
      let wireReq = buildProxyWireRequest port method targetPath reqHdrs reqBody
      NBS.sendAll sock wireReq
      rawResp <- recvAll sock
      pure (parseHttpResponse rawResp)
  case res of
    Left ex -> pure (Left (T.pack (show ex)))
    Right (Left e) -> pure (Left e)
    Right (Right ok) -> pure (Right ok)

recvAll :: Socket -> IO ByteString
recvAll sock = go []
  where
    go acc = do
      chunk <- NBS.recv sock 16384
      if BS.null chunk
        then pure (BS.concat (reverse acc))
        else go (chunk : acc)

parseHttpResponse :: ByteString -> Either Text (Status, [Header], LazyByteString)
parseHttpResponse raw =
  case BS.breakSubstring "\r\n\r\n" raw of
    (headPart, rest)
      | BS.null rest -> Left "Malformed HTTP response from inner server"
      | otherwise ->
          let bodyRaw = BS.drop 4 rest
           in case parseResponseHeadBlock headPart of
                Left err -> Left err
                Right (code, hdrs)
                  | code >= 100 && code < 200 -> parseHttpResponse bodyRaw
                  | otherwise ->
                      let isChunked =
                            any
                              (\(k, v) -> k == "transfer-encoding" && "chunked" `BS8.isInfixOf` BS8.map toLower v)
                              hdrs
                          decodedBody =
                            if isChunked
                              then decodeChunked bodyRaw
                              else LBS.fromStrict bodyRaw
                       in Right (mkStatus code "", hdrs, decodedBody)

parseResponseHeadBlock :: ByteString -> Either Text (Int, [Header])
parseResponseHeadBlock headPart =
  case BS8.split '\n' headPart of
    [] -> Left "Empty HTTP response"
    (statusLine : headerLines) ->
      let code = parseStatusCode statusLine
          hdrs = foldr parseHeader [] headerLines
       in Right (code, hdrs)
  where
    parseStatusCode line =
      case BS8.words (stripCR line) of
        (_ : codeBs : _) -> fromMaybe 502 (readMaybe (BS8.unpack codeBs))
        _ -> 502

    parseHeader line acc =
      let clean = stripCR line
       in case BS8.break (== ':') clean of
            (k, vWithColon)
              | not (BS.null vWithColon) ->
                  (CI.mk (BS8.strip k), BS8.strip (BS.drop 1 vWithColon)) : acc
            _ -> acc

    stripCR bs =
      if "\r" `BS8.isSuffixOf` bs then BS.init bs else bs

decodeChunked :: ByteString -> LazyByteString
decodeChunked = LBS.fromStrict . BS.concat . go
  where
    go bs =
      case BS.breakSubstring "\r\n" bs of
        (sizeHex, rest)
          | BS.null rest -> []
          | otherwise ->
              let sizeClean = BS8.takeWhile (/= ';') (BS8.strip sizeHex)
               in case readHexSize sizeClean of
                    Just n
                      | n > 0 ->
                          let afterLen = BS.drop 2 rest
                              chunk = BS.take n afterLen
                              remaining = BS.drop (n + 2) afterLen
                           in chunk : go remaining
                    _ -> []

    readHexSize :: ByteString -> Maybe Int
    readHexSize bs = readMaybe ("0x" <> BS8.unpack bs)

isHopByHop :: HeaderName -> Bool
isHopByHop h =
  h == hConnection
    || h == hContentLength
    || h == "transfer-encoding"

escapeHtml :: Text -> Text
escapeHtml =
  T.replace "&" "&amp;"
    . T.replace "<" "&lt;"
    . T.replace ">" "&gt;"
    . T.replace "\"" "&quot;"

elapsedMs :: Word64 -> Word64 -> Double
elapsedMs t0 t1
  | t1 >= t0 = fromIntegral (t1 - t0) / 1_000_000.0
  | otherwise = 0.0

formatMs :: Double -> Text
formatMs = T.pack . printf "%.1f"

logInfo :: Text -> IO ()
logInfo msg = do
  BS8.hPutStrLn stderr (TE.encodeUtf8 ("[dev] " <> msg))
  hFlush stderr

logVite :: Text -> IO ()
logVite msg = do
  BS8.hPutStrLn stderr (TE.encodeUtf8 ("[vite] " <> msg))
  hFlush stderr
