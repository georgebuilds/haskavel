module Main (main) where

import BootStore
  ( CompileDiagnostic (..)
  , ReloadMode (..)
  , ReloadStatus (..)
  )
import Config (AppConfig (..), CompileErrorMode (..), loadConfigFromEnv)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, race_)
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM
  ( TVar
  , atomically
  , check
  , modifyTVar'
  , newEmptyTMVarIO
  , newTVarIO
  , orElse
  , readTVar
  , readTVarIO
  , registerDelay
  , swapTVar
  , takeTMVar
  , tryPutTMVar
  , writeTVar
  )
import Control.Exception (SomeException, bracket, bracket_, catch, finally, try)
import Control.Monad (forever, unless, void, when)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.Char (isDigit, isSpace, toLower)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Types
  ( Header
  , HeaderName
  , Status (..)
  , hAccept
  , hConnection
  , hContentLength
  , hContentType
  , methodGet
  , methodPost
  , mkStatus
  , status200
  , status503
  )
import Network.Socket
  ( AddrInfo (..)
  , Socket
  , SocketType (Stream)
  , close
  , connect
  , defaultHints
  , getAddrInfo
  , openSocket
  )
import Network.Socket.ByteString qualified as NBS
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Directory (doesDirectoryExist, makeAbsolute)
import System.Environment (getArgs)
import System.FilePath (takeExtension, takeFileName, (</>))
import System.FSNotify (Event (..), eventPath, watchDir, watchTree, withManager)
import System.IO
  ( BufferMode (LineBuffering, NoBuffering)
  , Handle
  , hFlush
  , hGetLine
  , hIsEOF
  , hPutStr
  , hSetBuffering
  , stderr
  , stdout
  )
import System.Posix.Process (getProcessID)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM, signalProcessGroup)
import System.Process
  ( CreateProcess (..)
  , ProcessHandle
  , StdStream (CreatePipe, Inherit)
  , createProcess
  , getPid
  , getProcessExitCode
  , proc
  , readProcess
  , readProcessWithExitCode
  , terminateProcess
  , waitForProcess
  )
import Text.Printf (printf)
import Text.Read (readMaybe)

promptSentinel :: Text
promptSentinel = "@@SPIKE_PROMPT@@"

reloadJsonPrefix :: Text
reloadJsonPrefix = "@@SPIKE_RELOAD_JSON@@"

data ChangeKind
  = ChangedHaskell
  | ChangedHamlet
  | ChangedDotEnv
  | ChangedCabal
  deriving stock (Eq, Ord, Show)

data GhciChild = GhciChild
  { childIn     :: Handle
  , childOut    :: Handle
  , childProc   :: ProcessHandle
  , childPid    :: Int
  , childGhcPid :: Int
  }

data SupervisorState = SupervisorState
  { reloadStatus      :: ReloadStatus
  , lastGoodGen       :: Int
  , innerPort         :: Int
  , poolRevision      :: Int
  , lastReloadMode    :: ReloadMode
  , recompiledModules :: [Text]
  , recompLines       :: [Text]
  , lastDetectMs      :: Double
  , lastGhcMs         :: Double
  , lastSwapMs        :: Double
  , lastDurationMs    :: Double
  , lastDiagnostic    :: Maybe CompileDiagnostic
  , ghciPid           :: Int
  }
  deriving stock (Eq, Show)

data InnerStats = InnerStats
  { statsInFlight      :: Int
  , statsActiveWorkers :: Int
  , statsGhcLiveBytes  :: Word64
  , statsPoolRevision  :: Int
  }
  deriving stock (Eq, Show)

data ParsedReloadOutcome = ParsedReloadOutcome
  { parsedGen          :: Int
  , parsedMode         :: ReloadMode
  , parsedInnerPort    :: Int
  , parsedPoolRevision :: Int
  , parsedSwapMs       :: Double
  , parsedWorkers      :: Int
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
    }

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  args <- getArgs
  cfg <- loadConfigFromEnv
  case args of
    ["--check"] -> runCheckMode
    _           -> runSupervisor cfg

runCheckMode :: IO ()
runCheckMode = do
  pid <- getProcessID
  now <- getCurrentTime
  hasAppDir <- doesDirectoryExist ("." </> "app")
  ghcVer <- readProcess "ghc" ["--numeric-version"] ""
  BS8.putStrLn . TE.encodeUtf8 $
    "spike-dev ready (pid="
      <> T.pack (show pid)
      <> ", appDir="
      <> T.pack (show hasAppDir)
      <> ", ghc="
      <> T.strip (T.pack ghcVer)
      <> ", bootedAt="
      <> T.pack (show now)
      <> ")"

runSupervisor :: AppConfig -> IO ()
runSupervisor initialCfg = do
  stateVar <- newTVarIO initialSupervisorState
  outerInFlightVar <- newTVarIO (0 :: Int)
  childVar <- newTVarIO (Nothing :: Maybe GhciChild)
  reloadLock <- newMVar ()
  pendingChangesVar <- newTVarIO (Nothing :: Maybe (Word64, Set ChangeKind))
  shutdownSignal <- newEmptyTMVarIO

  let triggerShutdown = void (atomically (tryPutTMVar shutdownSignal ()))
  _ <- installHandler sigINT (Catch triggerShutdown) Nothing
  _ <- installHandler sigTERM (Catch triggerShutdown) Nothing

  logInfo $ "Starting spike-dev outer HTTP gate on http://127.0.0.1:" <> T.pack (show initialCfg.httpPort)

  let warpSettings =
        Warp.setPort initialCfg.httpPort $
          Warp.setHost "127.0.0.1" Warp.defaultSettings

  let shutdownAll = do
        atomically $
          modifyTVar' stateVar (\s -> s { reloadStatus = ShuttingDown })
        drainOuterInFlight 3_000_000 outerInFlightVar
        withMVar reloadLock $ \_ -> do
          mChild <- readTVarIO childVar
          case mChild of
            Nothing -> pure ()
            Just ch -> do
              stopGhciChild ch
              atomically (writeTVar childVar Nothing)

  withManager $ \fsMgr -> do
    cwd <- makeAbsolute "."
    let appDir = cwd </> "app"
        viewsDir = cwd </> "resources" </> "views"
        dotEnvPath = cwd </> ".env"
        cabalPath = cwd </> "spike-app.cabal"

    let recordEvent :: Event -> IO ()
        recordEvent ev = do
          let p = eventPath ev
          case classifyPath dotEnvPath cabalPath p of
            Nothing -> pure ()
            Just kind -> do
              nowNs <- getMonotonicTimeNSec
              atomically $
                modifyTVar' pendingChangesVar $ \mCur ->
                  case mCur of
                    Nothing            -> Just (nowNs, Set.singleton kind)
                    Just (firstNs, ks) -> Just (firstNs, Set.insert kind ks)

    hasApp <- doesDirectoryExist appDir
    when hasApp (void (watchTree fsMgr appDir (const True) recordEvent))
    hasViews <- doesDirectoryExist viewsDir
    when hasViews (void (watchTree fsMgr viewsDir (const True) recordEvent))
    void (watchDir fsMgr cwd (const True) recordEvent)

    bootAsync <- async $
      withMVar reloadLock $ \_ ->
        spawnAndBootChild stateVar childVar initialCfg.httpPort

    watcherAsync <- async $
      debounceLoop pendingChangesVar $ \firstEventNs kinds ->
        withMVar reloadLock $ \_ ->
          handleChangeBatch stateVar childVar initialCfg.httpPort firstEventNs kinds

    let cleanup = do
          cancel watcherAsync
          cancel bootAsync
          shutdownAll

    let runHttpServer =
          Warp.runSettings warpSettings (outerGateApp stateVar outerInFlightVar)

    finally
      (race_ runHttpServer (atomically (takeTMVar shutdownSignal)))
      cleanup

debounceLoop :: TVar (Maybe (Word64, Set ChangeKind)) -> (Word64 -> Set ChangeKind -> IO ()) -> IO ()
debounceLoop pendingVar onBatch = forever $ do
  -- Wait until at least one relevant file event arrives
  (firstNs, _) <- atomically $ do
    mVal <- readTVar pendingVar
    case mVal of
      Nothing -> check False >> pure (0, Set.empty)
      Just x  -> pure x
  -- 50 ms debounce window to coalesce duplicate editor/FSEvents notifications
  threadDelay 50_000
  mBatch <- atomically (swapTVar pendingVar Nothing)
  case mBatch of
    Nothing -> pure ()
    Just (_, kinds) ->
      onBatch firstNs kinds `catch` \(ex :: SomeException) ->
        logInfo ("Reload worker caught exception: " <> T.pack (show ex))

classifyPath :: FilePath -> FilePath -> FilePath -> Maybe ChangeKind
classifyPath dotEnvPath cabalPath p
  | p == dotEnvPath = Just ChangedDotEnv
  | p == cabalPath = Just ChangedCabal
  | ".dist-newstyle" `isInfixOf` p || "dist-newstyle" `isInfixOf` p = Nothing
  | isTempFile (takeFileName p) = Nothing
  | takeExtension p == ".hs" = Just ChangedHaskell
  | takeExtension p == ".hamlet" = Just ChangedHamlet
  | otherwise = Nothing
  where
    isTempFile name =
      null name
        || "." `isPrefixOf` name
        || "~" `isSuffixOf` name
        || ".swp" `isSuffixOf` name
        || ".tmp" `isSuffixOf` name
        || ".bak" `isSuffixOf` name

spawnGhciChild :: IO GhciChild
spawnGhciChild = do
  let replCmd =
        "exec cabal repl lib:spike-app"
          <> " --repl-options=-v1"
          <> " --repl-options=+RTS"
          <> " --repl-options=-T"
          <> " --repl-options=-RTS"
          <> " 2>&1"
      cp =
        (proc "sh" ["-c", replCmd])
          { std_in = CreatePipe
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
          (ec, out, _) <-
            readProcessWithExitCode "pgrep" ["-P", show pid] ""
              `catch` \(_ :: SomeException) -> pure (error "unused", "", "")
          case ec of
            _ ->
              case mapMaybeRead (lines out) of
                [] -> pure pid
                childPids -> go (last childPids) (depth + 1)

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

spawnAndBootChild :: TVar SupervisorState -> TVar (Maybe GhciChild) -> Int -> IO ()
spawnAndBootChild stateVar childVar port = do
  tStart <- getMonotonicTimeNSec
  atomically $ modifyTVar' stateVar (\s -> s { reloadStatus = Booting })
  ch0 <- spawnGhciChild
  bootLines <- sendGhciAndRead ch0 (":set prompt \"" <> promptSentinel <> "\\n\"")
  _ <- sendGhciAndRead ch0 ":set prompt-cont \"\""
  ghcPidFound <- findLeafGhcPid ch0.childPid
  let ch = ch0 { childGhcPid = ghcPidFound }
  atomically $ do
    writeTVar childVar (Just ch)
    modifyTVar' stateVar (\s -> s { ghciPid = ghcPidFound })

  let (recompiled, rLines) = extractRecompiledModules bootLines
  if hasCompileSuccess bootLines
    then do
      tSwap0 <- getMonotonicTimeNSec
      reloadLines <- sendGhciAndRead ch "Application.devReloadJson"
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
                }
          logInfo $
            "Reloaded gen #"
              <> T.pack (show out.parsedGen)
              <> " (initial boot, "
              <> T.pack (show (length recompiled))
              <> " modules, "
              <> formatMs totalMs
              <> " ms). Serving current code on http://127.0.0.1:"
              <> T.pack (show port)
        Left errMsg -> do
          let diag =
                CompileDiagnostic
                  { filePath = "app/Application.hs"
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
          logInfo $ "INITIAL BOOT FAILED (no valid generation loaded; HTTP returns 503 diagnostic). Watching for changes... Detail: " <> T.take 300 diag.message
    else do
      let diag = parseCompileDiagnostic bootLines
      atomically $
        modifyTVar' stateVar $ \s ->
          s
            { reloadStatus = BootFailed diag
            , lastDiagnostic = Just diag
            }
      logInfo $ "INITIAL BOOT FAILED (no valid generation loaded; HTTP returns 503 diagnostic). Watching for changes... Detail: " <> T.take 300 diag.message

handleChangeBatch ::
  TVar SupervisorState ->
  TVar (Maybe GhciChild) ->
  Int ->
  Word64 ->
  Set ChangeKind ->
  IO ()
handleChangeBatch stateVar childVar port firstEventNs kinds = do
  tDispatch <- getMonotonicTimeNSec
  let detectMs = elapsedMs firstEventNs tDispatch
  cfg <- loadConfigFromEnv
  curState <- readTVarIO stateVar
  mChild <- readTVarIO childVar

  case mChild of
    Nothing -> spawnAndBootChild stateVar childVar port
    Just ch
      | Set.member ChangedCabal kinds -> do
          logInfo "spike-app.cabal changed; restarting child GHCi session cleanly..."
          stopGhciChild ch
          atomically (writeTVar childVar Nothing)
          spawnAndBootChild stateVar childVar port
      | cfg.runtimeTemplates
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
              <> " ms). Serving current code on http://127.0.0.1:"
              <> T.pack (show port)
      | otherwise -> do
          atomically $
            modifyTVar' stateVar (\s -> s { reloadStatus = Reloading s.lastGoodGen })
          tGhc0 <- getMonotonicTimeNSec
          ghciLines <- sendGhciAndRead ch ":reload"
          tGhc1 <- getMonotonicTimeNSec
          let ghcMs = elapsedMs tGhc0 tGhc1
              (recompiled, rLines) = extractRecompiledModules ghciLines

          if "BootStore" `elem` recompiled
            then do
              logInfo "BootStore.hs recompiled (shell ABI change); restarting child GHCi session cleanly..."
              stopGhciChild ch
              atomically (writeTVar childVar Nothing)
              spawnAndBootChild stateVar childVar port
            else if hasCompileSuccess ghciLines
              then do
                reloadLines <- sendGhciAndRead ch "Application.devReloadJson"
                tEnd <- getMonotonicTimeNSec
                let totalMs = elapsedMs firstEventNs tEnd
                case parseReloadOutcome reloadLines of
                  Right out -> do
                    let modeLabel =
                          case out.parsedMode of
                            InitialBoot    -> "initial boot"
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
                        <> " ms). Serving current code on http://127.0.0.1:"
                        <> T.pack (show port)
                  Left errMsg -> do
                    let diag =
                          CompileDiagnostic
                            { filePath = "app/Application.hs"
                            , lineNum = 1
                            , colNum = 1
                            , message = errMsg
                            }
                    applyCompileFailure stateVar cfg curState.lastGoodGen diag recompiled rLines detectMs ghcMs
              else do
                let diag = parseCompileDiagnostic ghciLines
                applyCompileFailure stateVar cfg curState.lastGoodGen diag recompiled rLines detectMs ghcMs

applyCompileFailure ::
  TVar SupervisorState ->
  AppConfig ->
  Int ->
  CompileDiagnostic ->
  [Text] ->
  [Text] ->
  Double ->
  Double ->
  IO ()
applyCompileFailure stateVar cfg lastGen diag recompiled rLines detectMs ghcMs = do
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
      logInfo "INITIAL BOOT FAILED (no valid generation loaded; HTTP returns 503 diagnostic). Watching for changes..."
    else case cfg.onCompileError of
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
            <> " is NOT serving; HTTP returns 503 diagnostic). Waiting for file save..."

stopGhciChild :: GhciChild -> IO ()
stopGhciChild ch = do
  void $
    try @SomeException $ do
      hPutStr ch.childIn "Application.devShutdown\n:quit\n"
      hFlush ch.childIn
  exited <- waitForExitWithTimeout ch.childProc 2_000_000
  unless exited $ do
    when (ch.childPid > 0) $
      void (try @SomeException (signalProcessGroup sigTERM (fromIntegral ch.childPid)))
    void (try @SomeException (terminateProcess ch.childProc))
    void (try @SomeException (waitForProcess ch.childProc))

waitForExitWithTimeout :: ProcessHandle -> Int -> IO Bool
waitForExitWithTimeout ph totalMicros = go (totalMicros `div` 50_000)
  where
    go n
      | n <= 0 = pure False
      | otherwise = do
          mCode <- getProcessExitCode ph
          case mCode of
            Just _  -> pure True
            Nothing -> threadDelay 50_000 >> go (n - 1)

drainOuterInFlight :: Int -> TVar Int -> IO ()
drainOuterInFlight timeoutMicros var = do
  timedOut <- registerDelay timeoutMicros
  atomically $
    (readTVar var >>= \n -> check (n <= 0))
      `orElse` (readTVar timedOut >>= check)

isServingState :: ReloadStatus -> Bool
isServingState (ServingCurrent _ _) = True
isServingState _                    = False

hasCompileSuccess :: [Text] -> Bool
hasCompileSuccess ls =
  any ("Ok," `T.isPrefixOf`) (map T.strip ls)
    && not (any ("Failed," `T.isPrefixOf`) (map T.strip ls))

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

parseCompileDiagnostic :: [Text] -> CompileDiagnostic
parseCompileDiagnostic ls =
  let cleaned = filter (not . T.null) (map T.stripEnd ls)
      errText = T.unlines (take 30 (dropWhile (not . isErrorStart) cleaned))
      msg = if T.null (T.strip errText) then T.unlines (take 30 cleaned) else errText
   in case foldr findLoc Nothing cleaned of
        Just (fp, ln, col) ->
          CompileDiagnostic
            { filePath = fp
            , lineNum = ln
            , colNum = col
            , message = T.strip msg
            }
        Nothing ->
          CompileDiagnostic
            { filePath = "unknown"
            , lineNum = 0
            , colNum = 0
            , message = T.strip msg
            }
  where
    isErrorStart l = ": error:" `T.isInfixOf` l || "error:" `T.isInfixOf` l

    findLoc :: Text -> Maybe (Text, Int, Int) -> Maybe (Text, Int, Int)
    findLoc l acc =
      case parseGhcLoc l of
        Just loc -> Just loc
        Nothing  -> acc

parseGhcLoc :: Text -> Maybe (Text, Int, Int)
parseGhcLoc l =
  let s = T.stripStart l
   in if ": error:" `T.isInfixOf` s || ".hs:" `T.isInfixOf` s || ".hamlet:" `T.isInfixOf` s
        then
          case T.splitOn ":" s of
            fp : lnTxt : colTxt : _ -> do
              ln <- readMaybe (T.unpack lnTxt)
              col <- readMaybe (T.unpack (T.takeWhile isDigit colTxt))
              pure (fp, ln, col)
            _ -> Nothing
        else Nothing

parseReloadOutcome :: [Text] -> Either Text ParsedReloadOutcome
parseReloadOutcome ls =
  case filter (reloadJsonPrefix `T.isPrefixOf`) (map T.strip ls) of
    [] -> Left (T.strip (T.unlines (take 20 ls)))
    line : _ ->
      let rawJson = LBS.fromStrict (TE.encodeUtf8 (T.drop (T.length reloadJsonPrefix) line))
       in case eitherDecode @Value rawJson of
            Left err -> Left ("Failed to decode devReloadJson output: " <> T.pack err)
            Right val ->
              case parseEither parseObj val of
                Left err  -> Left (T.pack err)
                Right out -> Right out
  where
    parseObj :: Value -> Parser ParsedReloadOutcome
    parseObj (Object o) = do
      gen <- o .: "generation"
      modeTxt <- (o .: "mode" :: Parser Text)
      iPort <- o .: "innerPort"
      pRev <- o .: "poolRevision"
      sMs <- o .: "swapMs"
      workers <- o .: "activeScopedWorkers"
      let mode =
            case modeTxt of
              "initial"    -> InitialBoot
              "rebuilt"    -> DrainedRebuild
              _            -> CompatibleSwap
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

outerGateApp :: TVar SupervisorState -> TVar Int -> Wai.Application
outerGateApp stateVar outerInFlightVar req respond =
  case (Wai.requestMethod req, Wai.pathInfo req) of
    (m, ["__dev", "reload-status"]) | m == methodGet -> do
      st <- readTVarIO stateVar
      mStats <-
        if st.innerPort > 0
          then fetchInnerStats st.innerPort
          else pure Nothing
      let liveBytes = maybe 0 (.statsGhcLiveBytes) mStats
          activeWorkers = maybe 0 (.statsActiveWorkers) mStats
          inFlight = maybe 0 (.statsInFlight) mStats
          pRev = maybe st.poolRevision (.statsPoolRevision) mStats
          statusName :: Text
          statusName =
            case st.reloadStatus of
              Booting                 -> "Booting"
              ServingCurrent _ _      -> "ServingCurrent"
              Reloading _             -> "Reloading"
              DrainingAndRebuilding _ -> "DrainingAndRebuilding"
              FailedPaused _ _        -> "FailedPaused"
              FailedServingStale _ _  -> "FailedServingStale"
              BootFailed _            -> "BootFailed"
              ShuttingDown            -> "ShuttingDown"
          modeName :: Text
          modeName =
            case st.lastReloadMode of
              InitialBoot    -> "initial"
              CompatibleSwap -> "compatible"
              DrainedRebuild -> "rebuilt"
          diagVal :: Value
          diagVal =
            case st.lastDiagnostic of
              Nothing -> Null
              Just d ->
                object
                  [ "filePath" .= d.filePath
                  , "lineNum" .= d.lineNum
                  , "colNum" .= d.colNum
                  , "message" .= d.message
                  ]
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          ( encode $
              object
                [ "status" .= statusName
                , "generation" .= st.lastGoodGen
                , "poolRevision" .= pRev
                , "lastReloadMode" .= modeName
                , "recompiledModules" .= st.recompiledModules
                , "recompLines" .= st.recompLines
                , "lastDetectMs" .= st.lastDetectMs
                , "lastGhcMs" .= st.lastGhcMs
                , "lastSwapMs" .= st.lastSwapMs
                , "lastDurationMs" .= st.lastDurationMs
                , "ghciPid" .= st.ghciPid
                , "ghcLiveBytes" .= liveBytes
                , "activeScopedWorkers" .= activeWorkers
                , "inFlightRequests" .= inFlight
                , "lastDiagnostic" .= diagVal
                ]
          )
    (m, ["__dev", "gc"]) | m == methodPost -> do
      st <- readTVarIO stateVar
      if st.innerPort <= 0
        then
          respond $
            Wai.responseLBS
              status503
              [(hContentType, "application/json; charset=utf-8")]
              (encode (object ["error" .= ("Inner server not booted" :: Text)]))
        else do
          res <- proxyHttpLocal st.innerPort "POST" "/__inner/gc" [] ""
          case res of
            Left err ->
              respond $
                Wai.responseLBS
                  status503
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["error" .= err]))
            Right (stCode, hdrs, body) ->
              let cleaned = filter (not . isHopByHop . fst) hdrs
               in respond (Wai.responseLBS stCode cleaned body)
    _ -> do
      st <- waitWhileTransitioning stateVar 5_000_000
      bracket_
        (atomically (modifyTVar' outerInFlightVar (+ 1)))
        (atomically (modifyTVar' outerInFlightVar (subtract 1)))
        (dispatchByState st req respond)

waitWhileTransitioning :: TVar SupervisorState -> Int -> IO SupervisorState
waitWhileTransitioning stateVar timeoutMicros = do
  timedOut <- registerDelay timeoutMicros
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

dispatchByState :: SupervisorState -> Wai.Application
dispatchByState st req respond =
  case st.reloadStatus of
    ShuttingDown ->
      respond $
        Wai.responseLBS
          status503
          [ (hContentType, "text/plain; charset=utf-8")
          , (hConnection, "close")
          , ("X-Laravel-Hs-Reload", "shutting-down")
          ]
          "Development server is shutting down."
    Booting ->
      respond $
        Wai.responseLBS
          status503
          [ (hContentType, "text/plain; charset=utf-8")
          , ("X-Laravel-Hs-Reload", "booting; last-good-gen=0")
          ]
          "Development server is booting GHCi..."
    BootFailed diag ->
      respondDiagnostic
        req
        "boot-failed; last-good-gen=0"
        "Initial boot failed"
        0
        diag
        respond
    FailedPaused gen diag ->
      respondDiagnostic
        req
        ("failed-paused; last-good-gen=" <> BS8.pack (show gen))
        "Reload paused due to compile error"
        gen
        diag
        respond
    Reloading gen ->
      respond $
        Wai.responseLBS
          status503
          [ (hContentType, "text/plain; charset=utf-8")
          , ("X-Laravel-Hs-Reload", "reloading; last-good-gen=" <> BS8.pack (show gen))
          ]
          "Reload in progress..."
    DrainingAndRebuilding gen ->
      respond $
        Wai.responseLBS
          status503
          [ (hContentType, "text/plain; charset=utf-8")
          , ("X-Laravel-Hs-Reload", "draining-rebuilding; last-good-gen=" <> BS8.pack (show gen))
          ]
          "Draining in-flight requests and rebuilding resources..."
    ServingCurrent gen mode -> do
      let modeTok =
            case mode of
              DrainedRebuild -> "rebuilt"
              _              -> "compatible"
          reloadHdr =
            ( "X-Laravel-Hs-Reload"
            , "current; gen=" <> BS8.pack (show gen) <> "; mode=" <> modeTok
            )
      proxyForward st.innerPort reloadHdr Nothing req respond
    FailedServingStale gen diag -> do
      let reloadHdr =
            ( "X-Laravel-Hs-Reload"
            , "failed-serving-stale; stale-gen=" <> BS8.pack (show gen)
            )
          banner =
            "<div id=\"laravel-hs-stale-banner\" style=\"position:fixed;top:0;left:0;right:0;z-index:99999;background:#b91c1c;color:#fff;padding:10px 16px;font-family:monospace;font-size:13px;\">"
              <> "WARNING: Serving stale gen #"
              <> T.pack (show gen)
              <> " because compile failed in "
              <> escapeHtml diag.filePath
              <> ":"
              <> T.pack (show diag.lineNum)
              <> ":"
              <> T.pack (show diag.colNum)
              <> "</div>"
      proxyForward st.innerPort reloadHdr (Just banner) req respond

proxyForward :: Int -> Header -> Maybe Text -> Wai.Application
proxyForward innerPort reloadHdr mStaleBanner req respond = do
  body <- Wai.strictRequestBody req
  let targetPath = Wai.rawPathInfo req <> Wai.rawQueryString req
  res <- proxyHttpLocal innerPort (Wai.requestMethod req) targetPath (Wai.requestHeaders req) body
  case res of
    Left err ->
      respond $
        Wai.responseLBS
          status503
          [(hContentType, "text/plain; charset=utf-8"), reloadHdr]
          (LBS.fromStrict (TE.encodeUtf8 ("Inner dev server unreachable: " <> err)))
    Right (stCode, respHdrs, respBody) -> do
      let cleanedHdrs = reloadHdr : filter (not . isHopByHop . fst) respHdrs
          isHtml =
            maybe False ("text/html" `BS8.isInfixOf`) (lookup hContentType respHdrs)
          finalBody =
            case (mStaleBanner, isHtml) of
              (Just banner, True) -> injectStaleBanner banner respBody
              _                   -> respBody
      respond (Wai.responseLBS stCode cleanedHdrs finalBody)

injectStaleBanner :: Text -> LazyByteString -> LazyByteString
injectStaleBanner banner rawBody =
  let txt = TE.decodeUtf8Lenient (LBS.toStrict rawBody)
   in if "<body>" `T.isInfixOf` txt
        then LBS.fromStrict (TE.encodeUtf8 (T.replace "<body>" ("<body>" <> banner) txt))
        else LBS.fromStrict (TE.encodeUtf8 (banner <> txt))

respondDiagnostic ::
  Wai.Request ->
  ByteString ->
  Text ->
  Int ->
  CompileDiagnostic ->
  (Wai.Response -> IO Wai.ResponseReceived) ->
  IO Wai.ResponseReceived
respondDiagnostic req reloadHeaderVal heading lastGen diag respond = do
  let hdrs = Wai.requestHeaders req
      wantsJson =
        lookup "X-Inertia" hdrs == Just "true"
          || maybe False ("application/json" `BS8.isInfixOf`) (lookup hAccept hdrs)
  if wantsJson
    then
      respond $
        Wai.responseLBS
          status503
          [ (hContentType, "application/json; charset=utf-8")
          , ("X-Laravel-Hs-Reload", reloadHeaderVal)
          ]
          ( encode $
              object
                [ "error" .= heading
                , "lastGoodGen" .= lastGen
                , "filePath" .= diag.filePath
                , "lineNum" .= diag.lineNum
                , "colNum" .= diag.colNum
                , "message" .= diag.message
                ]
          )
    else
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
       in respond $
            Wai.responseLBS
              status503
              [ (hContentType, "text/html; charset=utf-8")
              , ("X-Laravel-Hs-Reload", reloadHeaderVal)
              ]
              (LBS.fromStrict (TE.encodeUtf8 html))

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
            Left _  -> pure Nothing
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

proxyHttpLocal ::
  Int ->
  ByteString ->
  ByteString ->
  [Header] ->
  LazyByteString ->
  IO (Either Text (Status, [Header], LazyByteString))
proxyHttpLocal port method targetPath reqHdrs reqBody = do
  res <- try @SomeException $ do
    let hints = defaultHints { addrSocketType = Stream }
    addrs <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just (show port))
    addr <- case addrs of
      a : _ -> pure a
      []    -> fail "Cannot resolve 127.0.0.1"
    bracket (openSocket addr) close $ \sock -> do
      connect sock (addrAddress addr)
      let bodyStrict = LBS.toStrict reqBody
          fwdHdrs =
            filter
              (\(k, _) -> k /= hConnection && k /= "host" && k /= hContentLength)
              reqHdrs
          hdrLines =
            [ method <> " " <> targetPath <> " HTTP/1.1"
            , "Host: 127.0.0.1:" <> BS8.pack (show port)
            , "Connection: close"
            , "Content-Length: " <> BS8.pack (show (BS.length bodyStrict))
            ]
              <> [ originalHeaderName k <> ": " <> v | (k, v) <- fwdHdrs ]
          wireReq = BS8.intercalate "\r\n" hdrLines <> "\r\n\r\n" <> bodyStrict
      NBS.sendAll sock wireReq
      rawResp <- recvAll sock
      pure (parseHttpResponse rawResp)
  case res of
    Left ex       -> pure (Left (T.pack (show ex)))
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
              ls = BS8.split '\n' headPart
           in case ls of
                [] -> Left "Empty HTTP response"
                statusLine : headerLines ->
                  let code = parseStatusCode statusLine
                      hdrs = foldr parseHeader [] headerLines
                      isChunked =
                        any
                          (\(k, v) -> k == "transfer-encoding" && "chunked" `BS8.isInfixOf` BS8.map toLower v)
                          hdrs
                      decodedBody =
                        if isChunked
                          then decodeChunked bodyRaw
                          else LBS.fromStrict bodyRaw
                   in Right (mkStatus code "", hdrs, decodedBody)
  where
    parseStatusCode line =
      case BS8.words (stripCR line) of
        _ : codeBs : _ -> fromMaybe 502 (readMaybe (BS8.unpack codeBs))
        _              -> 502

    parseHeader line acc =
      let clean = stripCR line
       in case BS8.break (== ':') clean of
            (k, vWithColon)
              | not (BS.null vWithColon) ->
                  (mkHeaderName (BS8.strip k), BS8.strip (BS.drop 1 vWithColon)) : acc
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

mkHeaderName :: ByteString -> HeaderName
mkHeaderName = CI.mk

originalHeaderName :: HeaderName -> ByteString
originalHeaderName = CI.original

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
  | t1 >= t0  = fromIntegral (t1 - t0) / 1_000_000.0
  | otherwise = 0.0

formatMs :: Double -> Text
formatMs = T.pack . printf "%.1f"

logInfo :: Text -> IO ()
logInfo msg = BS8.putStrLn (TE.encodeUtf8 ("[dev] " <> msg))
