{- |
Module      : Haskavel.Cli.Tinker
Description : Offline and database-scoped @haskavel tinker@ interactive GHCi REPL wrapper.
License     : MIT

Launches an interactive project REPL over the unified application library with
explicit transaction helpers and clean subprocess teardown.
-}
module Haskavel.Cli.Tinker (
  TinkerOptions (..),
  defaultTinkerOptions,
  parseTinkerOptions,
  tinkerUsageText,
  runTinkerCommand,
) where

import Control.Concurrent.Async (async, wait)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Project (ProjectContext (..))
import System.Exit (ExitCode (..))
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
  stdout,
 )
import System.Process (
  CreateProcess (..),
  StdStream (CreatePipe, Inherit),
  createProcess,
  proc,
  terminateProcess,
  waitForProcess,
 )

tinkerPromptSentinel :: Text
tinkerPromptSentinel = "@@HASKAVEL_TINKER_PROMPT@@"

data TinkerOptions = TinkerOptions
  { tinkerTarget :: !(Maybe Text)
  , tinkerEval :: !(Maybe Text)
  , tinkerHelp :: !Bool
  }
  deriving stock (Eq, Show)

defaultTinkerOptions :: TinkerOptions
defaultTinkerOptions =
  TinkerOptions
    { tinkerTarget = Nothing
    , tinkerEval = Nothing
    , tinkerHelp = False
    }

tinkerUsageText :: Text
tinkerUsageText =
  T.unlines
    [ "Usage: haskavel tinker [OPTIONS]"
    , ""
    , "Options:"
    , "  --target <component>  Cabal library component to load (default: lib:<pkg>)"
    , "  --eval <expr>         Evaluate a single Haskell expression and exit"
    , "  --project <dir>       Optional project directory override"
    , "  -h, --help            Show this help message"
    ]

parseTinkerOptions :: [Text] -> Either Text TinkerOptions
parseTinkerOptions = go defaultTinkerOptions
  where
    go opts [] = Right opts
    go opts ("--help" : rest) = go (opts {tinkerHelp = True}) rest
    go opts ("-h" : rest) = go (opts {tinkerHelp = True}) rest
    go opts ("--target" : val : rest) =
      if T.null (T.strip val)
        then Left "--target requires a non-empty Cabal component name"
        else go (opts {tinkerTarget = Just (T.strip val)}) rest
    go _ ["--target"] = Left "--target requires a Cabal component name"
    go opts ("--eval" : val : rest) =
      if T.null (T.strip val)
        then Left "--eval requires a non-empty Haskell expression"
        else go (opts {tinkerEval = Just val}) rest
    go _ ["--eval"] = Left "--eval requires a Haskell expression"
    go opts ("-e" : val : rest) =
      if T.null (T.strip val)
        then Left "-e requires a non-empty Haskell expression"
        else go (opts {tinkerEval = Just val}) rest
    go _ ["-e"] = Left "-e requires a Haskell expression"
    go opts (arg : rest)
      | Just val <- T.stripPrefix "--target=" arg =
          if T.null (T.strip val)
            then Left "--target requires a non-empty Cabal component name"
            else go (opts {tinkerTarget = Just (T.strip val)}) rest
      | Just val <- T.stripPrefix "--eval=" arg =
          if T.null (T.strip val)
            then Left "--eval requires a non-empty Haskell expression"
            else go (opts {tinkerEval = Just val}) rest
      | otherwise =
          Left ("Unknown option for tinker: " <> arg)

runTinkerCommand :: ProjectContext -> TinkerOptions -> IO ExitCode
runTinkerCommand ctx opts = do
  let target = fromMaybe ctx.projLibTarget opts.tinkerTarget
  case opts.tinkerEval of
    Nothing -> runInteractiveRepl ctx target
    Just expr -> runOneShotEval ctx target expr

runInteractiveRepl :: ProjectContext -> Text -> IO ExitCode
runInteractiveRepl ctx target = do
  let cp =
        (proc "cabal" ["repl", "--no-semaphore", T.unpack target])
          { cwd = Just ctx.projCabalProjectRoot
          , std_in = Inherit
          , std_out = Inherit
          , std_err = Inherit
          }
  (_, _, _, ph) <- createProcess cp
  waitForProcess ph

runOneShotEval :: ProjectContext -> Text -> Text -> IO ExitCode
runOneShotEval ctx target expr = do
  let cp =
        (proc "cabal" ["-v0", "repl", "--no-semaphore", "--repl-options=-v1", T.unpack target])
          { cwd = Just ctx.projCabalProjectRoot
          , std_in = CreatePipe
          , std_out = CreatePipe
          , std_err = CreatePipe
          }
  (mIn, mOut, mErr, ph) <- createProcess cp
  hIn <- maybe (fail "Missing tinker stdin handle") pure mIn
  hOut <- maybe (fail "Missing tinker stdout handle") pure mOut
  hErr <- maybe (fail "Missing tinker stderr handle") pure mErr
  hSetBuffering hIn NoBuffering
  hSetBuffering hOut LineBuffering
  hSetBuffering hErr LineBuffering

  evalPhaseRef <- newIORef False
  evalErrRef <- newIORef ([] :: [Text])
  errPump <- async (pumpStderr hErr evalPhaseRef evalErrRef)

  let cleanup = do
        void (try @SomeException (hClose hIn))
        void (try @SomeException (hClose hOut))
        void (try @SomeException (terminateProcess ph))
        void (try @SomeException (waitForProcess ph))
        void (try @SomeException (wait errPump))
        void (try @SomeException (hClose hErr))

  ( do
      (bootOk, bootLines) <- sendCmd hIn hOut (":set prompt \"" <> tinkerPromptSentinel <> "\\n\"")
      if not bootOk || any ("Failed," `T.isPrefixOf`) (map T.strip bootLines)
        then do
          mapM_ (TIO.hPutStrLn stderr) bootLines
          void (try @SomeException (hPutStr hIn ":quit\n" >> hFlush hIn >> hClose hIn))
          _ <- waitForProcess ph
          _ <- wait errPump
          pure (ExitFailure 1)
        else do
          _ <- sendCmd hIn hOut ":set prompt-cont \"\""
          writeIORef evalPhaseRef True
          let evalPayload =
                if "\n" `T.isInfixOf` expr
                  then ":{\n" <> expr <> "\n:}"
                  else expr
          (evalOk, evalLines) <- sendCmd hIn hOut evalPayload
          void (try @SomeException (hPutStr hIn ":quit\n" >> hFlush hIn >> hClose hIn))
          rc <- waitForProcess ph
          _ <- wait errPump
          evalErrs <- readIORef evalErrRef
          let hasErr =
                not evalOk
                  || rc /= ExitSuccess
                  || any isEvalError evalErrs
                  || any ("*** Exception:" `T.isInfixOf`) evalLines
          if hasErr
            then do
              mapM_ (TIO.hPutStrLn stderr) (filter ("*** Exception:" `T.isInfixOf`) evalLines)
              hFlush stderr
              pure (ExitFailure 1)
            else do
              mapM_ TIO.putStrLn evalLines
              hFlush stdout
              pure ExitSuccess
    )
    `finally` cleanup

pumpStderr :: Handle -> IORef Bool -> IORef [Text] -> IO ()
pumpStderr hErr evalPhaseRef evalErrRef = go
  where
    go = do
      eof <- hIsEOF hErr
      unless eof $ do
        line <- T.pack <$> hGetLine hErr
        TIO.hPutStrLn stderr line
        hFlush stderr
        inEval <- readIORef evalPhaseRef
        unless (not inEval) $
          atomicModifyIORef' evalErrRef (\xs -> (xs <> [line], ()))
        go

sendCmd :: Handle -> Handle -> Text -> IO (Bool, [Text])
sendCmd hIn hOut cmd = do
  hPutStr hIn (T.unpack cmd <> "\n")
  hFlush hIn
  readUntilTinkerPrompt hOut []

readUntilTinkerPrompt :: Handle -> [Text] -> IO (Bool, [Text])
readUntilTinkerPrompt hOut acc = do
  eof <- hIsEOF hOut
  if eof
    then pure (False, reverse acc)
    else do
      rawLine <- T.pack <$> hGetLine hOut
      let stripped = T.strip rawLine
      if stripped == tinkerPromptSentinel || tinkerPromptSentinel `T.isSuffixOf` stripped
        then
          let before = T.strip (T.dropEnd (T.length tinkerPromptSentinel) stripped)
              finalAcc = if T.null before then acc else before : acc
           in pure (True, reverse finalAcc)
        else readUntilTinkerPrompt hOut (rawLine : acc)

isEvalError :: Text -> Bool
isEvalError l =
  ": error:" `T.isInfixOf` l
    || "*** Exception:" `T.isInfixOf` l
    || "Not in scope:" `T.isInfixOf` l
    || "parse error" `T.isInfixOf` T.toLower l
