{- |
Module      : Haskavel.Cli.Workflow
Description : App-registered workflow:* CLI commands with canonical JSON output and audited replay.
License     : MIT

Mirrors 'Haskavel.Cli.Queue.queueCommands' by providing 'workflowCommands'
bound to an application's 'WorkflowRegistry' and 'WorkflowEngineConfig':
@workflow:list@, @workflow:inspect@, @workflow:signal@, @workflow:cancel@,
and @workflow:replay@ (requiring @--confirm@ and writing an audit log entry
when truncating history with @--from-step N@).
-}
module Haskavel.Cli.Workflow (
  WorkflowCliConfig (..),
  WorkflowListOptions (..),
  WorkflowInspectOptions (..),
  WorkflowSignalOptions (..),
  WorkflowCancelOptions (..),
  WorkflowReplayOptions (..),
  parseWorkflowListOptions,
  parseWorkflowInspectOptions,
  parseWorkflowSignalOptions,
  parseWorkflowCancelOptions,
  parseWorkflowReplayOptions,
  workflowListCommand,
  workflowInspectCommand,
  workflowSignalCommand,
  workflowCancelCommand,
  workflowReplayCommand,
  workflowCommands,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), eitherDecodeStrict', object, toJSON, (.=))
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Core.App (AppEnv (..), runAppM)
import Haskavel.Core.Lifecycle (ResourceScope, withResourceScope)
import Haskavel.Extension (CliCommand (..))
import Haskavel.Services (LogLevel (..), logWithLevel)
import Haskavel.Workflow (
  SignalName (..),
  WorkflowEngineConfig (..),
  WorkflowError (..),
  WorkflowExecution (..),
  WorkflowId (..),
  WorkflowInspection (..),
  WorkflowRegistry,
  WorkflowStatus,
  cancelWorkflow,
  inspectWorkflow,
  listWorkflows,
  mkSignalName,
  parseWorkflowIdText,
  replayWorkflow,
  signalWorkflow,
  workflowStatusFromText,
  workflowStatusToText,
 )
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)
import Text.Read (readMaybe)

-- | Application binding for @workflow:list@, @inspect@, @signal@, @cancel@, and @replay@.
data WorkflowCliConfig = WorkflowCliConfig
  { wccLoadAppEnv :: !(ResourceScope -> IO (Either Text AppEnv))
  , wccWorkflowRegistry :: !WorkflowRegistry
  , wccEngineConfig :: !WorkflowEngineConfig
  }

data WorkflowListOptions = WorkflowListOptions
  { wloStatus :: !(Maybe WorkflowStatus)
  , wloName :: !(Maybe Text)
  , wloLimit :: !Int
  , wloJson :: !Bool
  , wloHelp :: !Bool
  }
  deriving stock (Eq, Show)

data WorkflowInspectOptions = WorkflowInspectOptions
  { wioWorkflowId :: !(Maybe WorkflowId)
  , wioJson :: !Bool
  , wioHelp :: !Bool
  }
  deriving stock (Eq, Show)

data WorkflowSignalOptions = WorkflowSignalOptions
  { wsoWorkflowId :: !(Maybe WorkflowId)
  , wsoSignalName :: !(Maybe SignalName)
  , wsoIdempotencyKey :: !(Maybe Text)
  , wsoPayload :: !Value
  , wsoJson :: !Bool
  , wsoHelp :: !Bool
  }
  deriving stock (Eq, Show)

data WorkflowCancelOptions = WorkflowCancelOptions
  { wcoWorkflowId :: !(Maybe WorkflowId)
  , wcoReason :: !(Maybe Text)
  , wcoJson :: !Bool
  , wcoHelp :: !Bool
  }
  deriving stock (Eq, Show)

data WorkflowReplayOptions = WorkflowReplayOptions
  { wroWorkflowId :: !(Maybe WorkflowId)
  , wroFromStep :: !(Maybe Int)
  , wroConfirm :: !Bool
  , wroJson :: !Bool
  , wroHelp :: !Bool
  }
  deriving stock (Eq, Show)

parseBoundedInt :: Text -> Int -> Int -> Text -> Either Text Int
parseBoundedInt flag lo hi raw =
  case readMaybe @Int (T.unpack (T.strip raw)) of
    Just n | n >= lo && n <= hi -> Right n
    _ ->
      Left
        ( flag
            <> " expects an integer in "
            <> T.pack (show lo)
            <> ".."
            <> T.pack (show hi)
            <> ", got: "
            <> raw
        )

parseWorkflowIdArg :: Text -> Either Text WorkflowId
parseWorkflowIdArg raw =
  case parseWorkflowIdText raw of
    Left (WorkflowInvalidOption msg) -> Left msg
    Left err -> Left (T.pack (show err))
    Right wid -> Right wid

parseWorkflowListOptions :: [Text] -> Either Text WorkflowListOptions
parseWorkflowListOptions = go (WorkflowListOptions Nothing Nothing 50 False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wloHelp = True} rest
      | arg == "--json" = go opts {wloJson = True} rest
      | arg == "--status" =
          case rest of
            (v : r) -> workflowStatusFromText v >>= \st -> go opts {wloStatus = Just st} r
            [] -> Left "--status requires a value"
      | Just v <- T.stripPrefix "--status=" arg =
          workflowStatusFromText v >>= \st -> go opts {wloStatus = Just st} rest
      | arg == "--name" =
          case rest of
            (v : r) -> go opts {wloName = Just (T.strip v)} r
            [] -> Left "--name requires a value"
      | Just v <- T.stripPrefix "--name=" arg =
          go opts {wloName = Just (T.strip v)} rest
      | arg == "--limit" =
          case rest of
            (v : r) -> parseBoundedInt "--limit" 1 500 v >>= \n -> go opts {wloLimit = n} r
            [] -> Left "--limit requires a value"
      | Just v <- T.stripPrefix "--limit=" arg =
          parseBoundedInt "--limit" 1 500 v >>= \n -> go opts {wloLimit = n} rest
      | otherwise = Left ("Unknown flag or argument for workflow:list: " <> arg)

parseWorkflowInspectOptions :: [Text] -> Either Text WorkflowInspectOptions
parseWorkflowInspectOptions = go (WorkflowInspectOptions Nothing False False)
  where
    go opts [] =
      if opts.wioHelp || opts.wioWorkflowId /= Nothing
        then Right opts
        else Left "workflow:inspect requires <workflow-id>"
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wioHelp = True} rest
      | arg == "--json" = go opts {wioJson = True} rest
      | "-" `T.isPrefixOf` arg = Left ("Unknown flag for workflow:inspect: " <> arg)
      | opts.wioWorkflowId == Nothing =
          parseWorkflowIdArg arg >>= \wid -> go opts {wioWorkflowId = Just wid} rest
      | otherwise = Left ("Unexpected extra argument for workflow:inspect: " <> arg)

parseWorkflowSignalOptions :: [Text] -> Either Text WorkflowSignalOptions
parseWorkflowSignalOptions = go (WorkflowSignalOptions Nothing Nothing Nothing (object []) False False)
  where
    go opts []
      | opts.wsoHelp = Right opts
      | opts.wsoWorkflowId == Nothing =
          Left "workflow:signal requires <workflow-id> <signal-name> --key <idempotency-key>"
      | opts.wsoSignalName == Nothing = Left "workflow:signal requires <signal-name>"
      | opts.wsoIdempotencyKey == Nothing = Left "workflow:signal requires --key <idempotency-key>"
      | otherwise = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wsoHelp = True} rest
      | arg == "--json" = go opts {wsoJson = True} rest
      | arg == "--key" =
          case rest of
            (v : r)
              | T.null (T.strip v) -> Left "--key must not be blank"
              | otherwise -> go opts {wsoIdempotencyKey = Just (T.strip v)} r
            [] -> Left "--key requires a value"
      | Just v <- T.stripPrefix "--key=" arg =
          if T.null (T.strip v)
            then Left "--key must not be blank"
            else go opts {wsoIdempotencyKey = Just (T.strip v)} rest
      | arg == "--payload" =
          case rest of
            (v : r) -> parseJsonArg v >>= \pv -> go opts {wsoPayload = pv} r
            [] -> Left "--payload requires a JSON value"
      | Just v <- T.stripPrefix "--payload=" arg =
          parseJsonArg v >>= \pv -> go opts {wsoPayload = pv} rest
      | "-" `T.isPrefixOf` arg = Left ("Unknown flag for workflow:signal: " <> arg)
      | opts.wsoWorkflowId == Nothing =
          parseWorkflowIdArg arg >>= \wid -> go opts {wsoWorkflowId = Just wid} rest
      | opts.wsoSignalName == Nothing =
          mkSignalName arg >>= \sn -> go opts {wsoSignalName = Just sn} rest
      | otherwise = Left ("Unexpected extra argument for workflow:signal: " <> arg)

    parseJsonArg :: Text -> Either Text Value
    parseJsonArg raw =
      case eitherDecodeStrict' (TE.encodeUtf8 raw) of
        Left err -> Left ("Invalid JSON for --payload: " <> T.pack err)
        Right val -> Right val

parseWorkflowCancelOptions :: [Text] -> Either Text WorkflowCancelOptions
parseWorkflowCancelOptions = go (WorkflowCancelOptions Nothing Nothing False False)
  where
    go opts []
      | opts.wcoHelp = Right opts
      | opts.wcoWorkflowId == Nothing = Left "workflow:cancel requires <workflow-id>"
      | otherwise = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wcoHelp = True} rest
      | arg == "--json" = go opts {wcoJson = True} rest
      | arg == "--reason" =
          case rest of
            (v : r) -> go opts {wcoReason = Just (T.strip v)} r
            [] -> Left "--reason requires a value"
      | Just v <- T.stripPrefix "--reason=" arg =
          go opts {wcoReason = Just (T.strip v)} rest
      | "-" `T.isPrefixOf` arg = Left ("Unknown flag for workflow:cancel: " <> arg)
      | opts.wcoWorkflowId == Nothing =
          parseWorkflowIdArg arg >>= \wid -> go opts {wcoWorkflowId = Just wid} rest
      | otherwise = Left ("Unexpected extra argument for workflow:cancel: " <> arg)

parseWorkflowReplayOptions :: [Text] -> Either Text WorkflowReplayOptions
parseWorkflowReplayOptions = go (WorkflowReplayOptions Nothing Nothing False False False)
  where
    go opts []
      | opts.wroHelp = Right opts
      | opts.wroWorkflowId == Nothing = Left "workflow:replay requires <workflow-id>"
      | opts.wroFromStep /= Nothing && not opts.wroConfirm =
          Left "workflow:replay --from-step N requires explicit --confirm"
      | otherwise = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wroHelp = True} rest
      | arg == "--json" = go opts {wroJson = True} rest
      | arg == "--confirm" = go opts {wroConfirm = True} rest
      | arg == "--from-step" =
          case rest of
            (v : r) -> parseBoundedInt "--from-step" 1 1000000 v >>= \n -> go opts {wroFromStep = Just n} r
            [] -> Left "--from-step requires a positive integer"
      | Just v <- T.stripPrefix "--from-step=" arg =
          parseBoundedInt "--from-step" 1 1000000 v >>= \n -> go opts {wroFromStep = Just n} rest
      | "-" `T.isPrefixOf` arg = Left ("Unknown flag for workflow:replay: " <> arg)
      | opts.wroWorkflowId == Nothing =
          parseWorkflowIdArg arg >>= \wid -> go opts {wroWorkflowId = Just wid} rest
      | otherwise = Left ("Unexpected extra argument for workflow:replay: " <> arg)

emitError :: Bool -> Text -> Text -> IO ExitCode
emitError jsonMode code msg = do
  if jsonMode
    then writeCliJsonError code (object ["message" .= msg])
    else do
      TIO.hPutStrLn stderr msg
      hFlush stderr
  pure (ExitFailure 2)

withLoadedAppEnv ::
  WorkflowCliConfig ->
  Bool ->
  (AppEnv -> IO ExitCode) ->
  IO ExitCode
withLoadedAppEnv cfg jsonMode action = do
  outcome <-
    try @SomeException $
      withResourceScope $ \scope -> do
        eEnv <- cfg.wccLoadAppEnv scope
        case eEnv of
          Left err -> emitError jsonMode "WorkflowConfigError" err
          Right env -> action env
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> emitError jsonMode "WorkflowCommandError" (T.pack (show ex))
    Right code -> pure code

workflowListCommand :: WorkflowCliConfig -> CliCommand
workflowListCommand cfg =
  CliCommand
    { cmdName = "workflow:list"
    , cmdSummary = "List durable workflow executions filtered by status or workflow name"
    , cmdRun = \args ->
        case parseWorkflowListOptions args of
          Left err -> emitError ("--json" `elem` args) "InvalidWorkflowArgs" err
          Right opts
            | opts.wloHelp -> do
                TIO.hPutStrLn stdout "Usage: workflow:list [--status STATUS] [--name NAME] [--limit N] [--json]"
                hFlush stdout
                pure ExitSuccess
            | otherwise ->
                withLoadedAppEnv cfg opts.wloJson $ \env -> do
                  rows <- runAppM env (listWorkflows opts.wloStatus opts.wloName opts.wloLimit)
                  if opts.wloJson
                    then
                      writeCanonicalJson $
                        object
                          [ "count" .= length rows
                          , "executions" .= rows
                          , "schemaVersion" .= schemaVersion
                          ]
                    else do
                      for_ rows $ \ex ->
                        TIO.hPutStrLn
                          stdout
                          ( "#"
                              <> T.pack (show ex.wfExecId.unWorkflowId)
                              <> " "
                              <> ex.wfExecName
                              <> " v"
                              <> T.pack (show ex.wfExecVersion)
                              <> " ["
                              <> workflowStatusToText ex.wfExecStatus
                              <> "]"
                          )
                      hFlush stdout
                  pure ExitSuccess
    }

workflowInspectCommand :: WorkflowCliConfig -> CliCommand
workflowInspectCommand cfg =
  CliCommand
    { cmdName = "workflow:inspect"
    , cmdSummary = "Inspect a workflow execution, its step log timeline, patch markers, and signals"
    , cmdRun = \args ->
        case parseWorkflowInspectOptions args of
          Left err -> emitError ("--json" `elem` args) "InvalidWorkflowArgs" err
          Right opts
            | opts.wioHelp -> do
                TIO.hPutStrLn stdout "Usage: workflow:inspect <workflow-id> [--json]"
                hFlush stdout
                pure ExitSuccess
            | Just wfId <- opts.wioWorkflowId ->
                withLoadedAppEnv cfg opts.wioJson $ \env -> do
                  mInsp <- runAppM env (inspectWorkflow wfId)
                  case mInsp of
                    Nothing ->
                      emitError
                        opts.wioJson
                        "WorkflowNotFound"
                        ("Workflow execution not found: " <> T.pack (show wfId.unWorkflowId))
                    Just insp -> do
                      if opts.wioJson
                        then
                          writeCanonicalJson $
                            object
                              [ "execution" .= insp.wiExecution
                              , "patches" .= insp.wiPatches
                              , "schemaVersion" .= schemaVersion
                              , "signals" .= insp.wiSignals
                              , "steps" .= insp.wiSteps
                              ]
                        else do
                          TIO.hPutStrLn
                            stdout
                            ( "Workflow #"
                                <> T.pack (show insp.wiExecution.wfExecId.unWorkflowId)
                                <> " ("
                                <> insp.wiExecution.wfExecName
                                <> ") status="
                                <> workflowStatusToText insp.wiExecution.wfExecStatus
                                <> " steps="
                                <> T.pack (show (length insp.wiSteps))
                                <> " signals="
                                <> T.pack (show (length insp.wiSignals))
                            )
                          hFlush stdout
                      pure ExitSuccess
            | otherwise -> emitError opts.wioJson "InvalidWorkflowArgs" "Missing workflow ID"
    }

workflowSignalCommand :: WorkflowCliConfig -> CliCommand
workflowSignalCommand cfg =
  CliCommand
    { cmdName = "workflow:signal"
    , cmdSummary = "Deliver an idempotent external signal to a workflow execution"
    , cmdRun = \args ->
        case parseWorkflowSignalOptions args of
          Left err -> emitError ("--json" `elem` args) "InvalidWorkflowArgs" err
          Right opts
            | opts.wsoHelp -> do
                TIO.hPutStrLn
                  stdout
                  "Usage: workflow:signal <workflow-id> <signal-name> --key <idempotency-key> [--payload JSON] [--json]"
                hFlush stdout
                pure ExitSuccess
            | Just wfId <- opts.wsoWorkflowId
            , Just sigName <- opts.wsoSignalName
            , Just idemKey <- opts.wsoIdempotencyKey ->
                withLoadedAppEnv cfg opts.wsoJson $ \env -> do
                  eRes <- runAppM env (signalWorkflow cfg.wccEngineConfig wfId sigName idemKey opts.wsoPayload)
                  case eRes of
                    Left err -> emitError opts.wsoJson "WorkflowSignalError" (T.pack (show err))
                    Right inserted -> do
                      if opts.wsoJson
                        then
                          writeCanonicalJson $
                            object
                              [ "deduplicated" .= not inserted
                              , "idempotencyKey" .= idemKey
                              , "schemaVersion" .= schemaVersion
                              , "signalName" .= sigName.unSignalName
                              , "workflowId" .= wfId
                              ]
                        else do
                          TIO.hPutStrLn
                            stdout
                            ( "Signal "
                                <> sigName.unSignalName
                                <> " for workflow #"
                                <> T.pack (show wfId.unWorkflowId)
                                <> (if inserted then " accepted" else " deduplicated")
                            )
                          hFlush stdout
                      pure ExitSuccess
            | otherwise -> emitError opts.wsoJson "InvalidWorkflowArgs" "Missing signal arguments"
    }

workflowCancelCommand :: WorkflowCliConfig -> CliCommand
workflowCancelCommand cfg =
  CliCommand
    { cmdName = "workflow:cancel"
    , cmdSummary = "Cancel an active workflow execution cleanly into Cancelled state"
    , cmdRun = \args ->
        case parseWorkflowCancelOptions args of
          Left err -> emitError ("--json" `elem` args) "InvalidWorkflowArgs" err
          Right opts
            | opts.wcoHelp -> do
                TIO.hPutStrLn stdout "Usage: workflow:cancel <workflow-id> [--reason TEXT] [--json]"
                hFlush stdout
                pure ExitSuccess
            | Just wfId <- opts.wcoWorkflowId ->
                withLoadedAppEnv cfg opts.wcoJson $ \env -> do
                  eRes <- runAppM env (cancelWorkflow wfId opts.wcoReason)
                  case eRes of
                    Left err -> emitError opts.wcoJson "WorkflowCancelError" (T.pack (show err))
                    Right updated -> do
                      if opts.wcoJson
                        then
                          writeCanonicalJson $
                            object
                              [ "execution" .= updated
                              , "schemaVersion" .= schemaVersion
                              ]
                        else do
                          TIO.hPutStrLn
                            stdout
                            ("Cancelled workflow #" <> T.pack (show wfId.unWorkflowId))
                          hFlush stdout
                      pure ExitSuccess
            | otherwise -> emitError opts.wcoJson "InvalidWorkflowArgs" "Missing workflow ID"
    }

workflowReplayCommand :: WorkflowCliConfig -> CliCommand
workflowReplayCommand cfg =
  CliCommand
    { cmdName = "workflow:replay"
    , cmdSummary =
        "Reset a workflow for replay (use --from-step N --confirm for audited step-log truncation)"
    , cmdRun = \args ->
        case parseWorkflowReplayOptions args of
          Left err -> emitError ("--json" `elem` args) "InvalidWorkflowArgs" err
          Right opts
            | opts.wroHelp -> do
                TIO.hPutStrLn stdout "Usage: workflow:replay <workflow-id> [--from-step N --confirm] [--json]"
                hFlush stdout
                pure ExitSuccess
            | Just wfId <- opts.wroWorkflowId ->
                withLoadedAppEnv cfg opts.wroJson $ \env -> do
                  mBefore <- runAppM env (inspectWorkflow wfId)
                  eRes <- runAppM env (replayWorkflow cfg.wccEngineConfig wfId opts.wroFromStep)
                  case eRes of
                    Left err -> emitError opts.wroJson "WorkflowReplayError" (T.pack (show err))
                    Right updated -> do
                      case opts.wroFromStep of
                        Just fromSeq ->
                          logWithLevel
                            env.logger
                            LogWarn
                            updated.wfExecCorrelationId
                            "workflow.cli.replay_from_step"
                            ( Map.fromList
                                [ ("workflowId", toJSON wfId)
                                , ("fromStep", toJSON fromSeq)
                                , ("confirmed", toJSON opts.wroConfirm)
                                ,
                                  ( "previousStatus"
                                  , toJSON (fmap (workflowStatusToText . (.wiExecution.wfExecStatus)) mBefore)
                                  )
                                ]
                            )
                        Nothing -> pure ()
                      if opts.wroJson
                        then
                          writeCanonicalJson $
                            object
                              [ "execution" .= updated
                              , "fromStep" .= opts.wroFromStep
                              , "schemaVersion" .= schemaVersion
                              ]
                        else do
                          TIO.hPutStrLn
                            stdout
                            ( "Queued replay for workflow #"
                                <> T.pack (show wfId.unWorkflowId)
                                <> maybe "" (\n -> " from step " <> T.pack (show n)) opts.wroFromStep
                            )
                          hFlush stdout
                      pure ExitSuccess
            | otherwise -> emitError opts.wroJson "InvalidWorkflowArgs" "Missing workflow ID"
    }

workflowCommands :: WorkflowCliConfig -> [CliCommand]
workflowCommands cfg =
  [ workflowListCommand cfg
  , workflowInspectCommand cfg
  , workflowSignalCommand cfg
  , workflowCancelCommand cfg
  , workflowReplayCommand cfg
  ]
