module Haskavel.Cli.Schedule (
  ScheduleCliConfig (..),
  ScheduleListOptions (..),
  ScheduleRunOptions (..),
  ScheduleWorkOptions (..),
  CachePruneOptions (..),
  parseScheduleListOptions,
  parseScheduleRunOptions,
  parseScheduleWorkOptions,
  parseCachePruneOptions,
  scheduleListCommand,
  scheduleRunCommand,
  scheduleWorkCommand,
  cachePruneCommand,
  scheduleCommands,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Value, object, (.=))
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Cache (CacheBackendScope (..), CacheStore (..))
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Config (CoreConfig (..), ScheduleConfig (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Core.Lifecycle (ResourceScope, installShutdownHandlers, withResourceScope)
import Haskavel.Data.Tx (TxInfrastructureError (..))
import Haskavel.Extension (CliCommand (..))
import Haskavel.RateLimit (RateLimiter (..))
import Haskavel.Schedule (
  OverlapPolicy (..),
  ScheduleError (..),
  ScheduleExecutionMode (..),
  ScheduleRegistry,
  ScheduleRunOutcome (..),
  ScheduleRunStatus (..),
  ScheduleTickSummary (..),
  ScheduledTask (..),
  SchedulerLoopSummary (..),
  listScheduledTasks,
  renderCronExpr,
  runDueTasksOnce,
  runSchedulerLoop,
 )
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)
import Text.Read (readMaybe)

-- | Application binding for schedule:list, schedule:run, schedule:work, and cache:prune.
data ScheduleCliConfig = ScheduleCliConfig
  { sccLoadAppEnv :: !(ResourceScope -> IO (Either Text AppEnv))
  , sccRegistry :: !ScheduleRegistry
  }

data ScheduleListOptions = ScheduleListOptions
  { sloJson :: !Bool
  , sloHelp :: !Bool
  }
  deriving stock (Eq, Show)

data ScheduleRunOptions = ScheduleRunOptions
  { sroLocal :: !Bool
  , sroJson :: !Bool
  , sroHelp :: !Bool
  }
  deriving stock (Eq, Show)

data ScheduleWorkOptions = ScheduleWorkOptions
  { swoTickSeconds :: !(Maybe NominalDiffTime)
  , swoJson :: !Bool
  , swoHelp :: !Bool
  }
  deriving stock (Eq, Show)

data CachePruneOptions = CachePruneOptions
  { cpoJson :: !Bool
  , cpoHelp :: !Bool
  }
  deriving stock (Eq, Show)

parseScheduleListOptions :: [Text] -> Either Text ScheduleListOptions
parseScheduleListOptions = go (ScheduleListOptions False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {sloHelp = True} rest
      | arg == "--json" = go opts {sloJson = True} rest
      | otherwise = Left ("Unknown flag or argument for schedule:list: " <> arg)

parseScheduleRunOptions :: [Text] -> Either Text ScheduleRunOptions
parseScheduleRunOptions = go (ScheduleRunOptions False False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {sroHelp = True} rest
      | arg == "--local" = go opts {sroLocal = True} rest
      | arg == "--json" = go opts {sroJson = True} rest
      | otherwise = Left ("Unknown flag or argument for schedule:run: " <> arg)

parsePositiveTickSeconds :: Text -> Either Text NominalDiffTime
parsePositiveTickSeconds raw =
  case readMaybe @Double (T.unpack (T.strip raw)) of
    Just d | not (isNaN d) && not (isInfinite d) && d >= 0.05 && d <= 3600 -> Right (realToFrac d)
    _ -> Left ("--tick-seconds expects a number in 0.05..3600, got: " <> raw)

parseScheduleWorkOptions :: [Text] -> Either Text ScheduleWorkOptions
parseScheduleWorkOptions = go (ScheduleWorkOptions Nothing False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {swoHelp = True} rest
      | arg == "--json" = go opts {swoJson = True} rest
      | arg == "--tick-seconds" =
          case rest of
            (v : r)
              | not ("--" `T.isPrefixOf` v) ->
                  parsePositiveTickSeconds v >>= \secs -> go opts {swoTickSeconds = Just secs} r
            _ -> Left "Missing value for --tick-seconds"
      | Just v <- T.stripPrefix "--tick-seconds=" arg =
          parsePositiveTickSeconds v >>= \secs -> go opts {swoTickSeconds = Just secs} rest
      | otherwise = Left ("Unknown flag or argument for schedule:work: " <> arg)

parseCachePruneOptions :: [Text] -> Either Text CachePruneOptions
parseCachePruneOptions = go (CachePruneOptions False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {cpoHelp = True} rest
      | arg == "--json" = go opts {cpoJson = True} rest
      | otherwise = Left ("Unknown flag or argument for cache:prune: " <> arg)

scheduleCommands :: ScheduleCliConfig -> [CliCommand]
scheduleCommands cfg =
  [ scheduleListCommand cfg
  , scheduleRunCommand cfg
  , scheduleWorkCommand cfg
  , cachePruneCommand cfg
  ]

overlapPolicyText :: OverlapPolicy -> Text
overlapPolicyText SkipIfRunning = "skip_if_running"
overlapPolicyText AllowOverlap = "allow_overlap"

executionModeText :: ScheduleExecutionMode -> Text
executionModeText ScheduleDistributedPostgres = "distributed_postgres"
executionModeText ScheduleLocalDevOnly = "local_dev_only"

backendScopeText :: CacheBackendScope -> Text
backendScopeText LocalProcessOnly = "local_process_only"
backendScopeText SharedPostgres = "shared_postgres"
backendScopeText (SharedExternal name) = "shared_external:" <> name

runStatusText :: ScheduleRunStatus -> Text
runStatusText status =
  case status of
    RunSucceeded -> "succeeded"
    RunStarted -> "started"
    RunFailed _ -> "failed"
    RunSkippedOverlap -> "skipped_overlap"
    RunSkippedAlreadyRan -> "skipped_already_ran"
    RunTimedOut -> "timed_out"

taskToJson :: ScheduledTask -> Value
taskToJson t =
  object
    [ "cron" .= renderCronExpr t.taskCron
    , "description" .= t.taskDescription
    , "leaseSeconds" .= (round t.taskLeaseSeconds :: Int)
    , "name" .= t.taskName
    , "overlapPolicy" .= overlapPolicyText t.taskOverlapPolicy
    ]

outcomeToJson :: ScheduleRunOutcome -> Value
outcomeToJson o =
  let baseFields =
        [ "correlationId" .= o.outcomeCorrelationId
        , "durationMs" .= o.outcomeDurationMs
        , "scheduledFor" .= o.outcomeScheduledFor
        , "status" .= runStatusText o.outcomeStatus
        , "taskName" .= o.outcomeTaskName
        ]
      errFields =
        case o.outcomeStatus of
          RunFailed errMsg -> ["error" .= errMsg]
          _ -> []
   in object (baseFields <> errFields)

scheduleListCommand :: ScheduleCliConfig -> CliCommand
scheduleListCommand cfg =
  CliCommand
    { cmdName = "schedule:list"
    , cmdSummary = "List registered recurring scheduled tasks, cron expressions, and overlap policies"
    , cmdRun = runScheduleList
    }
  where
    usage :: Text
    usage = "schedule:list [--json]"

    runScheduleList :: [Text] -> IO ExitCode
    runScheduleList args =
      let wantsJson = "--json" `elem` args
       in case parseScheduleListOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.sloHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise -> do
                  let tasks = listScheduledTasks cfg.sccRegistry
                  if opts.sloJson
                    then
                      writeCanonicalJson
                        ( object
                            [ "schemaVersion" .= schemaVersion
                            , "tasks" .= map taskToJson tasks
                            ]
                        )
                    else do
                      if null tasks
                        then TIO.putStrLn "No scheduled tasks registered."
                        else for_ tasks $ \t ->
                          TIO.putStrLn
                            ( "  "
                                <> t.taskName
                                <> " ["
                                <> renderCronExpr t.taskCron
                                <> "] ("
                                <> overlapPolicyText t.taskOverlapPolicy
                                <> ", lease="
                                <> T.pack (show (round t.taskLeaseSeconds :: Int))
                                <> "s) - "
                                <> t.taskDescription
                            )
                      hFlush stdout
                  pure ExitSuccess

scheduleRunCommand :: ScheduleCliConfig -> CliCommand
scheduleRunCommand cfg =
  CliCommand
    { cmdName = "schedule:run"
    , cmdSummary =
        "Evaluate due scheduled tasks once (PostgreSQL 16 distributed locks or --local dev/test)"
    , cmdRun = runScheduleRun
    }
  where
    usage :: Text
    usage = "schedule:run [--local] [--json]"

    runScheduleRun :: [Text] -> IO ExitCode
    runScheduleRun args =
      let wantsJson = "--json" `elem` args
       in case parseScheduleRunOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.sroHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedScheduleCli opts.sroJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.sccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.sroJson cfgErr
                        Right env -> do
                          let mode =
                                if opts.sroLocal
                                  then ScheduleLocalDevOnly
                                  else ScheduleDistributedPostgres
                          summary <- runDueTasksOnce env mode cfg.sccRegistry
                          if opts.sroJson
                            then
                              writeCanonicalJson
                                ( object
                                    [ "acquiredLeadership" .= summary.tickAcquiredLeadership
                                    , "evaluatedAt" .= summary.tickEvaluatedAt
                                    , "mode" .= executionModeText summary.tickMode
                                    , "outcomes" .= map outcomeToJson summary.tickOutcomes
                                    , "schemaVersion" .= schemaVersion
                                    ]
                                )
                            else do
                              TIO.putStrLn
                                ( "Scheduler tick ("
                                    <> executionModeText summary.tickMode
                                    <> ", leadership="
                                    <> T.pack (show summary.tickAcquiredLeadership)
                                    <> "): "
                                    <> T.pack (show (length summary.tickOutcomes))
                                    <> " due task(s) evaluated."
                                )
                              for_ summary.tickOutcomes $ \o ->
                                TIO.putStrLn
                                  ( "  - "
                                      <> o.outcomeTaskName
                                      <> ": "
                                      <> runStatusText o.outcomeStatus
                                      <> " ("
                                      <> T.pack (show o.outcomeDurationMs)
                                      <> "ms, "
                                      <> o.outcomeCorrelationId
                                      <> ")"
                                  )
                              hFlush stdout
                          pure ExitSuccess

scheduleWorkCommand :: ScheduleCliConfig -> CliCommand
scheduleWorkCommand cfg =
  CliCommand
    { cmdName = "schedule:work"
    , cmdSummary =
        "Run the continuous PostgreSQL 16 distributed scheduler loop with graceful SIGTERM drain"
    , cmdRun = runScheduleWork
    }
  where
    usage :: Text
    usage = "schedule:work [--tick-seconds N] [--json]"

    runScheduleWork :: [Text] -> IO ExitCode
    runScheduleWork args =
      let wantsJson = "--json" `elem` args
       in case parseScheduleWorkOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.swoHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedScheduleCli opts.swoJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.sccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.swoJson cfgErr
                        Right env -> do
                          let tickSecs = fromMaybe env.config.schedule.schedulerTickSeconds opts.swoTickSeconds
                          installShutdownHandlers env.shutdown env.logger
                          summary <- runSchedulerLoop env tickSecs cfg.sccRegistry
                          if opts.swoJson
                            then
                              writeCanonicalJson
                                ( object
                                    [ "drainedCleanly" .= summary.loopDrainedCleanly
                                    , "mode" .= executionModeText summary.loopMode
                                    , "schemaVersion" .= schemaVersion
                                    , "tasksExecuted" .= summary.loopTasksExecuted
                                    , "ticksCompleted" .= summary.loopTicksCompleted
                                    ]
                                )
                            else do
                              TIO.putStrLn
                                ( "Scheduler loop stopped cleanly (ticks="
                                    <> T.pack (show summary.loopTicksCompleted)
                                    <> ", tasksExecuted="
                                    <> T.pack (show summary.loopTasksExecuted)
                                    <> ", drainedCleanly="
                                    <> T.pack (show summary.loopDrainedCleanly)
                                    <> ")."
                                )
                              hFlush stdout
                          pure ExitSuccess

cachePruneCommand :: ScheduleCliConfig -> CliCommand
cachePruneCommand cfg =
  CliCommand
    { cmdName = "cache:prune"
    , cmdSummary = "Prune expired entries from the active cache store"
    , cmdRun = runCachePrune
    }
  where
    usage :: Text
    usage = "cache:prune [--json]"

    runCachePrune :: [Text] -> IO ExitCode
    runCachePrune args =
      let wantsJson = "--json" `elem` args
       in case parseCachePruneOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.cpoHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedScheduleCli opts.cpoJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.sccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.cpoJson cfgErr
                        Right env -> do
                          prunedEntries <- env.cache.cachePruneExpired
                          let _ = env.rateLimiter.rateLimitScope
                          if opts.cpoJson
                            then
                              writeCanonicalJson
                                ( object
                                    [ "backendScope" .= backendScopeText env.cache.cacheScope
                                    , "prunedEntries" .= prunedEntries
                                    , "schemaVersion" .= schemaVersion
                                    ]
                                )
                            else do
                              TIO.putStrLn
                                ( "Pruned "
                                    <> T.pack (show prunedEntries)
                                    <> " expired cache entry/entries ("
                                    <> backendScopeText env.cache.cacheScope
                                    <> ")."
                                )
                              hFlush stdout
                          pure ExitSuccess

reportUsageError :: Bool -> Text -> Text -> IO ExitCode
reportUsageError asJson err usage = do
  if asJson
    then
      writeCliJsonError
        "InvalidUsage"
        (object ["message" .= err, "usage" .= usage])
    else do
      TIO.hPutStrLn stderr err
      TIO.hPutStrLn stderr ("Usage: " <> usage)
      hFlush stderr
  pure (ExitFailure 2)

reportConfigError :: Bool -> Text -> IO ExitCode
reportConfigError asJson err = do
  if asJson
    then
      writeCliJsonError
        "InvalidConfig"
        (object ["message" .= err])
    else do
      TIO.hPutStrLn stderr err
      hFlush stderr
  pure (ExitFailure 2)

guardedScheduleCli :: Bool -> IO ExitCode -> IO ExitCode
guardedScheduleCli asJson action = do
  res <- try @SomeException action
  case res of
    Right rc -> pure rc
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (rc :: ExitCode) <- fromException ex -> throwIO rc
      | Just (ScheduleSqliteDistributedUnsupported msg) <- fromException ex ->
          reportFailure asJson "ScheduleSqliteDistributedUnsupported" msg (ExitFailure 1)
      | Just (ScheduleLocalForbiddenInProduction msg) <- fromException ex ->
          reportFailure asJson "ScheduleLocalForbiddenInProduction" msg (ExitFailure 2)
      | Just ScheduleMissingDbPool <- fromException ex ->
          reportFailure asJson "DatabaseError" "Database pool is not configured" (ExitFailure 1)
      | Just (PostgresOnlyOperationInSqlite msg) <- fromException ex ->
          reportFailure asJson "PostgresOnlyOperationInSqlite" msg (ExitFailure 1)
      | Just MissingDatabasePool <- fromException ex ->
          reportFailure asJson "DatabaseError" "Database pool is not configured" (ExitFailure 1)
      | Just (sqlErr :: PG.SqlError) <- fromException ex ->
          reportFailure
            asJson
            "DatabaseError"
            ( "PostgreSQL error ("
                <> TE.decodeUtf8Lenient sqlErr.sqlState
                <> "): "
                <> TE.decodeUtf8Lenient sqlErr.sqlErrorMsg
            )
            (ExitFailure 1)
      | otherwise ->
          reportFailure asJson "ScheduleCliError" (T.pack (show ex)) (ExitFailure 1)

reportFailure :: Bool -> Text -> Text -> ExitCode -> IO ExitCode
reportFailure asJson code msg rc = do
  if asJson
    then writeCliJsonError code (object ["message" .= msg])
    else do
      TIO.hPutStrLn stderr msg
      hFlush stderr
  pure rc
