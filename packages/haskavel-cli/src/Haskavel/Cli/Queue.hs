module Haskavel.Cli.Queue (
  QueueCliConfig (..),
  WorkCliOptions (..),
  FailedCliOptions (..),
  RetryTarget (..),
  RetryCliOptions (..),
  parseWorkCliOptions,
  parseFailedCliOptions,
  parseRetryCliOptions,
  queueWorkCommand,
  queueFailedCommand,
  queueRetryCommand,
  queueCommands,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Data.Aeson (Value (..), object, (.=))
import Data.Char (isAsciiLower, isDigit)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (NominalDiffTime)
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Cli.Json (schemaVersion, writeCanonicalJson, writeCliJsonError)
import Haskavel.Config (CoreConfig (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Core.Lifecycle (ResourceScope, installShutdownHandlers, withResourceScope)
import Haskavel.Data.Tx (TxInfrastructureError (..))
import Haskavel.Extension (CliCommand (..))
import Haskavel.Jobs (
  JobEnvelope (..),
  JobError (..),
  JobId (..),
  JobRegistry,
  WorkerOptions (..),
  WorkerRunSummary (..),
  listFailedJobsPg,
  parseJobIdInt64,
  retryAllFailedJobsPg,
  retryFailedJobPg,
  runWorkerLoop,
  runWorkerOnce,
  workerOptionsFromConfig,
 )
import System.Exit (ExitCode (..))
import System.IO (hFlush, stderr, stdout)
import Text.Read (readMaybe)

-- | Application binding for the queue:work, queue:failed, and queue:retry CLI commands.
data QueueCliConfig = QueueCliConfig
  { qccLoadAppEnv :: !(ResourceScope -> IO (Either Text AppEnv))
  , qccJobRegistry :: !JobRegistry
  }

data WorkCliOptions = WorkCliOptions
  { wcoQueues :: !(Maybe [Text])
  , wcoConcurrency :: !(Maybe Int)
  , wcoOnce :: !Bool
  , wcoPollMs :: !(Maybe Int)
  , wcoLeaseSeconds :: !(Maybe NominalDiffTime)
  , wcoDrainSeconds :: !(Maybe NominalDiffTime)
  , wcoJson :: !Bool
  , wcoHelp :: !Bool
  }
  deriving stock (Eq, Show)

data FailedCliOptions = FailedCliOptions
  { fcoQueue :: !(Maybe Text)
  , fcoLimit :: !Int
  , fcoJson :: !Bool
  , fcoHelp :: !Bool
  }
  deriving stock (Eq, Show)

data RetryTarget
  = RetrySingle !JobId
  | RetryAll
  deriving stock (Eq, Show)

data RetryCliOptions = RetryCliOptions
  { rcoTarget :: !(Maybe RetryTarget)
  , rcoJson :: !Bool
  , rcoHelp :: !Bool
  }
  deriving stock (Eq, Show)

isValidQueueName :: Text -> Bool
isValidQueueName q =
  not (T.null q)
    && T.length q <= 64
    && T.all (\c -> isAsciiLower c || isDigit c || c == '_' || c == '.' || c == ':' || c == '-') q

parseQueueCsv :: Text -> Either Text [Text]
parseQueueCsv raw =
  let trimmed = T.strip raw
   in if T.null trimmed
        then Left "--queue requires at least one queue name"
        else
          let parts = map T.strip (T.splitOn "," trimmed)
           in if all isValidQueueName parts
                then Right parts
                else Left ("Invalid queue name in --queue: " <> raw)

parseBoundedIntArg :: Text -> Int -> Int -> Text -> Either Text Int
parseBoundedIntArg flag lo hi raw =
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

parsePositiveSecondsArg :: Text -> Text -> Either Text NominalDiffTime
parsePositiveSecondsArg flag raw =
  case readMaybe @Double (T.unpack (T.strip raw)) of
    Just d | not (isNaN d) && not (isInfinite d) && d >= 1.0 -> Right (realToFrac d)
    _ -> Left (flag <> " expects seconds >= 1, got: " <> raw)

parseWorkCliOptions :: [Text] -> Either Text WorkCliOptions
parseWorkCliOptions = go (WorkCliOptions Nothing Nothing False Nothing Nothing Nothing False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {wcoHelp = True} rest
      | arg == "--once" = go opts {wcoOnce = True} rest
      | arg == "--json" = go opts {wcoJson = True} rest
      | arg == "--queue" =
          takeVal "--queue" rest (\v r -> parseQueueCsv v >>= \qs -> go opts {wcoQueues = Just qs} r)
      | Just v <- T.stripPrefix "--queue=" arg =
          parseQueueCsv v >>= \qs -> go opts {wcoQueues = Just qs} rest
      | arg == "--concurrency" =
          takeVal
            "--concurrency"
            rest
            (\v r -> parseBoundedIntArg "--concurrency" 1 64 v >>= \n -> go opts {wcoConcurrency = Just n} r)
      | Just v <- T.stripPrefix "--concurrency=" arg =
          parseBoundedIntArg "--concurrency" 1 64 v >>= \n -> go opts {wcoConcurrency = Just n} rest
      | arg == "--poll-ms" =
          takeVal
            "--poll-ms"
            rest
            (\v r -> parseBoundedIntArg "--poll-ms" 50 60000 v >>= \n -> go opts {wcoPollMs = Just n} r)
      | Just v <- T.stripPrefix "--poll-ms=" arg =
          parseBoundedIntArg "--poll-ms" 50 60000 v >>= \n -> go opts {wcoPollMs = Just n} rest
      | arg == "--lease-seconds" =
          takeVal
            "--lease-seconds"
            rest
            (\v r -> parsePositiveSecondsArg "--lease-seconds" v >>= \s -> go opts {wcoLeaseSeconds = Just s} r)
      | Just v <- T.stripPrefix "--lease-seconds=" arg =
          parsePositiveSecondsArg "--lease-seconds" v >>= \s -> go opts {wcoLeaseSeconds = Just s} rest
      | arg == "--drain-seconds" =
          takeVal
            "--drain-seconds"
            rest
            (\v r -> parsePositiveSecondsArg "--drain-seconds" v >>= \s -> go opts {wcoDrainSeconds = Just s} r)
      | Just v <- T.stripPrefix "--drain-seconds=" arg =
          parsePositiveSecondsArg "--drain-seconds" v >>= \s -> go opts {wcoDrainSeconds = Just s} rest
      | otherwise = Left ("Unknown flag or argument for queue:work: " <> arg)

    takeVal flag [] _ = Left ("Missing value for " <> flag)
    takeVal flag (v : r) k
      | "--" `T.isPrefixOf` v = Left ("Missing value for " <> flag)
      | otherwise = k v r

parseFailedCliOptions :: [Text] -> Either Text FailedCliOptions
parseFailedCliOptions = go (FailedCliOptions Nothing 50 False False)
  where
    go opts [] = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {fcoHelp = True} rest
      | arg == "--json" = go opts {fcoJson = True} rest
      | arg == "--queue" =
          case rest of
            (v : r)
              | not ("--" `T.isPrefixOf` v) ->
                  if isValidQueueName (T.strip v)
                    then go opts {fcoQueue = Just (T.strip v)} r
                    else Left ("Invalid queue name for --queue: " <> v)
            _ -> Left "Missing value for --queue"
      | Just v <- T.stripPrefix "--queue=" arg =
          if isValidQueueName (T.strip v)
            then go opts {fcoQueue = Just (T.strip v)} rest
            else Left ("Invalid queue name for --queue: " <> v)
      | arg == "--limit" =
          case rest of
            (v : r)
              | not ("--" `T.isPrefixOf` v) ->
                  parseBoundedIntArg "--limit" 1 500 v >>= \n -> go opts {fcoLimit = n} r
            _ -> Left "Missing value for --limit"
      | Just v <- T.stripPrefix "--limit=" arg =
          parseBoundedIntArg "--limit" 1 500 v >>= \n -> go opts {fcoLimit = n} rest
      | otherwise = Left ("Unknown flag or argument for queue:failed: " <> arg)

parseRetryCliOptions :: [Text] -> Either Text RetryCliOptions
parseRetryCliOptions = go (RetryCliOptions Nothing False False)
  where
    go opts []
      | opts.rcoHelp = Right opts
      | Nothing <- opts.rcoTarget = Left "Usage: queue:retry <job-id> | --all [--json]"
      | otherwise = Right opts
    go opts (arg : rest)
      | arg == "--help" || arg == "-h" = go opts {rcoHelp = True} rest
      | arg == "--json" = go opts {rcoJson = True} rest
      | arg == "--all" =
          case opts.rcoTarget of
            Nothing -> go opts {rcoTarget = Just RetryAll} rest
            Just _ -> Left "Specify either a <job-id> or --all, not both"
      | "-" `T.isPrefixOf` arg = Left ("Unknown flag for queue:retry: " <> arg)
      | otherwise =
          case opts.rcoTarget of
            Just _ -> Left "Specify either a single <job-id> or --all, not both"
            Nothing ->
              let jid = JobId (T.strip arg)
               in case parseJobIdInt64 jid of
                    Left _ -> Left ("Invalid numeric job ID: " <> arg)
                    Right _ -> go opts {rcoTarget = Just (RetrySingle jid)} rest

queueCommands :: QueueCliConfig -> [CliCommand]
queueCommands cfg =
  [ queueWorkCommand cfg
  , queueFailedCommand cfg
  , queueRetryCommand cfg
  ]

queueWorkCommand :: QueueCliConfig -> CliCommand
queueWorkCommand cfg =
  CliCommand
    { cmdName = "queue:work"
    , cmdSummary = "Process durable PostgreSQL 16 background jobs with leases and graceful drain"
    , cmdRun = runQueueWork
    }
  where
    usage :: Text
    usage =
      "queue:work [--queue CSV] [--concurrency N] [--once] [--poll-ms N] [--lease-seconds N] [--drain-seconds N] [--json]"

    runQueueWork :: [Text] -> IO ExitCode
    runQueueWork args =
      let wantsJson = "--json" `elem` args
       in case parseWorkCliOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.wcoHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedQueueCli opts.wcoJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.qccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.wcoJson cfgErr
                        Right env -> do
                          baseOpts <- workerOptionsFromConfig env.config.queue
                          let effectiveLease = fromMaybe baseOpts.woLeaseSeconds opts.wcoLeaseSeconds
                              effectiveHeartbeat =
                                if baseOpts.woHeartbeatSeconds < effectiveLease
                                  then baseOpts.woHeartbeatSeconds
                                  else max 0.25 (effectiveLease / 3)
                              finalOpts =
                                baseOpts
                                  { woQueues = fromMaybe baseOpts.woQueues opts.wcoQueues
                                  , woConcurrency = fromMaybe baseOpts.woConcurrency opts.wcoConcurrency
                                  , woPollIntervalMs = fromMaybe baseOpts.woPollIntervalMs opts.wcoPollMs
                                  , woLeaseSeconds = effectiveLease
                                  , woHeartbeatSeconds = effectiveHeartbeat
                                  , woDrainTimeout = fromMaybe baseOpts.woDrainTimeout opts.wcoDrainSeconds
                                  }
                          installShutdownHandlers env.shutdown env.logger
                          summary <-
                            if opts.wcoOnce
                              then runWorkerOnce env cfg.qccJobRegistry finalOpts
                              else runWorkerLoop env cfg.qccJobRegistry finalOpts
                          if opts.wcoJson
                            then
                              writeCanonicalJson
                                ( object
                                    [ "drainedCleanly" .= summary.wrsDrainedCleanly
                                    , "failed" .= summary.wrsFailed
                                    , "processed" .= summary.wrsProcessed
                                    , "queues" .= summary.wrsQueues
                                    , "reclaimedExpired" .= summary.wrsReclaimedExpired
                                    , "retried" .= summary.wrsRetried
                                    , "schemaVersion" .= schemaVersion
                                    , "succeeded" .= summary.wrsSucceeded
                                    , "workerId" .= summary.wrsWorkerId
                                    ]
                                )
                            else do
                              TIO.putStrLn
                                ( "Worker "
                                    <> summary.wrsWorkerId
                                    <> " finished (processed="
                                    <> T.pack (show summary.wrsProcessed)
                                    <> ", succeeded="
                                    <> T.pack (show summary.wrsSucceeded)
                                    <> ", retried="
                                    <> T.pack (show summary.wrsRetried)
                                    <> ", failed="
                                    <> T.pack (show summary.wrsFailed)
                                    <> ", reclaimedExpired="
                                    <> T.pack (show summary.wrsReclaimedExpired)
                                    <> ", drainedCleanly="
                                    <> T.pack (show summary.wrsDrainedCleanly)
                                    <> ")"
                                )
                              hFlush stdout
                          pure ExitSuccess

queueFailedCommand :: QueueCliConfig -> CliCommand
queueFailedCommand cfg =
  CliCommand
    { cmdName = "queue:failed"
    , cmdSummary = "List quarantined failed background jobs and failure diagnostics"
    , cmdRun = runQueueFailed
    }
  where
    usage :: Text
    usage = "queue:failed [--queue NAME] [--limit N] [--json]"

    runQueueFailed :: [Text] -> IO ExitCode
    runQueueFailed args =
      let wantsJson = "--json" `elem` args
       in case parseFailedCliOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.fcoHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedQueueCli opts.fcoJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.qccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.fcoJson cfgErr
                        Right env -> do
                          pool <- maybe (throwIO MissingDatabasePool) pure env.dbPool
                          failedJobs <- listFailedJobsPg pool opts.fcoQueue opts.fcoLimit
                          if opts.fcoJson
                            then
                              writeCanonicalJson
                                ( object
                                    [ "failedJobs" .= map failedJobSummaryJson failedJobs
                                    , "schemaVersion" .= schemaVersion
                                    ]
                                )
                            else do
                              if null failedJobs
                                then TIO.putStrLn "No failed jobs found."
                                else for_ failedJobs $ \job ->
                                  TIO.putStrLn
                                    ( "  #"
                                        <> job.jobEnvId.unJobId
                                        <> " ["
                                        <> job.jobEnvQueue
                                        <> "] "
                                        <> job.jobEnvType
                                        <> " v"
                                        <> T.pack (show job.jobEnvPayloadVersion)
                                        <> " attempts="
                                        <> T.pack (show job.jobEnvAttempts)
                                        <> "/"
                                        <> T.pack (show job.jobEnvMaxAttempts)
                                    )
                              hFlush stdout
                          pure ExitSuccess

failedJobSummaryJson :: JobEnvelope -> Value
failedJobSummaryJson job =
  object
    [ "attempts" .= job.jobEnvAttempts
    , "correlationId" .= job.jobEnvCorrelationId
    , "failedAt" .= job.jobEnvFailedAt
    , "id" .= job.jobEnvId.unJobId
    , "jobType" .= job.jobEnvType
    , "lastError" .= job.jobEnvLastError
    , "maxAttempts" .= job.jobEnvMaxAttempts
    , "payloadVersion" .= job.jobEnvPayloadVersion
    , "queue" .= job.jobEnvQueue
    ]

queueRetryCommand :: QueueCliConfig -> CliCommand
queueRetryCommand cfg =
  CliCommand
    { cmdName = "queue:retry"
    , cmdSummary = "Re-queue one failed job by ID or all failed jobs with --all"
    , cmdRun = runQueueRetry
    }
  where
    usage :: Text
    usage = "queue:retry <job-id> | --all [--json]"

    runQueueRetry :: [Text] -> IO ExitCode
    runQueueRetry args =
      let wantsJson = "--json" `elem` args
       in case parseRetryCliOptions args of
            Left err -> reportUsageError wantsJson err usage
            Right opts
              | opts.rcoHelp -> do
                  TIO.putStrLn ("Usage: " <> usage)
                  hFlush stdout
                  pure ExitSuccess
              | otherwise ->
                  guardedQueueCli opts.rcoJson $
                    withResourceScope $ \scope -> do
                      envRes <- cfg.qccLoadAppEnv scope
                      case envRes of
                        Left cfgErr -> reportConfigError opts.rcoJson cfgErr
                        Right env -> do
                          pool <- maybe (throwIO MissingDatabasePool) pure env.dbPool
                          case opts.rcoTarget of
                            Nothing -> reportUsageError opts.rcoJson "Missing <job-id> or --all" usage
                            Just RetryAll -> do
                              retriedIds <- retryAllFailedJobsPg pool
                              emitRetrySuccess opts.rcoJson retriedIds
                              pure ExitSuccess
                            Just (RetrySingle jid) -> do
                              ok <- retryFailedJobPg pool jid
                              if ok
                                then do
                                  emitRetrySuccess opts.rcoJson [jid]
                                  pure ExitSuccess
                                else do
                                  let msg = "Failed job not found in 'failed' state: " <> jid.unJobId
                                  if opts.rcoJson
                                    then
                                      writeCliJsonError
                                        "JobNotFound"
                                        (object ["jobId" .= jid.unJobId, "message" .= msg])
                                    else do
                                      TIO.hPutStrLn stderr msg
                                      hFlush stderr
                                  pure (ExitFailure 1)

emitRetrySuccess :: Bool -> [JobId] -> IO ()
emitRetrySuccess asJson jids =
  if asJson
    then
      writeCanonicalJson
        ( object
            [ "jobIds" .= map (.unJobId) jids
            , "retriedCount" .= length jids
            , "schemaVersion" .= schemaVersion
            ]
        )
    else do
      TIO.putStrLn
        ( "Re-queued "
            <> T.pack (show (length jids))
            <> " failed job(s)."
        )
      hFlush stdout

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

guardedQueueCli :: Bool -> IO ExitCode -> IO ExitCode
guardedQueueCli asJson action = do
  res <- try @SomeException action
  case res of
    Right rc -> pure rc
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (rc :: ExitCode) <- fromException ex -> throwIO rc
      | Just (PostgresOnlyOperationInSqlite msg) <- fromException ex ->
          reportFailure asJson "PostgresOnlyOperationInSqlite" msg (ExitFailure 1)
      | Just (MissingDatabasePool) <- fromException ex ->
          reportFailure asJson "DatabaseError" "Database pool is not configured" (ExitFailure 1)
      | Just (JobInvalidOption msg) <- fromException ex ->
          reportFailure asJson "InvalidUsage" msg (ExitFailure 2)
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
          reportFailure asJson "QueueCliError" (T.pack (show ex)) (ExitFailure 1)

reportFailure :: Bool -> Text -> Text -> ExitCode -> IO ExitCode
reportFailure asJson code msg rc = do
  if asJson
    then writeCliJsonError code (object ["message" .= msg])
    else do
      TIO.hPutStrLn stderr msg
      hFlush stderr
  pure rc
