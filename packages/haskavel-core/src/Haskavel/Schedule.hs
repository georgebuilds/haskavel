module Haskavel.Schedule (
  -- * Pure 5-field POSIX cron parser and evaluator
  CronField (..),
  CronParseError (..),
  CronExpr (..),
  parseCronExpr,
  renderCronExpr,
  floorToMinute,
  isDueAt,

  -- * Advisory lock constants (locked by Stage 3 Shared Seam Contract)
  schedulerLeadershipLockClassId,
  schedulerLeadershipLockObjId,
  schedulerOverlapLockClassId,

  -- * Task definitions and registry
  OverlapPolicy (..),
  ScheduleExecutionMode (..),
  ScheduleError (..),
  ScheduledTaskContext (..),
  ScheduledTask (..),
  ScheduleRegistry,
  emptyScheduleRegistry,
  registerScheduledTask,
  listScheduledTasks,

  -- * Run outcomes and execution loops
  ScheduleRunStatus (..),
  scheduleRunStatusCountsAsCompleted,
  ScheduleRunOutcome (..),
  ScheduleTickSummary (..),
  SchedulerLoopSummary (..),
  runDueTasksOnce,
  runSchedulerLoop,
  expireStaleTaskLeasesPg,
) where

import Control.Concurrent.Async (Async, async, cancel, poll, waitCatch)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  fromException,
  mask,
  onException,
  throwIO,
  try,
  uninterruptibleMask_,
 )
import Control.Monad (forM_, void, when)
import Crypto.Random (getRandomBytes)
import Data.Aeson (Value, toJSON)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Char (isDigit, isSpace, ord, toLower)
import Data.Foldable (traverse_)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Int (Int32, Int64)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Pool (Pool, destroyResource, putResource, takeResource, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (
  DayOfWeek (..),
  NominalDiffTime,
  TimeOfDay (..),
  UTCTime (..),
  addUTCTime,
  dayOfWeek,
  secondsToDiffTime,
  timeToTimeOfDay,
  toGregorian,
 )
import Database.Persist.Sql (SqlBackend)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Config (AppEnvMode (Production), CoreConfig (..), DbDialect (..))
import Haskavel.Core.App (AppEnv (..), AppM, runAppM)
import Haskavel.Core.Lifecycle (
  isShuttingDown,
  raceWithDeadline,
  waitForShutdownOrDelay,
 )
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), resolveTxBackendHandle)
import Haskavel.Observability (
  SpanContext (..),
  SpanKind (SpanScheduler),
  runWithSpan,
  scrubSecretsText,
 )
import Haskavel.Services (
  Clock (..),
  LogCorrelation (..),
  LogLevel (..),
  logWithClock,
  logWithCorrelation,
 )
import Haskavel.Web.Security (defaultSecretAuditConfig)
import System.Posix.Process (getProcessID)
import System.Posix.Unistd (SystemID (..), getSystemID)
import Text.Read (readMaybe)

schedulerLeadershipLockClassId :: Int32
schedulerLeadershipLockClassId = 1819436653

schedulerLeadershipLockObjId :: Int32
schedulerLeadershipLockObjId = 1

schedulerOverlapLockClassId :: Int32
schedulerOverlapLockClassId = 1819436654

data CronField
  = CronMinute
  | CronHour
  | CronDayOfMonth
  | CronMonth
  | CronDayOfWeek
  deriving stock (Eq, Ord, Show)

data CronParseError
  = CronWrongFieldCount !Int
  | CronInvalidField !CronField !Text !Text
  deriving stock (Eq, Show)

data CronExpr = CronExpr
  { cronSource :: !Text
  , cronMinutes :: !IntSet
  , cronHours :: !IntSet
  , cronDaysOfMonth :: !IntSet
  , cronMonths :: !IntSet
  , cronDaysOfWeek :: !IntSet
  , cronDomWildcard :: !Bool
  , cronDowWildcard :: !Bool
  }
  deriving stock (Eq, Show)

parseCronExpr :: Text -> Either CronParseError CronExpr
parseCronExpr raw =
  case T.words (T.strip raw) of
    [mTok, hTok, domTok, monTok, dowTok] -> do
      mins <- parseField CronMinute 0 59 59 id mTok
      hrs <- parseField CronHour 0 23 23 id hTok
      doms <- parseField CronDayOfMonth 1 31 31 id domTok
      mons <- parseField CronMonth 1 12 12 id monTok
      dows <- parseField CronDayOfWeek 0 6 7 (\n -> if n == 7 then 0 else n) dowTok
      pure
        CronExpr
          { cronSource = T.unwords [mTok, hTok, domTok, monTok, dowTok]
          , cronMinutes = mins
          , cronHours = hrs
          , cronDaysOfMonth = doms
          , cronMonths = mons
          , cronDaysOfWeek = dows
          , cronDomWildcard = domTok == "*"
          , cronDowWildcard = dowTok == "*"
          }
    other -> Left (CronWrongFieldCount (length other))

parseField ::
  CronField ->
  Int ->
  Int ->
  Int ->
  (Int -> Int) ->
  Text ->
  Either CronParseError IntSet
parseField field lo wildHi maxAllowed normalize tok = do
  let items = T.splitOn "," tok
  when (null items || any T.null items) $
    Left (CronInvalidField field tok "Empty item in comma-separated list")
  sets <- traverse (parseItem field lo wildHi maxAllowed normalize) items
  pure (IntSet.unions sets)

parseItem ::
  CronField ->
  Int ->
  Int ->
  Int ->
  (Int -> Int) ->
  Text ->
  Either CronParseError IntSet
parseItem field lo wildHi maxAllowed normalize item =
  case T.splitOn "/" item of
    [basePart] -> parseBase basePart 1
    [basePart, stepPart] -> do
      step <- parseStep stepPart
      parseBase basePart step
    _ -> Left (CronInvalidField field item "Unexpected '/' in cron field token")
  where
    parseStep sTok =
      if T.null sTok || not (T.all isDigit sTok)
        then Left (CronInvalidField field item "Step must be a positive integer")
        else case readMaybe @Int (T.unpack sTok) of
          Just s | s >= 1 -> Right s
          _ -> Left (CronInvalidField field item "Step must be >= 1")

    parseNum nTok =
      if T.null nTok || not (T.all isDigit nTok)
        then Left (CronInvalidField field item ("Invalid integer token: " <> nTok))
        else case readMaybe @Int (T.unpack nTok) of
          Just n | n >= lo && n <= maxAllowed -> Right n
          _ ->
            Left
              ( CronInvalidField
                  field
                  item
                  ( "Value out of range "
                      <> T.pack (show lo)
                      <> ".."
                      <> T.pack (show maxAllowed)
                      <> ": "
                      <> nTok
                  )
              )

    stepRange a b step =
      IntSet.fromList [normalize v | v <- [a, a + step .. b]]

    parseBase base step
      | base == "*" = Right (stepRange lo wildHi step)
      | "-" `T.isInfixOf` base =
          case T.splitOn "-" base of
            [aTok, bTok] -> do
              a <- parseNum aTok
              b <- parseNum bTok
              if a > b
                then Left (CronInvalidField field item "Range start must be <= range end")
                else Right (stepRange a b step)
            _ -> Left (CronInvalidField field item "Malformed range expression")
      | otherwise = do
          a <- parseNum base
          if "/" `T.isInfixOf` item
            then
              let upper = if a > wildHi then maxAllowed else wildHi
               in Right (stepRange a upper step)
            else Right (IntSet.singleton (normalize a))

renderCronExpr :: CronExpr -> Text
renderCronExpr expr = expr.cronSource

floorToMinute :: UTCTime -> UTCTime
floorToMinute (UTCTime day diffTime) =
  let wholeSecs :: Integer
      wholeSecs = floor diffTime
      clampedSecs = min 86399 (max 0 wholeSecs)
      flooredSecs = (clampedSecs `div` 60) * 60
   in UTCTime day (secondsToDiffTime flooredSecs)

dayOfWeekToPosix :: DayOfWeek -> Int
dayOfWeekToPosix dow =
  case dow of
    Sunday -> 0
    Monday -> 1
    Tuesday -> 2
    Wednesday -> 3
    Thursday -> 4
    Friday -> 5
    Saturday -> 6

isDueAt :: CronExpr -> UTCTime -> Bool
isDueAt expr (UTCTime day diffTime) =
  let (_, month, dayOfMonth) = toGregorian day
      clampedDiff = min 86399 (max 0 diffTime)
      tod = timeToTimeOfDay clampedDiff
      minute = todMin tod
      hour = todHour tod
      dow = dayOfWeekToPosix (dayOfWeek day)
      minOk = IntSet.member minute expr.cronMinutes
      hourOk = IntSet.member hour expr.cronHours
      monOk = IntSet.member month expr.cronMonths
      domOk = IntSet.member dayOfMonth expr.cronDaysOfMonth
      dowOk = IntSet.member dow expr.cronDaysOfWeek
      dayOk =
        if not expr.cronDomWildcard && not expr.cronDowWildcard
          then domOk || dowOk
          else domOk && dowOk
   in minOk && hourOk && monOk && dayOk

data OverlapPolicy
  = SkipIfRunning
  | AllowOverlap
  deriving stock (Eq, Ord, Show)

data ScheduleExecutionMode
  = ScheduleDistributedPostgres
  | ScheduleLocalDevOnly
  deriving stock (Eq, Ord, Show)

data ScheduleError
  = ScheduleSqliteDistributedUnsupported !Text
  | ScheduleLocalForbiddenInProduction !Text
  | ScheduleMissingDbPool
  | ScheduleInvalidTaskName !Text
  | ScheduleDuplicateTask !Text
  deriving stock (Eq, Show)

instance Exception ScheduleError

data ScheduledTaskContext = ScheduledTaskContext
  { schedTaskName :: !Text
  , schedScheduledFor :: !UTCTime
  , schedCorrelationId :: !Text
  , schedWorkerNode :: !Text
  , schedLeaseExpiresAt :: !UTCTime
  }
  deriving stock (Eq, Show)

data ScheduledTask = ScheduledTask
  { taskName :: !Text
  , taskDescription :: !Text
  , taskCron :: !CronExpr
  , taskOverlapPolicy :: !OverlapPolicy
  , taskLeaseSeconds :: !NominalDiffTime
  , taskAction :: ScheduledTaskContext -> AppM ()
  }

newtype ScheduleRegistry = ScheduleRegistry {unScheduleRegistry :: [ScheduledTask]}

emptyScheduleRegistry :: ScheduleRegistry
emptyScheduleRegistry = ScheduleRegistry []

registerScheduledTask :: ScheduledTask -> ScheduleRegistry -> Either ScheduleError ScheduleRegistry
registerScheduledTask task (ScheduleRegistry existing)
  | T.null trimmed || T.length task.taskName > 160 || T.any isBadChar task.taskName =
      Left (ScheduleInvalidTaskName ("Invalid scheduled task name: " <> task.taskName))
  | any (\t -> t.taskName == task.taskName) existing =
      Left (ScheduleDuplicateTask task.taskName)
  | otherwise =
      Right (ScheduleRegistry (existing <> [task]))
  where
    trimmed = T.strip task.taskName
    isBadChar c = isSpace c || let code = ord c in code < 0x20 || code == 0x7f

listScheduledTasks :: ScheduleRegistry -> [ScheduledTask]
listScheduledTasks reg = reg.unScheduleRegistry

data ScheduleRunStatus
  = RunSucceeded
  | RunStarted
  | RunFailed !Text
  | RunSkippedOverlap
  | RunSkippedAlreadyRan
  | RunTimedOut
  deriving stock (Eq, Show)

{- | Whether a scheduler outcome represents work that finished during the tick.
Background allow-overlap tasks return 'RunStarted' after admission; their final
outcome is written by the async worker and must not count as a completed tick.
-}
scheduleRunStatusCountsAsCompleted :: ScheduleRunStatus -> Bool
scheduleRunStatusCountsAsCompleted status =
  case status of
    RunSucceeded -> True
    RunStarted -> False
    RunFailed _ -> True
    RunTimedOut -> True
    RunSkippedOverlap -> False
    RunSkippedAlreadyRan -> False

data ScheduleRunOutcome = ScheduleRunOutcome
  { outcomeTaskName :: !Text
  , outcomeScheduledFor :: !UTCTime
  , outcomeCorrelationId :: !Text
  , outcomeStatus :: !ScheduleRunStatus
  , outcomeDurationMs :: !Int64
  }
  deriving stock (Eq, Show)

data ScheduleTickSummary = ScheduleTickSummary
  { tickEvaluatedAt :: !UTCTime
  , tickMode :: !ScheduleExecutionMode
  , tickAcquiredLeadership :: !Bool
  , tickOutcomes :: ![ScheduleRunOutcome]
  }
  deriving stock (Eq, Show)

data SchedulerLoopSummary = SchedulerLoopSummary
  { loopMode :: !ScheduleExecutionMode
  , loopTicksCompleted :: !Int
  , loopTasksExecuted :: !Int
  , loopDrainedCleanly :: !Bool
  }
  deriving stock (Eq, Show)

sqliteSchedulerGuardMsg :: Text
sqliteSchedulerGuardMsg =
  "Distributed scheduler operations require PostgreSQL 16 advisory locks (1819436653/1819436654); SQLite only supports single-node `schedule:run --local` in Development or Test."

mkScheduleCorrelationId :: IO Text
mkScheduleCorrelationId = do
  bytes <- getRandomBytes 12 :: IO ByteString
  pure ("sched_" <> T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 bytes)))

mkSchedulerWorkerNode :: IO Text
mkSchedulerWorkerNode = do
  sys <- getSystemID
  pid <- getProcessID
  let hostTxt =
        let raw = T.strip (T.pack sys.nodeName)
         in if T.null raw then "scheduler" else raw
  pure (hostTxt <> ":" <> T.pack (show pid))

requirePgPool :: AppEnv -> IO (Pool SqlBackend)
requirePgPool env =
  case env.config.dbDialect of
    DbSqlite -> throwIO (ScheduleSqliteDistributedUnsupported sqliteSchedulerGuardMsg)
    DbPostgres ->
      case env.dbPool of
        Nothing -> throwIO ScheduleMissingDbPool
        Just pool -> pure pool

tryPgAdvisoryLock :: PG.Connection -> Int32 -> Either Int32 Text -> IO Bool
tryPgAdvisoryLock conn classId objKey = do
  rows <-
    case objKey of
      Left objId ->
        PG.query
          conn
          "SELECT pg_try_advisory_lock(?::int4, ?::int4)"
          (classId, objId) ::
          IO [Only Bool]
      Right keyTxt ->
        PG.query
          conn
          "SELECT pg_try_advisory_lock(?::int4, hashtext(?::text))"
          (classId, keyTxt) ::
          IO [Only Bool]
  pure $
    case rows of
      [Only True] -> True
      _ -> False

unlockPgAdvisoryLock :: PG.Connection -> Int32 -> Either Int32 Text -> IO Bool
unlockPgAdvisoryLock conn classId objKey = do
  rows <-
    case objKey of
      Left objId ->
        PG.query
          conn
          "SELECT pg_advisory_unlock(?::int4, ?::int4)"
          (classId, objId) ::
          IO [Only Bool]
      Right keyTxt ->
        PG.query
          conn
          "SELECT pg_advisory_unlock(?::int4, hashtext(?::text))"
          (classId, keyTxt) ::
          IO [Only Bool]
  pure $
    case rows of
      [Only True] -> True
      _ -> False

{- | Acquires and unlocks a session-level advisory lock on an already-checked-out
PostgreSQL connection so nested locks do not check out a second pool connection.
Marks @poisonedRef@ if unlocking fails so the outer 'withPgAdvisoryLock' destroys
the connection via 'destroyResource' instead of returning a locked session to the pool.
-}
withPgAdvisoryLockOnConn ::
  PG.Connection ->
  IORef Bool ->
  Int32 ->
  Either Int32 Text ->
  IO a ->
  IO a ->
  IO a
withPgAdvisoryLockOnConn conn poisonedRef classId objKey onContended onAcquired =
  mask $ \restore -> do
    lockRes <- try @SomeException (tryPgAdvisoryLock conn classId objKey)
    case lockRes of
      Left ex -> do
        uninterruptibleMask_ (writeIORef poisonedRef True)
        throwIO ex
      Right False -> restore onContended
      Right True -> do
        actionRes <- try @SomeException (restore onAcquired)
        unlockRes <- uninterruptibleMask_ (try @SomeException (unlockPgAdvisoryLock conn classId objKey))
        case unlockRes of
          Right True -> pure ()
          _ -> uninterruptibleMask_ (writeIORef poisonedRef True)
        either throwIO pure actionRes

{- | Checks out a dedicated PostgreSQL connection to hold a session-level two-key
advisory lock for the duration of an action. If unlocking fails or throws, or if
a nested lock marks @poisonedRef@, the connection is destroyed via
'destroyResource' so a locked session never returns to the pool.
-}
withPgAdvisoryLock ::
  Pool SqlBackend ->
  Int32 ->
  Either Int32 Text ->
  IO a ->
  (PG.Connection -> IORef Bool -> IO a) ->
  IO a
withPgAdvisoryLock pool classId objKey onContended onAcquired =
  mask $ \restore -> do
    (backend, localPool) <- takeResource pool
    poisonedRef <- newIORef False
    handleRes <- try @SomeException (resolveTxBackendHandle backend)
    case handleRes of
      Left ex -> do
        uninterruptibleMask_ (destroyResource pool localPool backend)
        throwIO ex
      Right TxSqlite -> do
        uninterruptibleMask_ (putResource localPool backend)
        throwIO (ScheduleSqliteDistributedUnsupported sqliteSchedulerGuardMsg)
      Right (TxPostgres conn) -> do
        lockRes <- try @SomeException (tryPgAdvisoryLock conn classId objKey)
        case lockRes of
          Left ex -> do
            uninterruptibleMask_ (destroyResource pool localPool backend)
            throwIO ex
          Right False -> do
            uninterruptibleMask_ (putResource localPool backend)
            restore onContended
          Right True -> do
            actionRes <- try @SomeException (restore (onAcquired conn poisonedRef))
            unlockRes <- uninterruptibleMask_ (try @SomeException (unlockPgAdvisoryLock conn classId objKey))
            poisoned <- uninterruptibleMask_ (readIORef poisonedRef)
            uninterruptibleMask_ $
              case unlockRes of
                Right True | not poisoned -> putResource localPool backend
                _ -> destroyResource pool localPool backend
            either throwIO pure actionRes

{- | Sweeps abandoned @running@ or @running_concurrent@ rows whose lease expired,
marking them @timed_out@ so @idx_scheduled_task_run_active@ is released for
automatic takeover.
-}
expireStaleTaskLeasesPg :: AppEnv -> UTCTime -> IO Int64
expireStaleTaskLeasesPg env now = do
  pool <- requirePgPool env
  withResource pool $ \backend -> do
    handle <- resolveTxBackendHandle backend
    case handle of
      TxSqlite -> throwIO (ScheduleSqliteDistributedUnsupported sqliteSchedulerGuardMsg)
      TxPostgres conn -> expireStaleTaskLeasesOnConn env conn now

expireStaleTaskLeasesOnConn :: AppEnv -> PG.Connection -> UTCTime -> IO Int64
expireStaleTaskLeasesOnConn env conn now = do
  expiredRows <-
    PG.query
      conn
      "UPDATE scheduled_task_run \
      \   SET status = 'timed_out', \
      \       finished_at = ?, \
      \       duration_ms = GREATEST(0, FLOOR(EXTRACT(EPOCH FROM (?::timestamptz - started_at)) * 1000))::bigint, \
      \       error_message = COALESCE(error_message, 'Scheduler lease expired; marked timed_out for takeover') \
      \ WHERE status IN ('running', 'running_concurrent') \
      \   AND lease_expires_at <= ? \
      \RETURNING id, task_name, scheduled_for, worker_node, correlation_id"
      (now, now, now) ::
      IO [(Int64, Text, UTCTime, Text, Text)]
  forM_ expiredRows $ \(runId, tName, schedFor, wNode, corrId) ->
    logWithClock
      env.clock
      env.logger
      LogWarn
      (Just corrId)
      "scheduler.lease_expired"
      ( Map.fromList
          [ ("correlationId", toJSON corrId)
          , ("runId", toJSON runId)
          , ("scheduledFor", toJSON schedFor)
          , ("taskName", toJSON tName)
          , ("workerNode", toJSON wNode)
          ]
      )
  pure (fromIntegral (length expiredRows))

runDueTasksOnce :: AppEnv -> ScheduleExecutionMode -> ScheduleRegistry -> IO ScheduleTickSummary
runDueTasksOnce env mode reg = runDueTasksOnceInternal env mode reg Nothing

runDueTasksOnceInternal ::
  AppEnv ->
  ScheduleExecutionMode ->
  ScheduleRegistry ->
  Maybe (TVar [Async ()]) ->
  IO ScheduleTickSummary
runDueTasksOnceInternal env mode reg mBgAllowOverlapVar =
  case mode of
    ScheduleLocalDevOnly -> do
      when (env.config.appEnv == Production) $
        throwIO
          ( ScheduleLocalForbiddenInProduction
              "schedule:run --local is forbidden in Production; use distributed PostgreSQL 16 scheduling"
          )
      now <- env.clock.nowUtc
      workerNode <- mkSchedulerWorkerNode
      let scheduledFor = floorToMinute now
          dueTasks = filter (\t -> isDueAt t.taskCron scheduledFor) (listScheduledTasks reg)
      outcomes <- traverse (runTaskLocal env workerNode scheduledFor) dueTasks
      pure
        ScheduleTickSummary
          { tickEvaluatedAt = now
          , tickMode = ScheduleLocalDevOnly
          , tickAcquiredLeadership = True
          , tickOutcomes = outcomes
          }
    ScheduleDistributedPostgres -> do
      pool <- requirePgPool env
      now <- env.clock.nowUtc
      workerNode <- mkSchedulerWorkerNode
      let scheduledFor = floorToMinute now
          indexedDueTasks =
            zip [0 :: Int ..] (filter (\t -> isDueAt t.taskCron scheduledFor) (listScheduledTasks reg))
          skipTasks = [(i, t) | (i, t) <- indexedDueTasks, t.taskOverlapPolicy == SkipIfRunning]
          allowTasks = [(i, t) | (i, t) <- indexedDueTasks, t.taskOverlapPolicy == AllowOverlap]
      leadershipRes <-
        withPgAdvisoryLock
          pool
          schedulerLeadershipLockClassId
          (Left schedulerLeadershipLockObjId)
          (pure Nothing)
          ( \leaderConn poisonedRef -> do
              void (expireStaleTaskLeasesOnConn env leaderConn now)
              skipOutcomes <-
                traverse
                  ( \(idx, task) -> do
                      out <- runSkipTaskOnLeaderConn env leaderConn poisonedRef workerNode scheduledFor task
                      pure (idx, out)
                  )
                  skipTasks
              pure (Just skipOutcomes)
          )
      case leadershipRes of
        Nothing ->
          pure
            ScheduleTickSummary
              { tickEvaluatedAt = now
              , tickMode = ScheduleDistributedPostgres
              , tickAcquiredLeadership = False
              , tickOutcomes = []
              }
        Just skipOutcomes -> do
          -- Execute AllowOverlap tasks after releasing schedulerLeadershipLockClassId
          -- so long-running concurrent tasks do not block subsequent minute ticks.
          allowOutcomes <-
            case mBgAllowOverlapVar of
              Nothing ->
                traverse
                  ( \(idx, task) -> do
                      out <- runAllowOverlapTaskPg env pool workerNode scheduledFor task
                      pure (idx, out)
                  )
                  allowTasks
              Just bgVar ->
                traverse
                  ( \(idx, task) -> do
                      out <- spawnAllowOverlapTaskPg env pool bgVar workerNode scheduledFor task
                      pure (idx, out)
                  )
                  allowTasks
          let orderedOutcomes = map snd (sortOn fst (skipOutcomes <> allowOutcomes))
          pure
            ScheduleTickSummary
              { tickEvaluatedAt = now
              , tickMode = ScheduleDistributedPostgres
              , tickAcquiredLeadership = True
              , tickOutcomes = orderedOutcomes
              }

runTaskLocal ::
  AppEnv -> Text -> UTCTime -> ScheduledTask -> IO ScheduleRunOutcome
runTaskLocal env workerNode scheduledFor task = do
  corrId <- mkScheduleCorrelationId
  startedAt <- env.clock.nowUtc
  let leaseSecs = max 1 task.taskLeaseSeconds
      ctx =
        ScheduledTaskContext
          { schedTaskName = task.taskName
          , schedScheduledFor = scheduledFor
          , schedCorrelationId = corrId
          , schedWorkerNode = workerNode
          , schedLeaseExpiresAt = addUTCTime leaseSecs startedAt
          }
  (status, durationMs) <- executeTaskAction env task ctx leaseSecs
  pure
    ScheduleRunOutcome
      { outcomeTaskName = task.taskName
      , outcomeScheduledFor = scheduledFor
      , outcomeCorrelationId = corrId
      , outcomeStatus = status
      , outcomeDurationMs = durationMs
      }

runSkipTaskOnLeaderConn ::
  AppEnv ->
  PG.Connection ->
  IORef Bool ->
  Text ->
  UTCTime ->
  ScheduledTask ->
  IO ScheduleRunOutcome
runSkipTaskOnLeaderConn env leaderConn poisonedRef workerNode scheduledFor task = do
  corrId <- mkScheduleCorrelationId
  let leaseSecs = max 1 task.taskLeaseSeconds
  withPgAdvisoryLockOnConn
    leaderConn
    poisonedRef
    schedulerOverlapLockClassId
    (Right task.taskName)
    ( do
        startedAt <- env.clock.nowUtc
        let skippedCtx =
              ScheduledTaskContext
                { schedTaskName = task.taskName
                , schedScheduledFor = scheduledFor
                , schedCorrelationId = corrId
                , schedWorkerNode = workerNode
                , schedLeaseExpiresAt = addUTCTime leaseSecs startedAt
                }
        logTaskEvent env Nothing LogInfo skippedCtx "scheduler.task.skipped_overlap" Map.empty
        pure
          ScheduleRunOutcome
            { outcomeTaskName = task.taskName
            , outcomeScheduledFor = scheduledFor
            , outcomeCorrelationId = corrId
            , outcomeStatus = RunSkippedOverlap
            , outcomeDurationMs = 0
            }
    )
    (claimAndExecutePg env leaderConn workerNode scheduledFor corrId task "running" True leaseSecs)

runAllowOverlapTaskPg ::
  AppEnv -> Pool SqlBackend -> Text -> UTCTime -> ScheduledTask -> IO ScheduleRunOutcome
runAllowOverlapTaskPg env pool workerNode scheduledFor task = do
  corrId <- mkScheduleCorrelationId
  let leaseSecs = max 1 task.taskLeaseSeconds
  claimed <- claimAllowOverlapRowPg env pool workerNode scheduledFor corrId task leaseSecs
  case claimed of
    Left skippedOutcome -> pure skippedOutcome
    Right (runId, ctx) -> finishAllowOverlapTaskPg env pool runId task ctx leaseSecs

spawnAllowOverlapTaskPg ::
  AppEnv ->
  Pool SqlBackend ->
  TVar [Async ()] ->
  Text ->
  UTCTime ->
  ScheduledTask ->
  IO ScheduleRunOutcome
spawnAllowOverlapTaskPg env pool bgVar workerNode scheduledFor task = do
  corrId <- mkScheduleCorrelationId
  let leaseSecs = max 1 task.taskLeaseSeconds
  claimed <- claimAllowOverlapRowPg env pool workerNode scheduledFor corrId task leaseSecs
  case claimed of
    Left skippedOutcome -> pure skippedOutcome
    Right (runId, ctx) -> do
      worker <-
        async (void (finishAllowOverlapTaskPg env pool runId task ctx leaseSecs))
      atomically (modifyTVar' bgVar (worker :))
      pure
        ScheduleRunOutcome
          { outcomeTaskName = task.taskName
          , outcomeScheduledFor = scheduledFor
          , outcomeCorrelationId = corrId
          , outcomeStatus = RunStarted
          , outcomeDurationMs = 0
          }

claimAllowOverlapRowPg ::
  AppEnv ->
  Pool SqlBackend ->
  Text ->
  UTCTime ->
  Text ->
  ScheduledTask ->
  NominalDiffTime ->
  IO (Either ScheduleRunOutcome (Int64, ScheduledTaskContext))
claimAllowOverlapRowPg env pool workerNode scheduledFor corrId task leaseSecs =
  withResource pool $ \backend -> do
    handle <- resolveTxBackendHandle backend
    case handle of
      TxSqlite -> throwIO (ScheduleSqliteDistributedUnsupported sqliteSchedulerGuardMsg)
      TxPostgres conn -> do
        startedAt <- env.clock.nowUtc
        let ctx =
              ScheduledTaskContext
                { schedTaskName = task.taskName
                , schedScheduledFor = scheduledFor
                , schedCorrelationId = corrId
                , schedWorkerNode = workerNode
                , schedLeaseExpiresAt = addUTCTime leaseSecs startedAt
                }
        inserted <-
          PG.query
            conn
            "INSERT INTO scheduled_task_run \
            \(task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?) \
            \ON CONFLICT (task_name, scheduled_for) DO NOTHING \
            \RETURNING id"
            ( ctx.schedTaskName
            , ctx.schedScheduledFor
            , "running_concurrent" :: Text
            , ctx.schedWorkerNode
            , ctx.schedCorrelationId
            , startedAt
            , ctx.schedLeaseExpiresAt
            ) ::
            IO [Only Int64]
        case inserted of
          [] -> do
            logTaskEvent env Nothing LogInfo ctx "scheduler.task.skipped_already_ran" Map.empty
            pure
              ( Left
                  ScheduleRunOutcome
                    { outcomeTaskName = ctx.schedTaskName
                    , outcomeScheduledFor = ctx.schedScheduledFor
                    , outcomeCorrelationId = ctx.schedCorrelationId
                    , outcomeStatus = RunSkippedAlreadyRan
                    , outcomeDurationMs = 0
                    }
              )
          (Only runId : _) -> pure (Right (runId, ctx))

finishAllowOverlapTaskPg ::
  AppEnv ->
  Pool SqlBackend ->
  Int64 ->
  ScheduledTask ->
  ScheduledTaskContext ->
  NominalDiffTime ->
  IO ScheduleRunOutcome
finishAllowOverlapTaskPg env pool runId task ctx leaseSecs = do
  let updateWithPool status finishedAt durationMs =
        withResource pool $ \backend -> do
          handle <- resolveTxBackendHandle backend
          case handle of
            TxSqlite -> pure ()
            TxPostgres conn -> updateRunStatusPg conn runId status finishedAt durationMs
  (status, durationMs) <-
    executeTaskAction env task ctx leaseSecs
      `onAsyncFinalize` ( \ex -> do
                            finishedAt <- env.clock.nowUtc
                            void $
                              try @SomeException $
                                updateWithPool
                                  (RunFailed ("Cancelled: " <> T.pack (show ex)))
                                  finishedAt
                                  0
                        )
  finishedAt <- env.clock.nowUtc
  updateWithPool status finishedAt durationMs
  pure
    ScheduleRunOutcome
      { outcomeTaskName = ctx.schedTaskName
      , outcomeScheduledFor = ctx.schedScheduledFor
      , outcomeCorrelationId = ctx.schedCorrelationId
      , outcomeStatus = status
      , outcomeDurationMs = durationMs
      }

claimAndExecutePg ::
  AppEnv ->
  PG.Connection ->
  Text ->
  UTCTime ->
  Text ->
  ScheduledTask ->
  Text ->
  Bool ->
  NominalDiffTime ->
  IO ScheduleRunOutcome
claimAndExecutePg env conn workerNode scheduledFor corrId task initialStatus checkActiveOnConflict leaseSecs = do
  let insertSql =
        if checkActiveOnConflict
          then
            "INSERT INTO scheduled_task_run \
            \(task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?) \
            \ON CONFLICT DO NOTHING \
            \RETURNING id"
          else
            "INSERT INTO scheduled_task_run \
            \(task_name, scheduled_for, status, worker_node, correlation_id, started_at, lease_expires_at) \
            \VALUES (?, ?, ?, ?, ?, ?, ?) \
            \ON CONFLICT (task_name, scheduled_for) DO NOTHING \
            \RETURNING id"
  startedAt <- env.clock.nowUtc
  let ctx =
        ScheduledTaskContext
          { schedTaskName = task.taskName
          , schedScheduledFor = scheduledFor
          , schedCorrelationId = corrId
          , schedWorkerNode = workerNode
          , schedLeaseExpiresAt = addUTCTime leaseSecs startedAt
          }
  inserted <-
    PG.query
      conn
      insertSql
      ( ctx.schedTaskName
      , ctx.schedScheduledFor
      , initialStatus
      , ctx.schedWorkerNode
      , ctx.schedCorrelationId
      , startedAt
      , ctx.schedLeaseExpiresAt
      ) ::
      IO [Only Int64]
  case inserted of
    [] -> do
      status <-
        if checkActiveOnConflict
          then do
            activeRows <-
              PG.query
                conn
                "SELECT EXISTS (SELECT 1 FROM scheduled_task_run WHERE task_name = ? AND status = 'running')"
                (Only ctx.schedTaskName) ::
                IO [Only Bool]
            case activeRows of
              [Only True] -> pure RunSkippedOverlap
              _ -> pure RunSkippedAlreadyRan
          else pure RunSkippedAlreadyRan
      let evName =
            case status of
              RunSkippedOverlap -> "scheduler.task.skipped_overlap"
              _ -> "scheduler.task.skipped_already_ran"
      logTaskEvent env Nothing LogInfo ctx evName Map.empty
      pure
        ScheduleRunOutcome
          { outcomeTaskName = ctx.schedTaskName
          , outcomeScheduledFor = ctx.schedScheduledFor
          , outcomeCorrelationId = ctx.schedCorrelationId
          , outcomeStatus = status
          , outcomeDurationMs = 0
          }
    (Only runId : _) -> do
      (status, durationMs) <-
        executeTaskAction env task ctx leaseSecs
          `onAsyncFinalize` ( \ex -> do
                                finishedAt <- env.clock.nowUtc
                                void $
                                  try @SomeException $
                                    updateRunStatusPg
                                      conn
                                      runId
                                      (RunFailed ("Cancelled: " <> T.pack (show ex)))
                                      finishedAt
                                      0
                            )
      finishedAt <- env.clock.nowUtc
      updateRunStatusPg conn runId status finishedAt durationMs
      pure
        ScheduleRunOutcome
          { outcomeTaskName = ctx.schedTaskName
          , outcomeScheduledFor = ctx.schedScheduledFor
          , outcomeCorrelationId = ctx.schedCorrelationId
          , outcomeStatus = status
          , outcomeDurationMs = durationMs
          }

onAsyncFinalize :: IO a -> (SomeAsyncException -> IO ()) -> IO a
onAsyncFinalize action cleanup = do
  res <- try @SomeAsyncException action
  case res of
    Right val -> pure val
    Left asyncEx -> do
      uninterruptibleMask_ (cleanup asyncEx)
      throwIO asyncEx

updateRunStatusPg :: PG.Connection -> Int64 -> ScheduleRunStatus -> UTCTime -> Int64 -> IO ()
updateRunStatusPg conn runId status finishedAt durationMs =
  case status of
    RunStarted ->
      -- Admitted background work keeps its existing running_concurrent row;
      -- the async worker writes the terminal status when it finishes.
      pure ()
    RunSucceeded -> write "succeeded" Nothing
    RunFailed errMsg -> write "failed" (Just errMsg)
    RunTimedOut -> write "timed_out" (Just "Scheduled task exceeded lease deadline")
    RunSkippedOverlap -> write "skipped_overlap" Nothing
    RunSkippedAlreadyRan -> write "skipped_overlap" Nothing
  where
    write :: Text -> Maybe Text -> IO ()
    write statusTxt mErr =
      void $
        PG.execute
          conn
          "UPDATE scheduled_task_run \
          \   SET status = ?, \
          \       finished_at = ?, \
          \       duration_ms = ?, \
          \       error_message = ? \
          \ WHERE id = ?"
          (statusTxt, finishedAt, max 0 durationMs, mErr, runId)

executeTaskAction ::
  AppEnv -> ScheduledTask -> ScheduledTaskContext -> NominalDiffTime -> IO (ScheduleRunStatus, Int64)
executeTaskAction env task ctx leaseSecs = do
  let spanAttrs =
        Map.fromList
          [ ("requestId", toJSON ctx.schedCorrelationId)
          , ("scheduledFor", toJSON ctx.schedScheduledFor)
          , ("taskName", toJSON ctx.schedTaskName)
          , ("workerNode", toJSON ctx.schedWorkerNode)
          ]
  runWithSpan env.tracer SpanScheduler ("schedule." <> task.taskName) Nothing spanAttrs $ \spanCtx -> do
    logTaskEvent env (Just spanCtx) LogInfo ctx "scheduler.task.started" Map.empty
    t0 <- env.clock.monotonicNsec
    res <-
      try @SomeException
        (raceWithDeadline leaseSecs (runAppM env (task.taskAction ctx)))
    t1 <- env.clock.monotonicNsec
    let durationMs :: Int64
        durationMs =
          if t1 >= t0
            then fromIntegral ((t1 - t0) `div` 1_000_000)
            else 0
    case res of
      Right (Just ()) -> do
        logTaskEvent
          env
          (Just spanCtx)
          LogInfo
          ctx
          "scheduler.task.succeeded"
          (Map.singleton "durationMs" (toJSON durationMs))
        pure (RunSucceeded, durationMs)
      Right Nothing -> do
        logTaskEvent
          env
          (Just spanCtx)
          LogWarn
          ctx
          "scheduler.task.timed_out"
          (Map.singleton "durationMs" (toJSON durationMs))
        pure (RunTimedOut, durationMs)
      Left ex
        | isAsyncException ex -> throwIO ex
        | otherwise -> do
            let errTxt =
                  scrubSecretsText
                    (defaultSecretAuditConfig env.config)
                    (T.pack (show ex))
            logTaskEvent
              env
              (Just spanCtx)
              LogError
              ctx
              "scheduler.task.failed"
              ( Map.fromList
                  [ ("durationMs", toJSON durationMs)
                  , ("error", toJSON errTxt)
                  ]
              )
            pure (RunFailed errTxt, durationMs)

logTaskEvent ::
  AppEnv ->
  Maybe SpanContext ->
  LogLevel ->
  ScheduledTaskContext ->
  Text ->
  Map.Map Text Value ->
  IO ()
logTaskEvent env mSpanCtx level ctx eventName extraFields =
  logWithCorrelation
    env.clock
    env.logger
    level
    LogCorrelation
      { corrRequestId = Just ctx.schedCorrelationId
      , corrJobId = Nothing
      , corrTraceId = fmap (.traceId) mSpanCtx
      , corrSpanId = fmap (.spanId) mSpanCtx
      }
    eventName
    ( Map.union
        extraFields
        ( Map.fromList
            [ ("correlationId", toJSON ctx.schedCorrelationId)
            , ("scheduledFor", toJSON ctx.schedScheduledFor)
            , ("taskName", toJSON ctx.schedTaskName)
            , ("workerNode", toJSON ctx.schedWorkerNode)
            ]
        )
    )

isAsyncException :: SomeException -> Bool
isAsyncException ex =
  case fromException @SomeAsyncException ex of
    Just _ -> True
    Nothing -> False

{- | Runs the continuous PostgreSQL 16 distributed scheduler loop until
'ShutdownHandle' is signalled (e.g. via @SIGTERM@/@SIGINT@), draining any active
task cleanly and releasing advisory locks before returning.
-}
runSchedulerLoop :: AppEnv -> NominalDiffTime -> ScheduleRegistry -> IO SchedulerLoopSummary
runSchedulerLoop env tickSeconds reg = do
  _ <- requirePgPool env
  bgTasksVar <- newTVarIO ([] :: [Async ()])
  let tickMicros :: Int
      tickMicros =
        let raw :: Integer
            raw = ceiling (toRational (max 0.05 tickSeconds) * 1_000_000)
         in fromInteger (max 1 (min (toInteger (maxBound :: Int)) raw))
      pruneCompletedBg = do
        workers <- readTVarIO bgTasksVar
        stillRunning <-
          fmap concat $
            traverse
              ( \w -> do
                  st <- poll w
                  pure [w | isNothing st]
              )
              workers
        atomically $ modifyTVar' bgTasksVar (\cur -> stillRunning <> filter (`notElem` workers) cur)
      drainBgTasks :: IO Bool
      drainBgTasks = do
        workers <- readTVarIO bgTasksVar
        drainRes <-
          raceWithDeadline 30 (traverse_ (void . waitCatch) workers)
            `onException` traverse_ cancel workers
        case drainRes of
          Just () -> pure True
          Nothing -> do
            traverse_ cancel workers
            pure False
      go !ticks !executed = do
        pruneCompletedBg
        shutting <- isShuttingDown env.shutdown
        if shutting
          then pure (ticks, executed)
          else do
            tickRes <-
              try @SomeException (runDueTasksOnceInternal env ScheduleDistributedPostgres reg (Just bgTasksVar))
            (nextTicks, nextExecuted) <-
              case tickRes of
                Left ex
                  | isAsyncException ex -> throwIO ex
                  | Just (schedErr :: ScheduleError) <- fromException ex -> throwIO schedErr
                  | otherwise -> do
                      logWithClock
                        env.clock
                        env.logger
                        LogError
                        Nothing
                        "scheduler.tick_error"
                        ( Map.singleton
                            "error"
                            ( toJSON
                                ( scrubSecretsText
                                    (defaultSecretAuditConfig env.config)
                                    (T.pack (show ex))
                                )
                            )
                        )
                      pure (ticks, executed)
                Right summary ->
                  let ranNow = length (filter didExecute summary.tickOutcomes)
                   in pure (ticks + 1, executed + ranNow)
            stopped <- waitForShutdownOrDelay env.shutdown tickMicros
            if stopped
              then pure (nextTicks, nextExecuted)
              else go nextTicks nextExecuted
  (finalTicks, finalExecuted) <- go 0 0 `onException` void drainBgTasks
  drained <- drainBgTasks
  pure
    SchedulerLoopSummary
      { loopMode = ScheduleDistributedPostgres
      , loopTicksCompleted = finalTicks
      , loopTasksExecuted = finalExecuted
      , loopDrainedCleanly = drained
      }
  where
    didExecute outcome = scheduleRunStatusCountsAsCompleted outcome.outcomeStatus
