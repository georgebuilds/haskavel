module Schedule.Tasks (
  DailyDigestPayload (..),
  dailyDigestJobType,
  dailyDigestJob,
  pruneExpiredSessionsTask,
  pruneLoginAttemptsTask,
  pruneCacheAndRateLimitsTask,
  publishingDigestDispatchTask,
  starterScheduleRegistry,
) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Aeson (object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Haskavel.Auth.Throttle (LoginThrottle (..))
import Haskavel.Cache (CacheStore (..))
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Tx (runTxPool)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobDefinition (..),
  JobError (..),
  JobId (..),
  defaultEnqueueOptions,
  enqueueJobTx,
 )
import Haskavel.RateLimit (RateLimiter (..))
import Haskavel.Schedule (
  CronExpr,
  OverlapPolicy (..),
  ScheduleRegistry,
  ScheduledTask (..),
  ScheduledTaskContext (..),
  emptyScheduleRegistry,
  parseCronExpr,
  registerScheduledTask,
 )
import Haskavel.Services (LogLevel (..), logWithClock)
import Haskavel.Web.Session (SessionStore (..))

data DailyDigestPayload = DailyDigestPayload
  { ddpScheduledForIso :: !Text
  , ddpCorrelationId :: !Text
  }
  deriving stock (Eq, Show)

dailyDigestJobType :: Text
dailyDigestJobType = "publishing.daily_digest"

dailyDigestJob :: JobDefinition DailyDigestPayload
dailyDigestJob =
  JobDefinition
    { jobTypeName = dailyDigestJobType
    , jobPayloadVersion = 1
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 3
    , jobDefaultTimeout = 60
    , jobEncodePayload = \p ->
        object
          [ "correlationId" .= p.ddpCorrelationId
          , "payloadVersion" .= (1 :: Int)
          , "scheduledFor" .= p.ddpScheduledForIso
          ]
    , jobDecodePayload = \ver val ->
        if ver /= 1
          then Left (JobUnsupportedPayloadVersion dailyDigestJobType ver [1])
          else
            either (Left . JobDecodeError 1 . T.pack) Right $
              parseEither
                ( withObject "DailyDigestPayload" $ \o ->
                    DailyDigestPayload
                      <$> o .: "scheduledFor"
                      <*> o .: "correlationId"
                )
                val
    , jobHandler = \_ctx payload -> do
        env <- ask
        liftIO $
          logWithClock
            env.clock
            env.logger
            LogInfo
            (Just payload.ddpCorrelationId)
            "publishing.daily_digest.processed"
            (Map.singleton "scheduledFor" (toJSON payload.ddpScheduledForIso))
    }

mustCron :: Text -> CronExpr
mustCron raw =
  case parseCronExpr raw of
    Right expr -> expr
    Left err -> error ("Invalid starter cron expression " <> T.unpack raw <> ": " <> show err)

iso8601Utc :: UTCTime -> Text
iso8601Utc = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

pruneExpiredSessionsTask :: ScheduledTask
pruneExpiredSessionsTask =
  ScheduledTask
    { taskName = "maintenance.prune-expired-sessions"
    , taskDescription = "Prune expired and revoked rows from auth_session"
    , taskCron = mustCron "*/15 * * * *"
    , taskOverlapPolicy = SkipIfRunning
    , taskLeaseSeconds = 60
    , taskAction = \ctx -> do
        env <- ask
        pruned <- liftIO env.sessionStore.pruneExpiredSessions
        liftIO $
          logWithClock
            env.clock
            env.logger
            LogInfo
            (Just ctx.schedCorrelationId)
            "schedule.maintenance.prune_expired_sessions"
            (Map.singleton "prunedSessions" (toJSON pruned))
    }

pruneLoginAttemptsTask :: ScheduledTask
pruneLoginAttemptsTask =
  ScheduledTask
    { taskName = "maintenance.prune-login-attempts"
    , taskDescription = "Prune login_attempt records older than 7 days"
    , taskCron = mustCron "0 * * * *"
    , taskOverlapPolicy = SkipIfRunning
    , taskLeaseSeconds = 60
    , taskAction = \ctx -> do
        env <- ask
        pruned <- liftIO (env.loginThrottle.pruneOldAttempts (86400 * 7))
        liftIO $
          logWithClock
            env.clock
            env.logger
            LogInfo
            (Just ctx.schedCorrelationId)
            "schedule.maintenance.prune_login_attempts"
            (Map.singleton "prunedAttempts" (toJSON pruned))
    }

pruneCacheAndRateLimitsTask :: ScheduledTask
pruneCacheAndRateLimitsTask =
  ScheduledTask
    { taskName = "maintenance.prune-cache-and-rate-limits"
    , taskDescription = "Prune expired rows from app_cache_entry and rate_limit_bucket"
    , taskCron = mustCron "*/10 * * * *"
    , taskOverlapPolicy = SkipIfRunning
    , taskLeaseSeconds = 60
    , taskAction = \ctx -> do
        env <- ask
        prunedCache <- liftIO env.cache.cachePruneExpired
        prunedBuckets <- liftIO env.rateLimiter.pruneExpiredBuckets
        liftIO $
          logWithClock
            env.clock
            env.logger
            LogInfo
            (Just ctx.schedCorrelationId)
            "schedule.maintenance.prune_cache_and_rate_limits"
            ( Map.fromList
                [ ("prunedBuckets", toJSON prunedBuckets)
                , ("prunedCacheEntries", toJSON prunedCache)
                ]
            )
    }

publishingDigestDispatchTask :: ScheduledTask
publishingDigestDispatchTask =
  ScheduledTask
    { taskName = "publishing.digest-dispatch"
    , taskDescription =
        "Enqueue the daily publishing digest job into job_queue with correlation and idempotency"
    , taskCron = mustCron "0 9 * * *"
    , taskOverlapPolicy = SkipIfRunning
    , taskLeaseSeconds = 60
    , taskAction = \ctx -> do
        env <- ask
        let scheduledIso = iso8601Utc ctx.schedScheduledFor
            idemKey = "sched:publishing.digest-dispatch:" <> scheduledIso
            opts =
              defaultEnqueueOptions
                { enqCorrelationId = Just ctx.schedCorrelationId
                , enqIdempotencyKey = Just idemKey
                }
            payload =
              DailyDigestPayload
                { ddpScheduledForIso = scheduledIso
                , ddpCorrelationId = ctx.schedCorrelationId
                }
        case env.dbPool of
          Nothing ->
            liftIO $
              logWithClock
                env.clock
                env.logger
                LogWarn
                (Just ctx.schedCorrelationId)
                "schedule.publishing.digest_dispatch.no_pool"
                Map.empty
          Just pool -> do
            res <- liftIO (runTxPool pool (enqueueJobTx dailyDigestJob opts payload))
            case res of
              Left err ->
                liftIO (ioError (userError ("Failed to enqueue daily digest job: " <> show err)))
              Right jid ->
                liftIO $
                  logWithClock
                    env.clock
                    env.logger
                    LogInfo
                    (Just ctx.schedCorrelationId)
                    "schedule.publishing.digest_dispatch.enqueued"
                    ( Map.fromList
                        [ ("idempotencyKey", toJSON idemKey)
                        , ("jobId", toJSON jid.unJobId)
                        ]
                    )
    }

starterScheduleRegistry :: ScheduleRegistry
starterScheduleRegistry =
  case registerScheduledTask pruneExpiredSessionsTask emptyScheduleRegistry
    >>= registerScheduledTask pruneLoginAttemptsTask
    >>= registerScheduledTask pruneCacheAndRateLimitsTask
    >>= registerScheduledTask publishingDigestDispatchTask of
    Left err -> error ("Invalid starter schedule registry: " <> show err)
    Right reg -> reg
