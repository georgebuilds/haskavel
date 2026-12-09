{-# LANGUAGE ExistentialQuantification #-}

module Haskavel.Jobs.Worker (
  JobDefinition (..),
  JobRegistry,
  emptyJobRegistry,
  registerJob,
  registerMailSendJob,
  mailSendJobDefinition,
  registeredJobTypes,
  enqueueJobTx,
  WorkerOptions (..),
  workerOptionsFromConfig,
  mkWorkerId,
  WorkerRunSummary (..),
  runWorkerOnce,
  runWorkerLoop,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, mapConcurrently_, race, wait, waitCatchSTM)
import Control.Concurrent.STM (
  STM,
  TVar,
  atomically,
  modifyTVar',
  newTVarIO,
  orElse,
  readTVarIO,
  retry,
 )
import Control.Exception (
  SomeAsyncException,
  SomeException,
  fromException,
  onException,
  throwIO,
  try,
 )
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Crypto.Random (getRandomBytes)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (shiftL, (.|.))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, addUTCTime)
import Data.Word (Word32, Word64)
import Database.Persist.Sql (SqlBackend)
import Haskavel.Config (QueueConfig (..))
import Haskavel.Core.App (AppEnv (..), AppM, runAppM)
import Haskavel.Core.Lifecycle (
  isShuttingDown,
  newBoundedRunner,
  raceWithDeadline,
  waitForShutdown,
  waitForShutdownOrDelay,
  withBoundedPermit,
 )
import Haskavel.Data.Tx (TxInfrastructureError (..), TxM)
import Haskavel.Jobs.Store (
  ClaimedJob (..),
  ReclaimSummary (..),
  claimNextJobPg,
  completeJobAttemptPg,
  enqueueRawJobTx,
  markJobFailedAttemptPg,
  reclaimExpiredLeasesPg,
  renewJobLeaseAttemptPg,
  scheduleJobRetryAttemptPg,
 )
import Haskavel.Jobs.Types (
  BackoffPolicy (..),
  EnqueueOptions,
  JobContext (..),
  JobError (..),
  JobFailureRecord (..),
  JobId (..),
  computeBackoffDelay,
  isRetryableJobError,
 )
import Haskavel.Mail (
  MailSendJobV1 (..),
  decodeMailSendJob,
  mailJobTypeName,
  mailPayloadVersionV1,
  mailQueueName,
 )
import Haskavel.Observability (
  SpanContext (..),
  SpanKind (SpanWorker),
  parseTraceparent,
  runWithSpan,
  scrubSecretsText,
 )
import Haskavel.Services (
  Clock (..),
  LogCorrelation (..),
  LogLevel (..),
  MailMessage (..),
  Mailer (..),
  logWithClock,
  logWithCorrelation,
 )
import Haskavel.Web.Security (defaultSecretAuditConfig)
import System.Posix.Process (getProcessID)
import System.Posix.Unistd (SystemID (..), getSystemID)

data JobDefinition a = JobDefinition
  { jobTypeName :: !Text
  , jobPayloadVersion :: !Int
  , jobDefaultQueue :: !Text
  , jobDefaultMaxAttempts :: !Int
  , jobDefaultTimeout :: !NominalDiffTime
  , jobEncodePayload :: !(a -> Value)
  , jobDecodePayload :: !(Int -> Value -> Either JobError a)
  , jobHandler :: !(JobContext -> a -> AppM ())
  }

data RegisteredJob = forall a. RegisteredJob !(JobDefinition a)

newtype JobRegistry = JobRegistry (Map Text RegisteredJob)

emptyJobRegistry :: JobRegistry
emptyJobRegistry = JobRegistry Map.empty

registerJob :: JobDefinition a -> JobRegistry -> Either JobError JobRegistry
registerJob def (JobRegistry reg)
  | T.null (T.strip def.jobTypeName) =
      Left (JobInvalidOption "JobDefinition jobTypeName must not be blank")
  | def.jobPayloadVersion < 1 =
      Left (JobInvalidOption "JobDefinition jobPayloadVersion must be >= 1")
  | def.jobDefaultMaxAttempts < 1 =
      Left (JobInvalidOption "JobDefinition jobDefaultMaxAttempts must be >= 1")
  | def.jobDefaultTimeout < 1 =
      Left (JobInvalidOption "JobDefinition jobDefaultTimeout must be >= 1 second")
  | Map.member def.jobTypeName reg =
      Left (JobInvalidOption ("Duplicate job type registered: " <> def.jobTypeName))
  | otherwise =
      Right (JobRegistry (Map.insert def.jobTypeName (RegisteredJob def) reg))

mailSendJobDefinition :: JobDefinition MailMessage
mailSendJobDefinition =
  JobDefinition
    { jobTypeName = mailJobTypeName
    , jobPayloadVersion = mailPayloadVersionV1
    , jobDefaultQueue = mailQueueName
    , jobDefaultMaxAttempts = 5
    , jobDefaultTimeout = 30
    , jobEncodePayload = \msg ->
        toJSON
          MailSendJobV1
            { jobType = mailJobTypeName
            , payloadVersion = mailPayloadVersionV1
            , idempotencyKey = msg.mailIdempotencyKey
            , mailTo = msg.mailTo
            , mailFrom = msg.mailFrom
            , mailSubject = msg.mailSubject
            , mailHtmlBodyUtf8 = TE.decodeUtf8Lenient (LBS.toStrict msg.mailHtmlBody)
            , mailTextBody = msg.mailTextBody
            }
    , jobDecodePayload = \ver val ->
        if ver /= mailPayloadVersionV1
          then Left (JobUnsupportedPayloadVersion mailJobTypeName ver [mailPayloadVersionV1])
          else case decodeMailSendJob val of
            Left mailErr -> Left (JobDecodeError ver (T.pack (show mailErr)))
            Right msg -> Right msg
    , jobHandler = \_ctx msg -> do
        mailer <- asks (.mailer)
        liftIO (mailer.sendMail msg)
    }

registerMailSendJob :: JobRegistry -> Either JobError JobRegistry
registerMailSendJob = registerJob mailSendJobDefinition

registeredJobTypes :: JobRegistry -> [Text]
registeredJobTypes (JobRegistry reg) = Map.keys reg

enqueueJobTx :: JobDefinition a -> EnqueueOptions -> a -> TxM (Either JobError JobId)
enqueueJobTx def opts payload =
  enqueueRawJobTx
    def.jobDefaultQueue
    def.jobTypeName
    def.jobPayloadVersion
    (def.jobEncodePayload payload)
    opts
    def.jobDefaultMaxAttempts
    (max 1 (ceiling def.jobDefaultTimeout))

data WorkerOptions = WorkerOptions
  { woQueues :: ![Text]
  , woConcurrency :: !Int
  , woPollIntervalMs :: !Int
  , woLeaseSeconds :: !NominalDiffTime
  , woHeartbeatSeconds :: !NominalDiffTime
  , woDrainTimeout :: !NominalDiffTime
  , woBackoffPolicy :: !BackoffPolicy
  , woWorkerId :: !Text
  -- ^ @\<hostname\>:\<pid\>:\<8-hex\>@
  }
  deriving stock (Eq, Show)

mkWorkerId :: IO Text
mkWorkerId = do
  sys <- getSystemID
  pid <- getProcessID
  randBytes <- getRandomBytes 4 :: IO ByteString
  let hostTxt =
        let raw = T.strip (T.pack sys.nodeName)
         in if T.null raw then "worker" else raw
      hex8 = T.map toLower (TE.decodeUtf8Lenient (convertToBase Base16 randBytes))
  pure (hostTxt <> ":" <> T.pack (show pid) <> ":" <> hex8)

workerOptionsFromConfig :: QueueConfig -> IO WorkerOptions
workerOptionsFromConfig cfg = do
  wid <- mkWorkerId
  pure
    WorkerOptions
      { woQueues = cfg.queueNames
      , woConcurrency = cfg.queueWorkerConcurrency
      , woPollIntervalMs = cfg.queuePollIntervalMs
      , woLeaseSeconds = cfg.queueLeaseSeconds
      , woHeartbeatSeconds = cfg.queueHeartbeatSeconds
      , woDrainTimeout = cfg.queueDrainTimeoutSeconds
      , woBackoffPolicy =
          BackoffPolicy
            { backoffBaseSeconds = cfg.queueBackoffBaseSeconds
            , backoffMaxSeconds = cfg.queueBackoffMaxSeconds
            , backoffJitterRatio = 0.25
            }
      , woWorkerId = wid
      }

data WorkerRunSummary = WorkerRunSummary
  { wrsWorkerId :: !Text
  , wrsQueues :: ![Text]
  , wrsProcessed :: !Int
  , wrsSucceeded :: !Int
  , wrsRetried :: !Int
  , wrsFailed :: !Int
  , wrsReclaimedExpired :: !Int
  , wrsDrainedCleanly :: !Bool
  }
  deriving stock (Eq, Show)

instance ToJSON WorkerRunSummary where
  toJSON s =
    object
      [ "drainedCleanly" .= s.wrsDrainedCleanly
      , "failed" .= s.wrsFailed
      , "processed" .= s.wrsProcessed
      , "queues" .= s.wrsQueues
      , "reclaimedExpired" .= s.wrsReclaimedExpired
      , "retried" .= s.wrsRetried
      , "succeeded" .= s.wrsSucceeded
      , "workerId" .= s.wrsWorkerId
      ]

data WorkerStats = WorkerStats
  { wsProcessed :: !Int
  , wsSucceeded :: !Int
  , wsRetried :: !Int
  , wsFailed :: !Int
  , wsReclaimedExpired :: !Int
  }

data JobExecOutcome
  = OutcomeSucceeded
  | OutcomeRetried
  | OutcomeFailed
  | OutcomeLeaseLost

recordOutcome :: TVar WorkerStats -> JobExecOutcome -> IO ()
recordOutcome statsVar outcome =
  atomically $ modifyTVar' statsVar $ \st ->
    case outcome of
      OutcomeSucceeded ->
        st
          { wsProcessed = st.wsProcessed + 1
          , wsSucceeded = st.wsSucceeded + 1
          }
      OutcomeRetried ->
        st
          { wsProcessed = st.wsProcessed + 1
          , wsRetried = st.wsRetried + 1
          }
      OutcomeFailed ->
        st
          { wsProcessed = st.wsProcessed + 1
          , wsFailed = st.wsFailed + 1
          }
      OutcomeLeaseLost ->
        st {wsProcessed = st.wsProcessed + 1}

addReclaimedCount :: TVar WorkerStats -> Int -> IO ()
addReclaimedCount statsVar count
  | count <= 0 = pure ()
  | otherwise =
      atomically $ modifyTVar' statsVar $ \st ->
        st {wsReclaimedExpired = st.wsReclaimedExpired + count}

toSummary :: WorkerOptions -> Bool -> WorkerStats -> WorkerRunSummary
toSummary opts drained st =
  WorkerRunSummary
    { wrsWorkerId = opts.woWorkerId
    , wrsQueues = opts.woQueues
    , wrsProcessed = st.wsProcessed
    , wrsSucceeded = st.wsSucceeded
    , wrsRetried = st.wsRetried
    , wrsFailed = st.wsFailed
    , wrsReclaimedExpired = st.wsReclaimedExpired
    , wrsDrainedCleanly = drained
    }

requireDbPool :: AppEnv -> IO (Pool SqlBackend)
requireDbPool env =
  case env.dbPool of
    Nothing -> throwIO MissingDatabasePool
    Just pool -> pure pool

validateWorkerOptions :: WorkerOptions -> IO ()
validateWorkerOptions opts
  | null opts.woQueues =
      throwIO (JobInvalidOption "WorkerOptions woQueues must not be empty")
  | opts.woConcurrency < 1 =
      throwIO (JobInvalidOption "WorkerOptions woConcurrency must be >= 1")
  | opts.woLeaseSeconds <= 0 =
      throwIO (JobInvalidOption "WorkerOptions woLeaseSeconds must be > 0")
  | opts.woHeartbeatSeconds <= 0 || opts.woHeartbeatSeconds >= opts.woLeaseSeconds =
      throwIO (JobInvalidOption "WorkerOptions woHeartbeatSeconds must be in (0, woLeaseSeconds)")
  | opts.woDrainTimeout <= 0 =
      throwIO (JobInvalidOption "WorkerOptions woDrainTimeout must be > 0")
  | otherwise = pure ()

runWorkerOnce :: AppEnv -> JobRegistry -> WorkerOptions -> IO WorkerRunSummary
runWorkerOnce env reg opts = do
  validateWorkerOptions opts
  pool <- requireDbPool env
  reclaimed0 <- reclaimExpiredLeasesPg pool opts.woQueues
  statsVar <-
    newTVarIO
      WorkerStats
        { wsProcessed = 0
        , wsSucceeded = 0
        , wsRetried = 0
        , wsFailed = 0
        , wsReclaimedExpired = reclaimed0.rsQuarantinedExpiredCount
        }
  runner <- newBoundedRunner opts.woConcurrency
  let slotLoop :: Int -> IO ()
      slotLoop _ = do
        shutting <- isShuttingDown env.shutdown
        unless shutting $ do
          mClaimed <- claimNextJobPg pool opts.woQueues opts.woWorkerId opts.woLeaseSeconds
          case mClaimed of
            Nothing -> pure ()
            Just claimed -> do
              outcome <- withBoundedPermit runner (executeClaimedJob env pool reg opts claimed)
              recordOutcome statsVar outcome
              slotLoop 0
  mapConcurrently_ slotLoop [1 .. opts.woConcurrency]
  reclaimedFinal <- reclaimExpiredLeasesPg pool opts.woQueues
  addReclaimedCount statsVar reclaimedFinal.rsQuarantinedExpiredCount
  finalStats <- readTVarIO statsVar
  pure (toSummary opts True finalStats)

runWorkerLoop :: AppEnv -> JobRegistry -> WorkerOptions -> IO WorkerRunSummary
runWorkerLoop env reg opts = do
  validateWorkerOptions opts
  pool <- requireDbPool env
  reclaimed0 <- reclaimExpiredLeasesPg pool opts.woQueues
  statsVar <-
    newTVarIO
      WorkerStats
        { wsProcessed = 0
        , wsSucceeded = 0
        , wsRetried = 0
        , wsFailed = 0
        , wsReclaimedExpired = reclaimed0.rsQuarantinedExpiredCount
        }
  runner <- newBoundedRunner opts.woConcurrency
  initReclaimNsec <- env.clock.monotonicNsec
  lastReclaimNsecRef <- newIORef initReclaimNsec
  let pollMicros = max 50 opts.woPollIntervalMs * 1000
      reclaimIntervalNsec :: Word64
      reclaimIntervalNsec =
        let secs = max 1.0 (min 5.0 (realToFrac opts.woHeartbeatSeconds :: Double))
         in floor (secs * 1_000_000_000)
      slotLoop :: Int -> IO ()
      slotLoop slotIdx = do
        shutting <- isShuttingDown env.shutdown
        unless shutting $ do
          stepRes <-
            try @SomeException $ do
              nowNsec <- env.clock.monotonicNsec
              shouldReclaim <-
                atomicModifyIORef' lastReclaimNsecRef $ \lastNsec ->
                  if nowNsec >= lastNsec && nowNsec - lastNsec >= reclaimIntervalNsec
                    then (nowNsec, True)
                    else (lastNsec, False)
              when shouldReclaim $ do
                reclaimed <- reclaimExpiredLeasesPg pool opts.woQueues
                addReclaimedCount statsVar reclaimed.rsQuarantinedExpiredCount
              mClaimed <- claimNextJobPg pool opts.woQueues opts.woWorkerId opts.woLeaseSeconds
              case mClaimed of
                Just claimed -> do
                  outcome <- withBoundedPermit runner (executeClaimedJob env pool reg opts claimed)
                  recordOutcome statsVar outcome
                  pure True
                Nothing -> pure False
          case stepRes of
            Left ex
              | isAsyncException ex -> throwIO ex
              | Just (txErr :: TxInfrastructureError) <- fromException ex -> throwIO txErr
              | otherwise -> do
                  logWithClock
                    env.clock
                    env.logger
                    LogError
                    Nothing
                    "worker.poll_error"
                    ( Map.fromList
                        [
                          ( "error"
                          , toJSON
                              ( scrubSecretsText
                                  (defaultSecretAuditConfig env.config)
                                  (T.pack (show ex))
                              )
                          )
                        , ("workerId", toJSON opts.woWorkerId)
                        ]
                    )
                  stopped <- waitForShutdownOrDelay env.shutdown pollMicros
                  unless stopped (slotLoop slotIdx)
            Right True -> slotLoop slotIdx
            Right False -> do
              stopped <- waitForShutdownOrDelay env.shutdown pollMicros
              unless stopped (slotLoop slotIdx)
  slotAsyncs <- traverse (async . slotLoop) [0 .. opts.woConcurrency - 1]
  let waitAnySlotFailure :: STM SomeException
      waitAnySlotFailure =
        foldr
          ( \a acc ->
              ( do
                  res <- waitCatchSTM a
                  case res of
                    Left ex -> pure ex
                    Right () -> retry
              )
                `orElse` acc
          )
          retry
          slotAsyncs
  waitRes <-
    race (waitForShutdown env.shutdown) (atomically waitAnySlotFailure)
      `onException` traverse_ cancel slotAsyncs
  case waitRes of
    Right fatalEx -> do
      traverse_ cancel slotAsyncs
      throwIO fatalEx
    Left () -> do
      drainOutcome <-
        raceWithDeadline opts.woDrainTimeout (traverse_ wait slotAsyncs)
          `onException` traverse_ cancel slotAsyncs
      drainedCleanly <-
        case drainOutcome of
          Just () -> pure True
          Nothing -> do
            traverse_ cancel slotAsyncs
            logWithClock
              env.clock
              env.logger
              LogWarn
              Nothing
              "worker.drain_timeout"
              ( Map.fromList
                  [ ("drainTimeoutSeconds", toJSON (realToFrac opts.woDrainTimeout :: Double))
                  , ("workerId", toJSON opts.woWorkerId)
                  ]
              )
            pure False
      finalStats <- readTVarIO statsVar
      pure (toSummary opts drainedCleanly finalStats)

extractPayloadTraceparent :: Value -> Maybe SpanContext
extractPayloadTraceparent (Object obj) =
  case KM.lookup "traceparent" obj of
    Just (String tp) -> parseTraceparent tp
    _ -> Nothing
extractPayloadTraceparent _ = Nothing

executeClaimedJob ::
  AppEnv -> Pool SqlBackend -> JobRegistry -> WorkerOptions -> ClaimedJob -> IO JobExecOutcome
executeClaimedJob env pool (JobRegistry reg) opts claimed = do
  let mParentSpan = extractPayloadTraceparent claimed.cjPayload
      spanAttrs =
        Map.fromList $
          [ ("attempt", toJSON claimed.cjAttempts)
          , ("jobId", toJSON claimed.cjId.unJobId)
          , ("jobType", toJSON claimed.cjJobType)
          , ("queue", toJSON claimed.cjQueueName)
          , ("workerId", toJSON opts.woWorkerId)
          ]
            <> [("requestId", toJSON cid) | Just cid <- [claimed.cjCorrelationId]]
  runWithSpan env.tracer SpanWorker ("job." <> claimed.cjJobType) mParentSpan spanAttrs $ \spanCtx -> do
    logJobEvent env (Just spanCtx) LogInfo claimed opts "job.claimed" Map.empty
    case Map.lookup claimed.cjJobType reg of
      Nothing ->
        handleJobFailure env (Just spanCtx) pool opts claimed (JobHandlerNotRegistered claimed.cjJobType)
      Just (RegisteredJob def) ->
        case def.jobDecodePayload claimed.cjPayloadVersion claimed.cjPayload of
          Left decodeErr ->
            handleJobFailure env (Just spanCtx) pool opts claimed decodeErr
          Right payload -> do
            now <- env.clock.nowUtc
            let effectiveTimeout :: NominalDiffTime
                effectiveTimeout = fromIntegral (max 1 claimed.cjTimeoutSeconds)
                ctx =
                  JobContext
                    { jobCtxId = claimed.cjId
                    , jobCtxQueue = claimed.cjQueueName
                    , jobCtxType = claimed.cjJobType
                    , jobCtxPayloadVersion = claimed.cjPayloadVersion
                    , jobCtxAttempt = claimed.cjAttempts
                    , jobCtxMaxAttempts = claimed.cjMaxAttempts
                    , jobCtxCorrelationId = claimed.cjCorrelationId
                    , jobCtxTraceId = Just spanCtx.traceId
                    , jobCtxDeadline = addUTCTime effectiveTimeout now
                    }
                heartbeatLoop :: IO ()
                heartbeatLoop = do
                  delayNominalDiffTime opts.woHeartbeatSeconds
                  renewRes <-
                    try @SomeException
                      (renewJobLeaseAttemptPg pool claimed.cjId opts.woWorkerId claimed.cjAttempts opts.woLeaseSeconds)
                  case renewRes of
                    Left ex
                      | isAsyncException ex -> throwIO ex
                      | otherwise -> do
                          logJobEvent
                            env
                            (Just spanCtx)
                            LogWarn
                            claimed
                            opts
                            "job.heartbeat_error"
                            (Map.singleton "error" (toJSON (T.pack (show ex))))
                          heartbeatLoop
                    Right True -> heartbeatLoop
                    Right False ->
                      logJobEvent env (Just spanCtx) LogWarn claimed opts "job.lease_lost" Map.empty

                runHandlerGuarded :: IO (Either JobError ())
                runHandlerGuarded = do
                  outcome <-
                    try @SomeException
                      (raceWithDeadline effectiveTimeout (runAppM env (def.jobHandler ctx payload)))
                  case outcome of
                    Right (Just ()) -> pure (Right ())
                    Right Nothing -> pure (Left (JobTimedOut effectiveTimeout))
                    Left ex
                      | isAsyncException ex -> throwIO ex
                      | Just (je :: JobError) <- fromException ex -> pure (Left je)
                      | otherwise -> pure (Left (JobTransientError (T.pack (show ex))))
            raceRes <- race heartbeatLoop runHandlerGuarded
            case raceRes of
              Left () -> pure OutcomeLeaseLost
              Right (Right ()) -> do
                completed <- completeJobAttemptPg pool claimed.cjId opts.woWorkerId claimed.cjAttempts
                if completed
                  then do
                    logJobEvent env (Just spanCtx) LogInfo claimed opts "job.completed" Map.empty
                    pure OutcomeSucceeded
                  else do
                    logJobEvent env (Just spanCtx) LogWarn claimed opts "job.lease_lost" Map.empty
                    pure OutcomeLeaseLost
              Right (Left jobErr) ->
                handleJobFailure env (Just spanCtx) pool opts claimed jobErr

handleJobFailure ::
  AppEnv ->
  Maybe SpanContext ->
  Pool SqlBackend ->
  WorkerOptions ->
  ClaimedJob ->
  JobError ->
  IO JobExecOutcome
handleJobFailure env mSpanCtx pool opts claimed err = do
  now <- env.clock.nowUtc
  let auditCfg = defaultSecretAuditConfig env.config
      (errKind, rawErrMsg) = describeJobError err
      errMsg = scrubSecretsText auditCfg rawErrMsg
      failureRec =
        JobFailureRecord
          { jfrKind = errKind
          , jfrMessage = errMsg
          , jfrAttempt = claimed.cjAttempts
          , jfrMaxAttempts = claimed.cjMaxAttempts
          , jfrWorkerId = opts.woWorkerId
          , jfrFailedAt = now
          }
  if isRetryableJobError err && claimed.cjAttempts < claimed.cjMaxAttempts
    then do
      u <- randomUnitDouble
      let delaySecs = computeBackoffDelay opts.woBackoffPolicy claimed.cjAttempts u
      updated <-
        scheduleJobRetryAttemptPg pool claimed.cjId opts.woWorkerId claimed.cjAttempts delaySecs failureRec
      if updated
        then do
          logJobEvent
            env
            mSpanCtx
            LogWarn
            claimed
            opts
            "job.retried"
            ( Map.fromList
                [ ("delaySeconds", toJSON (realToFrac delaySecs :: Double))
                , ("errorKind", toJSON errKind)
                , ("errorMessage", toJSON errMsg)
                ]
            )
          pure OutcomeRetried
        else do
          logJobEvent env mSpanCtx LogWarn claimed opts "job.lease_lost" Map.empty
          pure OutcomeLeaseLost
    else do
      updated <- markJobFailedAttemptPg pool claimed.cjId opts.woWorkerId claimed.cjAttempts failureRec
      if updated
        then do
          logJobEvent
            env
            mSpanCtx
            LogError
            claimed
            opts
            "job.failed"
            ( Map.fromList
                [ ("errorKind", toJSON errKind)
                , ("errorMessage", toJSON errMsg)
                ]
            )
          pure OutcomeFailed
        else do
          logJobEvent env mSpanCtx LogWarn claimed opts "job.lease_lost" Map.empty
          pure OutcomeLeaseLost

describeJobError :: JobError -> (Text, Text)
describeJobError err = case err of
  JobPermanentError msg -> ("permanent", msg)
  JobTransientError msg -> ("transient", msg)
  JobDecodeError ver msg ->
    ("decode_error", "Payload v" <> T.pack (show ver) <> " decode failed: " <> msg)
  JobUnsupportedPayloadVersion jType ver supported ->
    ( "unsupported_payload_version"
    , "Unsupported payload version "
        <> T.pack (show ver)
        <> " for "
        <> jType
        <> " (supported: "
        <> T.intercalate ", " (map (T.pack . show) supported)
        <> ")"
    )
  JobHandlerNotRegistered jType ->
    ("handler_not_registered", "No job handler registered for job type: " <> jType)
  JobTimedOut limit ->
    ("timeout", "Job exceeded timeout of " <> T.pack (show limit))
  JobLeaseLost jid msg ->
    ("lease_lost", "Lease lost for job " <> jid.unJobId <> ": " <> msg)
  JobInvalidOption msg -> ("invalid_option", msg)
  JobStoreError msg -> ("store_error", msg)

logJobEvent ::
  AppEnv ->
  Maybe SpanContext ->
  LogLevel ->
  ClaimedJob ->
  WorkerOptions ->
  Text ->
  Map Text Value ->
  IO ()
logJobEvent env mSpanCtx level claimed opts eventName extraFields =
  let auditCfg = defaultSecretAuditConfig env.config
      scrubField value =
        case value of
          String txt -> String (scrubSecretsText auditCfg txt)
          other -> other
      fields =
        Map.map
          scrubField
          ( Map.union
              extraFields
              ( Map.fromList
                  [ ("attempt", toJSON claimed.cjAttempts)
                  , ("correlationId", toJSON claimed.cjCorrelationId)
                  , ("jobId", toJSON claimed.cjId.unJobId)
                  , ("jobType", toJSON claimed.cjJobType)
                  , ("maxAttempts", toJSON claimed.cjMaxAttempts)
                  , ("payloadVersion", toJSON claimed.cjPayloadVersion)
                  , ("queue", toJSON claimed.cjQueueName)
                  , ("workerId", toJSON opts.woWorkerId)
                  ]
              )
          )
   in logWithCorrelation
        env.clock
        env.logger
        level
        LogCorrelation
          { corrRequestId = claimed.cjCorrelationId
          , corrJobId = Just claimed.cjId.unJobId
          , corrTraceId = fmap (.traceId) mSpanCtx
          , corrSpanId = fmap (.spanId) mSpanCtx
          }
        eventName
        fields

isAsyncException :: SomeException -> Bool
isAsyncException ex =
  case fromException @SomeAsyncException ex of
    Just _ -> True
    Nothing -> False

delayNominalDiffTime :: NominalDiffTime -> IO ()
delayNominalDiffTime dt =
  let totalMicros :: Integer
      totalMicros = max 1 (ceiling (toRational dt * 1_000_000))
      maxStep :: Integer
      maxStep = toInteger (maxBound :: Int)
      go remaining
        | remaining <= 0 = pure ()
        | remaining <= maxStep = threadDelay (fromInteger remaining)
        | otherwise = do
            threadDelay (maxBound :: Int)
            go (remaining - maxStep)
   in go totalMicros

randomUnitDouble :: IO Double
randomUnitDouble = do
  bytes <- getRandomBytes 4 :: IO ByteString
  let w32 :: Word32
      w32 =
        case BS.unpack bytes of
          [b0, b1, b2, b3] ->
            (fromIntegral b0 `shiftL` 24)
              .|. (fromIntegral b1 `shiftL` 16)
              .|. (fromIntegral b2 `shiftL` 8)
              .|. fromIntegral b3
          _ -> 0
  pure (fromIntegral w32 / 4294967296.0)
