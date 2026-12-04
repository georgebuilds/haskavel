module Main (main) where

import Application (mkLiveAppEnv, withAppResources)
import Application.Monad (AppM)
import Config (loadConfigFromEnv)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, tryPutMVar)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Framework.Jobs
  ( IsJob (..)
  , JobOutcome (..)
  , WorkerConfig (..)
  , defaultWorkerConfig
  , registerJob
  , runWorkerWithShutdown
  )
import Jobs.NotifyPostPublished (handleNotifyPostPublished)
import System.Environment (lookupEnv)
import System.IO (hFlush, stdout)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigINT, sigTERM)
import Text.Read (readMaybe)

-- | Lightweight sleep probe job used by scripts/qualify-queue.sh to exercise
-- OS-level SIGKILL crash takeover (Q-03b) and SIGTERM graceful drain (Q-06).
data ProbeSleepJob = ProbeSleepJob
  { probeName :: !Text
  , sleepMs   :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

instance ToJSON ProbeSleepJob where
  toJSON j = object ["probeName" .= j.probeName, "sleepMs" .= j.sleepMs]

instance FromJSON ProbeSleepJob where
  parseJSON = withObject "ProbeSleepJob" $ \o ->
    ProbeSleepJob <$> o .: "probeName" <*> o .:? "sleepMs"

instance IsJob ProbeSleepJob where
  jobTypeName _ = "probe.sleep"
  currentPayloadVersion _ = 1
  jobIdempotencyKey _ = Nothing

handleProbeSleep :: Maybe FilePath -> Maybe Int -> ProbeSleepJob -> AppM JobOutcome
handleProbeSleep mReadyFile mOverrideMs job = liftIO $ do
  case mReadyFile of
    Just path -> writeFile path (T.unpack job.probeName <> "\n")
    Nothing   -> pure ()
  let durMs = fromMaybe (fromMaybe 100 job.sleepMs) mOverrideMs
  putStrLn ("spike-worker: started probe " <> T.unpack job.probeName <> " (" <> show durMs <> " ms)")
  hFlush stdout
  threadDelay (max 1 durMs * 1000)
  putStrLn ("spike-worker: completed probe " <> T.unpack job.probeName)
  hFlush stdout
  pure JobSucceeded

loadWorkerConfig :: IO WorkerConfig
loadWorkerConfig = do
  mQueue <- lookupEnv "WORKER_QUEUE"
  mId <- lookupEnv "WORKER_ID"
  mConc <- lookupEnv "WORKER_CONCURRENCY"
  mLease <- lookupEnv "WORKER_LEASE_SECONDS"
  mHb <- lookupEnv "WORKER_HEARTBEAT_SECONDS"
  mPoll <- lookupEnv "WORKER_POLL_MS"
  mBackoff <- lookupEnv "WORKER_BACKOFF_SECONDS"
  mDrain <- lookupEnv "WORKER_DRAIN_SECONDS"
  let base = defaultWorkerConfig
  pure
    base
      { queueName = maybe base.queueName T.pack mQueue
      , workerId = maybe base.workerId T.pack mId
      , maxConcurrency = fromMaybe base.maxConcurrency (mConc >>= readMaybe)
      , leaseSeconds = fromMaybe base.leaseSeconds (mLease >>= readMaybe)
      , heartbeatSeconds = fromMaybe base.heartbeatSeconds (mHb >>= readMaybe)
      , pollIntervalMs = fromMaybe base.pollIntervalMs (mPoll >>= readMaybe)
      , baseBackoffSeconds = fromMaybe base.baseBackoffSeconds (mBackoff >>= readMaybe)
      , drainTimeoutSeconds = fromMaybe base.drainTimeoutSeconds (mDrain >>= readMaybe)
      }

main :: IO ()
main = do
  cfg <- loadConfigFromEnv
  wCfg <- loadWorkerConfig
  mReadyFile <- lookupEnv "WORKER_READY_MARKER_FILE"
  mSleepMs <- (>>= readMaybe) <$> lookupEnv "WORKER_JOB_SLEEP_MS"
  stopFlag <- newEmptyMVar
  let requestStop = void (tryPutMVar stopFlag ())
  _ <- installHandler sigTERM (CatchOnce requestStop) Nothing
  _ <- installHandler sigINT (CatchOnce requestStop) Nothing
  withAppResources cfg $ \resources -> do
    env <- mkLiveAppEnv resources
    let registry =
          registerJob handleNotifyPostPublished $
            registerJob (handleProbeSleep mReadyFile mSleepMs) mempty
    runWorkerWithShutdown env wCfg registry stopFlag
