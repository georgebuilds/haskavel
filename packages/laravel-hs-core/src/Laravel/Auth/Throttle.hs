module Laravel.Auth.Throttle (
  ThrottleConfig (..),
  defaultThrottleConfig,
  ThrottleDecision (..),
  LoginThrottle (..),
  emailIpThrottleKey,
  ipThrottleKey,
  postgresLoginThrottle,
  inMemoryLoginThrottle,
) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, stateTVar)
import Control.Monad (void)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Database.Persist.Sql (SqlBackend)
import Database.PostgreSQL.Simple qualified as PG
import Laravel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Laravel.Data.Tx (extractSimpleConn)
import Laravel.Services (Clock (..))

data ThrottleConfig = ThrottleConfig
  { maxEmailIpAttempts :: !Int
  , maxIpAttempts :: !Int
  , windowSeconds :: !NominalDiffTime
  }
  deriving stock (Eq, Show)

defaultThrottleConfig :: ThrottleConfig
defaultThrottleConfig =
  ThrottleConfig
    { maxEmailIpAttempts = 5
    , maxIpAttempts = 25
    , windowSeconds = 900
    }

data ThrottleDecision
  = ThrottleAllowed
  | ThrottleBlocked !NominalDiffTime
  deriving stock (Eq, Show)

data LoginThrottle = LoginThrottle
  { checkLoginThrottle :: Text -> Maybe Text -> IO ThrottleDecision
  , recordLoginAttempt :: Text -> Maybe Text -> Bool -> IO ()
  , clearLoginFailures :: Text -> Maybe Text -> IO ()
  , pruneOldAttempts :: NominalDiffTime -> IO Int64
  }

-- | Keys are SHA-256 hashed so raw email addresses do not sit in login_attempt.
emailIpThrottleKey :: Text -> Maybe Text -> Text
emailIpThrottleKey normalizedEmail mIp =
  ( hashTokenSha256
      ("email-ip|" <> T.toLower (T.strip normalizedEmail) <> "|" <> maybe "unknown" T.strip mIp)
  ).unTokenHash

ipThrottleKey :: Maybe Text -> Text
ipThrottleKey mIp =
  (hashTokenSha256 ("ip|" <> maybe "unknown" T.strip mIp)).unTokenHash

combineDecisions :: ThrottleDecision -> ThrottleDecision -> ThrottleDecision
combineDecisions ThrottleAllowed d = d
combineDecisions d ThrottleAllowed = d
combineDecisions (ThrottleBlocked a) (ThrottleBlocked b) = ThrottleBlocked (max a b)

computeBucketDecision ::
  Int -> NominalDiffTime -> UTCTime -> Int -> Maybe UTCTime -> ThrottleDecision
computeBucketDecision maxAllowed windowSecs now failCount mOldest
  | failCount < maxAllowed = ThrottleAllowed
  | otherwise =
      let retryAfter =
            case mOldest of
              Nothing -> max 1 windowSecs
              Just oldest -> max 1 (diffUTCTime (addUTCTime windowSecs oldest) now)
       in ThrottleBlocked retryAfter

postgresLoginThrottle :: Pool SqlBackend -> Clock -> ThrottleConfig -> LoginThrottle
postgresLoginThrottle pool clock cfg =
  LoginThrottle
    { checkLoginThrottle = \email mIp -> do
        now <- clock.nowUtc
        let windowStart = addUTCTime (negate cfg.windowSeconds) now
            ek = emailIpThrottleKey email mIp
            ik = ipThrottleKey mIp
        withConn $ \conn -> do
          emailDecision <- checkBucket conn ek cfg.maxEmailIpAttempts windowStart now
          ipDecision <- checkBucket conn ik cfg.maxIpAttempts windowStart now
          pure (combineDecisions emailDecision ipDecision)
    , recordLoginAttempt = \email mIp succeeded -> do
        now <- clock.nowUtc
        let ek = emailIpThrottleKey email mIp
            ik = ipThrottleKey mIp
        withConn $ \conn ->
          if succeeded
            then do
              void $
                PG.execute
                  conn
                  "DELETE FROM login_attempt WHERE throttle_key = ? AND succeeded = FALSE"
                  (PG.Only ek)
              void $
                PG.execute
                  conn
                  "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, TRUE)"
                  (ek, now)
            else do
              void $
                PG.execute
                  conn
                  "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, FALSE), (?, ?, FALSE)"
                  (ek, now, ik, now)
    , clearLoginFailures = \email mIp -> do
        now <- clock.nowUtc
        let ek = emailIpThrottleKey email mIp
        withConn $ \conn -> do
          void $
            PG.execute
              conn
              "DELETE FROM login_attempt WHERE throttle_key = ? AND succeeded = FALSE"
              (PG.Only ek)
          void $
            PG.execute
              conn
              "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, TRUE)"
              (ek, now)
    , pruneOldAttempts = \retention -> do
        now <- clock.nowUtc
        let cutoff = addUTCTime (negate retention) now
        withConn $ \conn ->
          PG.execute conn "DELETE FROM login_attempt WHERE attempted_at < ?" (PG.Only cutoff)
    }
  where
    withConn :: (PG.Connection -> IO a) -> IO a
    withConn action = withResource pool (\backend -> extractSimpleConn backend >>= action)

    checkBucket :: PG.Connection -> Text -> Int -> UTCTime -> UTCTime -> IO ThrottleDecision
    checkBucket conn key maxAllowed windowStart now = do
      rows <-
        PG.query
          conn
          "SELECT count(*)::int, min(attempted_at) FROM login_attempt WHERE throttle_key = ? AND succeeded = FALSE AND attempted_at >= ?"
          (key, windowStart) ::
          IO [(Int, Maybe UTCTime)]
      case rows of
        [(cnt, mOldest)] -> pure (computeBucketDecision maxAllowed cfg.windowSeconds now cnt mOldest)
        _ -> pure ThrottleAllowed

inMemoryLoginThrottle :: Clock -> ThrottleConfig -> IO LoginThrottle
inMemoryLoginThrottle clock cfg = do
  bucketsVar <- newTVarIO (Map.empty :: Map Text [UTCTime])
  pure
    LoginThrottle
      { checkLoginThrottle = \email mIp -> do
          now <- clock.nowUtc
          let windowStart = addUTCTime (negate cfg.windowSeconds) now
              ek = emailIpThrottleKey email mIp
              ik = ipThrottleKey mIp
          buckets <- readTVarIO bucketsVar
          let emailFails = filter (>= windowStart) (Map.findWithDefault [] ek buckets)
              ipFails = filter (>= windowStart) (Map.findWithDefault [] ik buckets)
              emailDec =
                computeBucketDecision
                  cfg.maxEmailIpAttempts
                  cfg.windowSeconds
                  now
                  (length emailFails)
                  (oldestTime emailFails)
              ipDec =
                computeBucketDecision cfg.maxIpAttempts cfg.windowSeconds now (length ipFails) (oldestTime ipFails)
          pure (combineDecisions emailDec ipDec)
      , recordLoginAttempt = \email mIp succeeded -> do
          now <- clock.nowUtc
          let ek = emailIpThrottleKey email mIp
              ik = ipThrottleKey mIp
          atomically $
            modifyTVar' bucketsVar $ \m ->
              if succeeded
                then Map.delete ek m
                else
                  Map.insertWith (<>) ik [now]
                    . Map.insertWith (<>) ek [now]
                    $ m
      , clearLoginFailures = \email mIp -> do
          let ek = emailIpThrottleKey email mIp
          atomically $ modifyTVar' bucketsVar (Map.delete ek)
      , pruneOldAttempts = \retention -> do
          now <- clock.nowUtc
          let cutoff = addUTCTime (negate retention) now
          atomically $
            stateTVar bucketsVar $ \m ->
              let step (removed, acc) (k, ts) =
                    let kept = filter (>= cutoff) ts
                        removedCount = fromIntegral (length ts - length kept)
                     in ( removed + removedCount
                        , if null kept then acc else Map.insert k kept acc
                        )
               in foldl' step (0 :: Int64, Map.empty) (Map.toList m)
      }
  where
    oldestTime :: [UTCTime] -> Maybe UTCTime
    oldestTime [] = Nothing
    oldestTime (t : ts) = Just (foldl' min t ts)
