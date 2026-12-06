module Haskavel.Auth.Throttle (
  ThrottleConfig (..),
  defaultThrottleConfig,
  ThrottleDecision (..),
  LoginThrottle (..),
  emailIpThrottleKey,
  ipThrottleKey,
  postgresLoginThrottle,
  defaultInMemoryThrottleMaxEntries,
  inMemoryLoginThrottle,
  inMemoryLoginThrottleBounded,
) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, stateTVar)
import Control.Monad (void)
import Control.Monad.Reader (runReaderT)
import Data.Int (Int64)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Database.Persist.Sql (
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
  toPersistValue,
 )
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Haskavel.Config.Secret (DbDialect (..))
import Haskavel.Data.Sqlite (sqlBackendDialect)
import Haskavel.Data.Tx (extractSimpleConn)
import Haskavel.Services (Clock (..))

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
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              emailDecision <- checkBucketPg conn ek cfg.maxEmailIpAttempts windowStart now
              ipDecision <- checkBucketPg conn ik cfg.maxIpAttempts windowStart now
              pure (combineDecisions emailDecision ipDecision)
            DbSqlite -> do
              emailDecision <- checkBucketSqlite backend ek cfg.maxEmailIpAttempts windowStart now
              ipDecision <- checkBucketSqlite backend ik cfg.maxIpAttempts windowStart now
              pure (combineDecisions emailDecision ipDecision)
    , recordLoginAttempt = \email mIp succeeded -> do
        now <- clock.nowUtc
        let ek = emailIpThrottleKey email mIp
            ik = ipThrottleKey mIp
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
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
            DbSqlite ->
              if succeeded
                then do
                  runReaderT
                    ( rawExecute
                        "DELETE FROM login_attempt WHERE throttle_key = ? AND succeeded = 0"
                        [toPersistValue ek]
                    )
                    backend
                  runReaderT
                    ( rawExecute
                        "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, 1)"
                        [toPersistValue ek, toPersistValue now]
                    )
                    backend
                else
                  runReaderT
                    ( rawExecute
                        "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, 0), (?, ?, 0)"
                        [toPersistValue ek, toPersistValue now, toPersistValue ik, toPersistValue now]
                    )
                    backend
    , clearLoginFailures = \email mIp -> do
        now <- clock.nowUtc
        let ek = emailIpThrottleKey email mIp
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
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
            DbSqlite -> do
              runReaderT
                ( rawExecute
                    "DELETE FROM login_attempt WHERE throttle_key = ? AND succeeded = 0"
                    [toPersistValue ek]
                )
                backend
              runReaderT
                ( rawExecute
                    "INSERT INTO login_attempt (throttle_key, attempted_at, succeeded) VALUES (?, ?, 1)"
                    [toPersistValue ek, toPersistValue now]
                )
                backend
    , pruneOldAttempts = \retention -> do
        now <- clock.nowUtc
        let cutoff = addUTCTime (negate retention) now
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PG.execute conn "DELETE FROM login_attempt WHERE attempted_at < ?" (PG.Only cutoff)
            DbSqlite ->
              runReaderT
                ( rawExecuteCount
                    "DELETE FROM login_attempt WHERE attempted_at < ?"
                    [toPersistValue cutoff]
                )
                backend
    }
  where
    withBackend :: (SqlBackend -> IO a) -> IO a
    withBackend = withResource pool

    checkBucketPg :: PG.Connection -> Text -> Int -> UTCTime -> UTCTime -> IO ThrottleDecision
    checkBucketPg conn key maxAllowed windowStart now = do
      rows <-
        PG.query
          conn
          "SELECT count(*)::int, min(attempted_at) FROM login_attempt WHERE throttle_key = ? AND succeeded = FALSE AND attempted_at >= ?"
          (key, windowStart) ::
          IO [(Int, Maybe UTCTime)]
      case rows of
        [(cnt, mOldest)] -> pure (computeBucketDecision maxAllowed cfg.windowSeconds now cnt mOldest)
        _ -> pure ThrottleAllowed

    checkBucketSqlite :: SqlBackend -> Text -> Int -> UTCTime -> UTCTime -> IO ThrottleDecision
    checkBucketSqlite backend key maxAllowed windowStart now = do
      rows <-
        runReaderT
          ( rawSql
              "SELECT count(*), min(attempted_at) FROM login_attempt WHERE throttle_key = ? AND succeeded = 0 AND attempted_at >= ?"
              [toPersistValue key, toPersistValue windowStart]
          )
          backend ::
          IO [(Single Int, Single (Maybe UTCTime))]
      case rows of
        [(Single cnt, Single mOldest)] ->
          pure (computeBucketDecision maxAllowed cfg.windowSeconds now cnt mOldest)
        _ -> pure ThrottleAllowed

defaultInMemoryThrottleMaxEntries :: Int
defaultInMemoryThrottleMaxEntries = 10_000

inMemoryLoginThrottle :: Clock -> ThrottleConfig -> IO LoginThrottle
inMemoryLoginThrottle clock cfg =
  inMemoryLoginThrottleBounded clock cfg defaultInMemoryThrottleMaxEntries

inMemoryLoginThrottleBounded :: Clock -> ThrottleConfig -> Int -> IO LoginThrottle
inMemoryLoginThrottleBounded clock cfg rawMaxEntries = do
  let maxEntries = max 1 rawMaxEntries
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
          let windowStart = addUTCTime (negate cfg.windowSeconds) now
              ek = emailIpThrottleKey email mIp
              ik = ipThrottleKey mIp
          atomically $
            modifyTVar' bucketsVar $ \m ->
              if succeeded
                then Map.delete ek m
                else
                  insertBounded maxEntries windowStart now ik
                    . insertBounded maxEntries windowStart now ek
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

    newestTime :: UTCTime -> [UTCTime] -> UTCTime
    newestTime fallback [] = fallback
    newestTime _ (t : ts) = foldl' max t ts

    sweepExpired :: UTCTime -> Map Text [UTCTime] -> Map Text [UTCTime]
    sweepExpired windowStart =
      Map.mapMaybe $ \ts ->
        let kept = filter (>= windowStart) ts
         in if null kept then Nothing else Just kept

    insertBounded :: Int -> UTCTime -> UTCTime -> Text -> Map Text [UTCTime] -> Map Text [UTCTime]
    insertBounded maxEntries windowStart now key m =
      case Map.lookup key m of
        Just existing ->
          let active = filter (>= windowStart) existing
           in Map.insert key (now : active) m
        Nothing ->
          let mReady =
                if Map.size m < maxEntries
                  then m
                  else
                    let swept = sweepExpired windowStart m
                     in if Map.size swept < maxEntries
                          then swept
                          else case Map.toList swept of
                            [] -> swept
                            entries ->
                              let (evictKey, _) =
                                    minimumBy (comparing (\(_, ts) -> newestTime now ts)) entries
                               in Map.delete evictKey swept
           in Map.insert key [now] mReady
