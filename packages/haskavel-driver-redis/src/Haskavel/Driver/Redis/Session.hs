{- |
Module      : Haskavel.Driver.Redis.Session
Description : Redis/Valkey hash-backed SessionStore with Clock parity, CAS saveFlash, lossless popFlash, and ZSET account index.
License     : MIT
-}
module Haskavel.Driver.Redis.Session (
  redisSessionStore,
  redisSessionHashKey,
  redisAccountSessionsKey,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (void)
import Data.Aeson (eitherDecodeStrict', encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Database.Redis qualified as R
import Haskavel.Auth.Tokens (
  TokenHash (..),
  exposeOpaqueToken,
  generateOpaqueToken,
  hashTokenSha256,
 )
import Haskavel.Driver.Redis.Config (
  RedisConn (..),
  RedisKeyPrefix,
  redactRedisSecrets,
  runRedisWithTimeout,
  trySync,
  unRedisKeyPrefix,
 )
import Haskavel.Services (Clock (..))
import Haskavel.Web.Session (
  FlashBag (..),
  SessionConfig (..),
  SessionId (..),
  SessionRecord (..),
  SessionStore (..),
  SessionStoreUnavailable (..),
  emptyFlashBag,
  isReadOnlySessionLoad,
 )
import Text.Read (readMaybe)

redisSessionKeyPrefix :: RedisKeyPrefix -> Text
redisSessionKeyPrefix prefix = unRedisKeyPrefix prefix <> "sess:"

redisAccountZsetPrefix :: RedisKeyPrefix -> Text
redisAccountZsetPrefix prefix = unRedisKeyPrefix prefix <> "acct_sess:"

redisAccountIdxSetKey :: RedisKeyPrefix -> ByteString
redisAccountIdxSetKey prefix = TE.encodeUtf8 (unRedisKeyPrefix prefix <> "acct_sess_idx")

-- | Session hash key: @\<prefix\>sess:\<sha256(sessionId)\>@. Raw cookie IDs never appear in Redis keys.
redisSessionHashKey :: RedisKeyPrefix -> TokenHash -> ByteString
redisSessionHashKey prefix shash =
  TE.encodeUtf8 (redisSessionKeyPrefix prefix <> shash.unTokenHash)

-- | Per-account sorted set key: @\<prefix\>acct_sess:\<accountId\>@.
redisAccountSessionsKey :: RedisKeyPrefix -> Int64 -> ByteString
redisAccountSessionsKey prefix acctId =
  TE.encodeUtf8 (redisAccountZsetPrefix prefix <> T.pack (show acctId))

utcToEpochUs :: UTCTime -> Int64
utcToEpochUs t = round (utcTimeToPOSIXSeconds t * 1_000_000)

utcToEpochMs :: UTCTime -> Int64
utcToEpochMs t = floor (utcTimeToPOSIXSeconds t * 1_000)

epochUsToUtc :: Int64 -> UTCTime
epochUsToUtc us = posixSecondsToUTCTime (fromIntegral us / 1_000_000)

encodeOneShotFlash :: FlashBag -> ByteString
encodeOneShotFlash bag =
  LBS.toStrict $
    encode $
      object
        [ "flashSuccess" .= bag.flashSuccess
        , "flashNotice" .= bag.flashNotice
        , "flashError" .= bag.flashError
        , "pendingErrors" .= bag.pendingErrors
        , "oldInput" .= bag.oldInput
        , "pendingClearHistory" .= bag.pendingClearHistory
        ]

decodeFlashParts :: ByteString -> ByteString -> FlashBag
decodeFlashParts rawFlash rawIntended =
  let baseBag =
        case eitherDecodeStrict' rawFlash of
          Right b -> b
          Left _ -> emptyFlashBag
      intendedTxt = TE.decodeUtf8Lenient rawIntended
      mIntended = if T.null intendedTxt then Nothing else Just intendedTxt
   in baseBag {intendedUrl = mIntended}

encodeMaybeText :: Maybe Text -> ByteString
encodeMaybeText = TE.encodeUtf8 . fromMaybe ""

decodeMaybeText :: ByteString -> Maybe Text
decodeMaybeText bs =
  let t = TE.decodeUtf8Lenient bs
   in if T.null t then Nothing else Just t

encodeMaybeAccount :: Maybe Int64 -> ByteString
encodeMaybeAccount Nothing = ""
encodeMaybeAccount (Just aid) = BS8.pack (show aid)

decodeMaybeAccount :: ByteString -> Maybe Int64
decodeMaybeAccount bs
  | BS8.null bs = Nothing
  | otherwise = readMaybe (BS8.unpack bs)

encodeInt64Bs :: Int64 -> ByteString
encodeInt64Bs = BS8.pack . show

decodeInt64Bs :: ByteString -> Maybe Int64
decodeInt64Bs = readMaybe . BS8.unpack

computeTtlMs :: SessionConfig -> UTCTime -> UTCTime -> Int64
computeTtlMs cfg now expAt =
  let remainingAbsMs = floor (diffUTCTime expAt now * 1000) :: Int64
      idleMs = floor (cfg.idleTimeout * 1000) :: Int64
   in max 1 (min idleMs remainingAbsMs)

runSessionRedis :: RedisConn -> R.Redis (Either R.Reply a) -> IO a
runSessionRedis conn action = do
  res <- try @SomeException (runRedisWithTimeout conn action)
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (unavail :: SessionStoreUnavailable) <- fromException ex -> throwIO unavail
      | otherwise ->
          throwIO
            ( SessionStoreUnavailable
                (redactRedisSecrets conn.redisConfig (T.pack (show ex)))
            )
    Right (Left reply) ->
      throwIO
        ( SessionStoreUnavailable
            ("Redis session error: " <> redactRedisSecrets conn.redisConfig (T.pack (show reply)))
        )
    Right (Right val) -> pure val

createSessionLua :: ByteString
createSessionLua =
  BS8.unlines
    [ "redis.call('HSET', KEYS[1],"
    , "  'csrf', ARGV[1],"
    , "  'acct', ARGV[2],"
    , "  'flash', ARGV[3],"
    , "  'intended', ARGV[4],"
    , "  'ip', ARGV[5],"
    , "  'ua', ARGV[6],"
    , "  'createdAt', ARGV[7],"
    , "  'expiresAt', ARGV[8],"
    , "  'lastActivityAt', ARGV[7])"
    , "redis.call('PEXPIRE', KEYS[1], tonumber(ARGV[9]))"
    , "if ARGV[2] ~= '' then"
    , "  local zset = ARGV[12] .. ARGV[2]"
    , "  redis.call('ZREMRANGEBYSCORE', zset, '-inf', tonumber(ARGV[11]))"
    , "  redis.call('ZADD', zset, tonumber(ARGV[10]), ARGV[13])"
    , "  redis.call('SADD', KEYS[2], ARGV[2])"
    , "end"
    , "return 1"
    ]

touchSessionLua :: ByteString
touchSessionLua =
  BS8.unlines
    [ "if redis.call('EXISTS', KEYS[1]) == 0 then"
    , "  return 0"
    , "end"
    , "redis.call('HSET', KEYS[1], 'lastActivityAt', ARGV[1])"
    , "redis.call('PEXPIRE', KEYS[1], tonumber(ARGV[2]))"
    , "return 1"
    ]

popFlashLua :: ByteString
popFlashLua =
  BS8.unlines
    [ "if redis.call('EXISTS', KEYS[1]) == 0 then"
    , "  return {}"
    , "end"
    , "local flash = redis.call('HGET', KEYS[1], 'flash') or '{}'"
    , "local intended = redis.call('HGET', KEYS[1], 'intended') or ''"
    , "local csrf = redis.call('HGET', KEYS[1], 'csrf') or ''"
    , "redis.call('HSET', KEYS[1], 'flash', '{}')"
    , "return {flash, intended, csrf}"
    ]

rotateSessionLua :: ByteString
rotateSessionLua =
  BS8.unlines
    [ "local inheritedFlash = '{}'"
    , "local inheritedIntended = ''"
    , "if redis.call('EXISTS', KEYS[1]) == 1 then"
    , "  inheritedFlash = redis.call('HGET', KEYS[1], 'flash') or '{}'"
    , "  inheritedIntended = redis.call('HGET', KEYS[1], 'intended') or ''"
    , "  local oldAcct = redis.call('HGET', KEYS[1], 'acct') or ''"
    , "  redis.call('DEL', KEYS[1])"
    , "  if oldAcct ~= '' then"
    , "    local oldZset = ARGV[12] .. oldAcct"
    , "    redis.call('ZREM', oldZset, ARGV[1])"
    , "    if redis.call('ZCARD', oldZset) == 0 then"
    , "      redis.call('SREM', KEYS[3], oldAcct)"
    , "    end"
    , "  end"
    , "end"
    , "redis.call('HSET', KEYS[2],"
    , "  'csrf', ARGV[4],"
    , "  'acct', ARGV[3],"
    , "  'flash', inheritedFlash,"
    , "  'intended', inheritedIntended,"
    , "  'ip', ARGV[5],"
    , "  'ua', ARGV[6],"
    , "  'createdAt', ARGV[7],"
    , "  'expiresAt', ARGV[8],"
    , "  'lastActivityAt', ARGV[7])"
    , "redis.call('PEXPIRE', KEYS[2], tonumber(ARGV[9]))"
    , "if ARGV[3] ~= '' then"
    , "  local newZset = ARGV[12] .. ARGV[3]"
    , "  redis.call('ZREMRANGEBYSCORE', newZset, '-inf', tonumber(ARGV[11]))"
    , "  redis.call('ZADD', newZset, tonumber(ARGV[10]), ARGV[2])"
    , "  redis.call('SADD', KEYS[3], ARGV[3])"
    , "end"
    , "return {inheritedFlash, inheritedIntended}"
    ]

bindAccountLua :: ByteString
bindAccountLua =
  BS8.unlines
    [ "if redis.call('EXISTS', KEYS[1]) == 0 then"
    , "  return 0"
    , "end"
    , "local oldAcct = redis.call('HGET', KEYS[1], 'acct') or ''"
    , "local expUs = tonumber(redis.call('HGET', KEYS[1], 'expiresAt') or '0')"
    , "local expMs = math.floor(expUs / 1000)"
    , "redis.call('HSET', KEYS[1], 'acct', ARGV[2])"
    , "if oldAcct ~= '' and oldAcct ~= ARGV[2] then"
    , "  local oldZset = ARGV[4] .. oldAcct"
    , "  redis.call('ZREM', oldZset, ARGV[1])"
    , "  if redis.call('ZCARD', oldZset) == 0 then"
    , "    redis.call('SREM', KEYS[2], oldAcct)"
    , "  end"
    , "end"
    , "local newZset = ARGV[4] .. ARGV[2]"
    , "redis.call('ZREMRANGEBYSCORE', newZset, '-inf', tonumber(ARGV[3]))"
    , "redis.call('ZADD', newZset, expMs, ARGV[1])"
    , "redis.call('SADD', KEYS[2], ARGV[2])"
    , "return 1"
    ]

revokeSessionLua :: ByteString
revokeSessionLua =
  BS8.unlines
    [ "if redis.call('EXISTS', KEYS[1]) == 0 then"
    , "  return 0"
    , "end"
    , "local acct = redis.call('HGET', KEYS[1], 'acct') or ''"
    , "local deleted = redis.call('DEL', KEYS[1])"
    , "if acct ~= '' then"
    , "  local zset = ARGV[2] .. acct"
    , "  redis.call('ZREM', zset, ARGV[1])"
    , "  if redis.call('ZCARD', zset) == 0 then"
    , "    redis.call('SREM', KEYS[2], acct)"
    , "  end"
    , "end"
    , "return deleted"
    ]

revokeAccountSessionsLua :: ByteString
revokeAccountSessionsLua =
  BS8.unlines
    [ "redis.call('ZREMRANGEBYSCORE', KEYS[1], '-inf', tonumber(ARGV[1]))"
    , "local members = redis.call('ZRANGE', KEYS[1], 0, -1)"
    , "local revoked = 0"
    , "local keepHash = ARGV[2]"
    , "local sessPrefix = ARGV[3]"
    , "for _, shash in ipairs(members) do"
    , "  if shash ~= keepHash then"
    , "    local deleted = redis.call('DEL', sessPrefix .. shash)"
    , "    redis.call('ZREM', KEYS[1], shash)"
    , "    if deleted == 1 then"
    , "      revoked = revoked + 1"
    , "    end"
    , "  end"
    , "end"
    , "if redis.call('ZCARD', KEYS[1]) == 0 then"
    , "  redis.call('SREM', KEYS[2], ARGV[4])"
    , "end"
    , "return revoked"
    ]

pruneAccountBatchLua :: ByteString
pruneAccountBatchLua =
  BS8.unlines
    [ "local nowMs = tonumber(ARGV[1])"
    , "local sessPrefix = ARGV[2]"
    , "local removed = 0"
    , "for i = 2, #KEYS do"
    , "  local zsetKey = KEYS[i]"
    , "  local acctId = ARGV[i + 1]"
    , "  removed = removed + redis.call('ZREMRANGEBYSCORE', zsetKey, '-inf', nowMs)"
    , "  local members = redis.call('ZRANGE', zsetKey, 0, -1)"
    , "  for _, shash in ipairs(members) do"
    , "    if redis.call('EXISTS', sessPrefix .. shash) == 0 then"
    , "      redis.call('ZREM', zsetKey, shash)"
    , "      removed = removed + 1"
    , "    end"
    , "  end"
    , "  if redis.call('ZCARD', zsetKey) == 0 then"
    , "    redis.call('SREM', KEYS[1], acctId)"
    , "  end"
    , "end"
    , "return removed"
    ]

maxPruneScanBatchesPerTick :: Int
maxPruneScanBatchesPerTick = 50

pruneScanBatchCount :: Integer
pruneScanBatchCount = 100

maxSaveFlashCasRetries :: Int
maxSaveFlashCasRetries = 128

{- | Redis/Valkey hash-backed 'SessionStore' with full 'Clock' and 'SessionConfig'
parity with 'Haskavel.Web.Session.postgresSessionStore'.
All transport/timeout failures throw 'SessionStoreUnavailable' so middleware
returns HTTP @503 Service Unavailable@ rather than fabricating guest sessions.
-}
redisSessionStore :: RedisConn -> RedisKeyPrefix -> Clock -> SessionConfig -> SessionStore
redisSessionStore conn prefix clock cfg =
  let sessPrefixBs = TE.encodeUtf8 (redisSessionKeyPrefix prefix)
      zsetPrefixBs = TE.encodeUtf8 (redisAccountZsetPrefix prefix)
      idxSetKey = redisAccountIdxSetKey prefix
   in SessionStore
        { loadSession = \sid -> do
            now <- clock.nowUtc
            let shash = hashTokenSha256 sid.unSessionId
                sessKey = redisSessionHashKey prefix shash
                idleCutoff = addUTCTime (negate cfg.idleTimeout) now
            pairs <- runSessionRedis conn (R.hgetall sessKey)
            if null pairs
              then pure Nothing
              else do
                let fields = Map.fromList pairs
                    mCreated = Map.lookup "createdAt" fields >>= decodeInt64Bs
                    mExpires = Map.lookup "expiresAt" fields >>= decodeInt64Bs
                    mLastAct = Map.lookup "lastActivityAt" fields >>= decodeInt64Bs
                    mCsrf = Map.lookup "csrf" fields
                case (mCreated, mExpires, mLastAct, mCsrf) of
                  (Just createdUs, Just expUs, Just lastActUs, Just csrfBs) -> do
                    let createdAt = epochUsToUtc createdUs
                        expAt = epochUsToUtc expUs
                        lastAct = epochUsToUtc lastActUs
                        mAcct = Map.lookup "acct" fields >>= decodeMaybeAccount
                        flashBs = fromMaybe "{}" (Map.lookup "flash" fields)
                        intendedBs = fromMaybe "" (Map.lookup "intended" fields)
                        mIp = Map.lookup "ip" fields >>= decodeMaybeText
                        mUa = Map.lookup "ua" fields >>= decodeMaybeText
                    if expAt <= now || lastAct <= idleCutoff
                      then do
                        _ <-
                          trySync $
                            void $
                              runSessionRedis
                                conn
                                ( R.eval
                                    revokeSessionLua
                                    [sessKey, idxSetKey]
                                    [TE.encodeUtf8 shash.unTokenHash, zsetPrefixBs] ::
                                    R.Redis (Either R.Reply Integer)
                                )
                        pure Nothing
                      else do
                        readOnly <- isReadOnlySessionLoad
                        let needsTouch = not readOnly && diffUTCTime now lastAct >= cfg.touchInterval
                        if needsTouch
                          then do
                            let ttlMs = computeTtlMs cfg now expAt
                            touched <-
                              runSessionRedis
                                conn
                                ( R.eval
                                    touchSessionLua
                                    [sessKey]
                                    [encodeInt64Bs (utcToEpochUs now), encodeInt64Bs ttlMs] ::
                                    R.Redis (Either R.Reply Integer)
                                )
                            if touched == 0
                              then pure Nothing
                              else
                                pure $
                                  Just
                                    SessionRecord
                                      { sessionHash = shash
                                      , accountId = mAcct
                                      , csrfToken = TE.decodeUtf8Lenient csrfBs
                                      , flashBag = decodeFlashParts flashBs intendedBs
                                      , ipAddress = mIp
                                      , userAgent = mUa
                                      , lastActivityAt = now
                                      , expiresAt = expAt
                                      , createdAt = createdAt
                                      }
                          else
                            pure $
                              Just
                                SessionRecord
                                  { sessionHash = shash
                                  , accountId = mAcct
                                  , csrfToken = TE.decodeUtf8Lenient csrfBs
                                  , flashBag = decodeFlashParts flashBs intendedBs
                                  , ipAddress = mIp
                                  , userAgent = mUa
                                  , lastActivityAt = lastAct
                                  , expiresAt = expAt
                                  , createdAt = createdAt
                                  }
                  _ -> pure Nothing
        , createSession = \mAcct mIp mUa -> do
            now <- clock.nowUtc
            freshSid <- SessionId . exposeOpaqueToken <$> generateOpaqueToken
            freshCsrf <- exposeOpaqueToken <$> generateOpaqueToken
            let shash = hashTokenSha256 freshSid.unSessionId
                sessKey = redisSessionHashKey prefix shash
                expAt = addUTCTime cfg.absoluteLifetime now
                cleanUa = fmap (T.take 512) mUa
                ttlMs = computeTtlMs cfg now expAt
            _ <-
              runSessionRedis
                conn
                ( R.eval
                    createSessionLua
                    [sessKey, idxSetKey]
                    [ TE.encodeUtf8 freshCsrf
                    , encodeMaybeAccount mAcct
                    , encodeOneShotFlash emptyFlashBag
                    , ""
                    , encodeMaybeText mIp
                    , encodeMaybeText cleanUa
                    , encodeInt64Bs (utcToEpochUs now)
                    , encodeInt64Bs (utcToEpochUs expAt)
                    , encodeInt64Bs ttlMs
                    , encodeInt64Bs (utcToEpochMs expAt)
                    , encodeInt64Bs (utcToEpochMs now)
                    , zsetPrefixBs
                    , TE.encodeUtf8 shash.unTokenHash
                    ] ::
                    R.Redis (Either R.Reply Integer)
                )
            pure
              ( freshSid
              , SessionRecord
                  { sessionHash = shash
                  , accountId = mAcct
                  , csrfToken = freshCsrf
                  , flashBag = emptyFlashBag
                  , ipAddress = mIp
                  , userAgent = cleanUa
                  , lastActivityAt = now
                  , expiresAt = expAt
                  , createdAt = now
                  }
              )
        , saveFlash = \sid transform -> do
            let shash = hashTokenSha256 sid.unSessionId
                sessKey = redisSessionHashKey prefix shash
                attemptCas :: Int -> IO ()
                attemptCas attempt
                  | attempt > maxSaveFlashCasRetries =
                      throwIO
                        ( SessionStoreUnavailable
                            "Redis saveFlash exceeded optimistic CAS retry budget under contention"
                        )
                  | otherwise = do
                      casOutcome <-
                        try @SomeException $
                          runRedisWithTimeout conn $ do
                            watchRes <- R.watch [sessKey]
                            case watchRes of
                              Left reply -> pure (Left reply)
                              Right _ -> do
                                hmRes <- R.hmget sessKey ("flash" :| ["intended", "csrf"])
                                case hmRes of
                                  Left reply -> do
                                    _ <- R.unwatch
                                    pure (Left reply)
                                  Right [mFlash, mIntended, Just _] -> do
                                    let currentBag =
                                          decodeFlashParts
                                            (fromMaybe "{}" mFlash)
                                            (fromMaybe "" mIntended)
                                        updatedBag = transform currentBag
                                        newFlashBs = encodeOneShotFlash updatedBag
                                        newIntendedBs = encodeMaybeText updatedBag.intendedUrl
                                    txRes <-
                                      R.multiExec $
                                        R.hmset
                                          sessKey
                                          ( ("flash", newFlashBs)
                                              :| [("intended", newIntendedBs)]
                                          )
                                    case txRes of
                                      R.TxSuccess _ -> pure (Right True)
                                      R.TxAborted -> pure (Right False)
                                      R.TxError errStr -> pure (Left (R.Error (BS8.pack errStr)))
                                  Right _ -> do
                                    _ <- R.unwatch
                                    pure (Right True)
                      case casOutcome of
                        Left ex
                          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                          | Just (unavail :: SessionStoreUnavailable) <- fromException ex -> throwIO unavail
                          | otherwise ->
                              throwIO
                                ( SessionStoreUnavailable
                                    (redactRedisSecrets conn.redisConfig (T.pack (show ex)))
                                )
                        Right (Left reply) ->
                          throwIO
                            ( SessionStoreUnavailable
                                ("Redis saveFlash error: " <> redactRedisSecrets conn.redisConfig (T.pack (show reply)))
                            )
                        Right (Right True) -> pure ()
                        Right (Right False) -> do
                          threadDelay (min 4000 (250 * attempt))
                          attemptCas (attempt + 1)
            attemptCas 1
        , popFlash = \sid -> do
            let shash = hashTokenSha256 sid.unSessionId
                sessKey = redisSessionHashKey prefix shash
            parts <-
              runSessionRedis
                conn
                (R.eval popFlashLua [sessKey] [] :: R.Redis (Either R.Reply [ByteString]))
            case parts of
              [flashBs, intendedBs, csrfBs] ->
                pure (decodeFlashParts flashBs intendedBs, TE.decodeUtf8Lenient csrfBs)
              _ -> pure (emptyFlashBag, "")
        , rotateSession = \oldSid mAcct mIp mUa -> do
            now <- clock.nowUtc
            freshSid <- SessionId . exposeOpaqueToken <$> generateOpaqueToken
            freshCsrf <- exposeOpaqueToken <$> generateOpaqueToken
            let oldHash = hashTokenSha256 oldSid.unSessionId
                newHash = hashTokenSha256 freshSid.unSessionId
                oldKey = redisSessionHashKey prefix oldHash
                newKey = redisSessionHashKey prefix newHash
                expAt = addUTCTime cfg.absoluteLifetime now
                cleanUa = fmap (T.take 512) mUa
                ttlMs = computeTtlMs cfg now expAt
            inheritedParts <-
              runSessionRedis
                conn
                ( R.eval
                    rotateSessionLua
                    [oldKey, newKey, idxSetKey]
                    [ TE.encodeUtf8 oldHash.unTokenHash
                    , TE.encodeUtf8 newHash.unTokenHash
                    , encodeMaybeAccount mAcct
                    , TE.encodeUtf8 freshCsrf
                    , encodeMaybeText mIp
                    , encodeMaybeText cleanUa
                    , encodeInt64Bs (utcToEpochUs now)
                    , encodeInt64Bs (utcToEpochUs expAt)
                    , encodeInt64Bs ttlMs
                    , encodeInt64Bs (utcToEpochMs expAt)
                    , encodeInt64Bs (utcToEpochMs now)
                    , zsetPrefixBs
                    ] ::
                    R.Redis (Either R.Reply [ByteString])
                )
            let inheritedFlash =
                  case inheritedParts of
                    [fBs, iBs] -> decodeFlashParts fBs iBs
                    _ -> emptyFlashBag
            pure
              ( freshSid
              , SessionRecord
                  { sessionHash = newHash
                  , accountId = mAcct
                  , csrfToken = freshCsrf
                  , flashBag = inheritedFlash
                  , ipAddress = mIp
                  , userAgent = cleanUa
                  , lastActivityAt = now
                  , expiresAt = expAt
                  , createdAt = now
                  }
              )
        , bindAccount = \sid acctId -> do
            now <- clock.nowUtc
            let shash = hashTokenSha256 sid.unSessionId
                sessKey = redisSessionHashKey prefix shash
            void $
              runSessionRedis
                conn
                ( R.eval
                    bindAccountLua
                    [sessKey, idxSetKey]
                    [ TE.encodeUtf8 shash.unTokenHash
                    , encodeInt64Bs acctId
                    , encodeInt64Bs (utcToEpochMs now)
                    , zsetPrefixBs
                    ] ::
                    R.Redis (Either R.Reply Integer)
                )
        , revokeSession = \sid -> do
            let shash = hashTokenSha256 sid.unSessionId
                sessKey = redisSessionHashKey prefix shash
            void $
              runSessionRedis
                conn
                ( R.eval
                    revokeSessionLua
                    [sessKey, idxSetKey]
                    [TE.encodeUtf8 shash.unTokenHash, zsetPrefixBs] ::
                    R.Redis (Either R.Reply Integer)
                )
        , revokeAccountSessions = \acctId mKeepSid -> do
            now <- clock.nowUtc
            let zsetKey = redisAccountSessionsKey prefix acctId
                keepHashBs =
                  case mKeepSid of
                    Nothing -> ""
                    Just keepSid -> TE.encodeUtf8 (hashTokenSha256 keepSid.unSessionId).unTokenHash
            revoked <-
              runSessionRedis
                conn
                ( R.eval
                    revokeAccountSessionsLua
                    [zsetKey, idxSetKey]
                    [ encodeInt64Bs (utcToEpochMs now)
                    , keepHashBs
                    , sessPrefixBs
                    , encodeInt64Bs acctId
                    ] ::
                    R.Redis (Either R.Reply Integer)
                )
            pure (fromIntegral revoked)
        , pruneExpiredSessions = do
            now <- clock.nowUtc
            let nowMsBs = encodeInt64Bs (utcToEpochMs now)
                scanOpts = R.defaultScanOpts {R.scanCount = Just pruneScanBatchCount}
                go !batchesLeft !cur !acc
                  | batchesLeft <= 0 = pure acc
                  | otherwise = do
                      (nextCur, acctBatch) <- runSessionRedis conn (R.sscanOpts idxSetKey cur scanOpts)
                      removedBatch <-
                        if null acctBatch
                          then pure (0 :: Int64)
                          else do
                            let keys = idxSetKey : map (zsetPrefixBs <>) acctBatch
                                args = nowMsBs : sessPrefixBs : acctBatch
                            n <-
                              runSessionRedis
                                conn
                                ( R.eval pruneAccountBatchLua keys args ::
                                    R.Redis (Either R.Reply Integer)
                                )
                            pure (fromIntegral n)
                      let !nextAcc = acc + removedBatch
                      if nextCur == R.cursor0
                        then pure nextAcc
                        else go (batchesLeft - 1) nextCur nextAcc
            go maxPruneScanBatchesPerTick R.cursor0 0
        }
