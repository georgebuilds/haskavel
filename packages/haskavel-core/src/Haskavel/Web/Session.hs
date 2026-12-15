{- |
Module      : Haskavel.Web.Session
Description : Server-backed SQL and in-memory sessions, signed cookies, CSRF, and flash bags.
License     : MIT

Provides signed session cookies, privilege-change session rotation, flash and
old-input bags with secret scrubbing, constant-time CSRF verification, and
per-request session lookup memoization.
-}
module Haskavel.Web.Session (
  SessionId (..),
  SessionConfig (..),
  defaultSessionConfig,
  FlashBag (..),
  emptyFlashBag,
  SessionRecord (..),
  SessionStoreUnavailable (..),
  SessionStore (..),
  ActiveSessionState (..),
  RequestSessionCache,
  SessionHandle (..),
  sessionCookieName,
  xsrfCookieName,
  clearHistoryCookieName,
  signSessionToken,
  verifySessionToken,
  sanitizeSafeRelativeUrl,
  newInMemorySessionStore,
  postgresSessionStore,
  resolveOrInitSession,
  resolveSessionLazy,
  isSessionMaterialized,
  currentSessionState,
  rotateHandleSession,
  bindHandleAccount,
  revokeHandleSession,
  revokeAccountSessionsFromHandle,
  verifyCsrfConstantTime,
  checkRequestCsrf,
  checkRequestOrFormCsrf,
  putFlashErrors,
  putFlashSuccess,
  putFlashNotice,
  putFlashError,
  putFlashOldInput,
  putFlashClearHistory,
  markEncryptHistoryHandle,
  readEncryptHistoryHandle,
  putIntendedUrl,
  popIntendedUrl,
  stripSecretInputKeys,
  peekFlashBag,
  popFlashBag,
  popFlashAndErrors,
  sessionSetCookieHeaders,
  sessionSetCookieHeadersWithMaxAge,
  sessionSetCookieHeadersFromHandle,
  sessionSetCookieHeadersIfMaterialized,
  withRequestSessionMemoization,
  loadRequestSessionMemoized,
  lookupRequestPostAuthState,
  withReadOnlySessionLoad,
  isReadOnlySessionLoad,
) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, stateTVar)
import Control.Exception (Exception, SomeException, bracket_, mask, throwIO, try)
import Control.Monad (void, when)
import Control.Monad.Reader (runReaderT)
import Crypto.Hash.Algorithms (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Crypto.Random (getRandomBytes)
import Data.Aeson (
  FromJSON (..),
  Object,
  ToJSON (..),
  Value (..),
  eitherDecodeStrict',
  encode,
  object,
  withObject,
  (.!=),
  (.:?),
  (.=),
 )
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base (Base16, Base64URLUnpadded), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (Pool, withResource)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, secondsToDiffTime)
import Data.Vault.Lazy qualified as Vault
import Database.Persist.Sql (
  Single (..),
  SqlBackend,
  rawExecute,
  rawExecuteCount,
  rawSql,
  toPersistValue,
 )
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Transaction qualified as PGTx
import Haskavel.Auth.Tokens (TokenHash (..), hashTokenSha256)
import Haskavel.Config.Secret (DbDialect (..), Secret, exposeSecret)
import Haskavel.Data.Sqlite (sqlBackendDialect)
import Haskavel.Data.Tx (extractSimpleConn)
import Haskavel.Services (Clock (..))
import Network.HTTP.Types (Header, hCookie, hUserAgent)
import Network.HTTP.Types.URI (urlDecode)
import Network.Wai qualified as Wai
import System.IO.Unsafe (unsafePerformIO)
import Web.Cookie (
  defaultSetCookie,
  parseCookies,
  renderSetCookie,
  sameSiteLax,
  setCookieHttpOnly,
  setCookieMaxAge,
  setCookieName,
  setCookiePath,
  setCookieSameSite,
  setCookieSecure,
  setCookieValue,
 )

newtype SessionId = SessionId {unSessionId :: Text}
  deriving stock (Eq, Ord, Show)

data SessionConfig = SessionConfig
  { idleTimeout :: !NominalDiffTime
  , absoluteLifetime :: !NominalDiffTime
  , touchInterval :: !NominalDiffTime
  , secureCookies :: !Bool
  }
  deriving stock (Eq, Show)

defaultSessionConfig :: SessionConfig
defaultSessionConfig =
  SessionConfig
    { idleTimeout = 7200
    , absoluteLifetime = 604800
    , touchInterval = 60
    , secureCookies = False
    }

data FlashBag = FlashBag
  { flashSuccess :: !(Maybe Text)
  , flashNotice :: !(Maybe Text)
  , flashError :: !(Maybe Text)
  , pendingErrors :: !Object
  , oldInput :: !(Map Text Text)
  , intendedUrl :: !(Maybe Text)
  , pendingClearHistory :: !Bool
  }
  deriving stock (Eq, Show)

emptyFlashBag :: FlashBag
emptyFlashBag =
  FlashBag
    { flashSuccess = Nothing
    , flashNotice = Nothing
    , flashError = Nothing
    , pendingErrors = KM.empty
    , oldInput = Map.empty
    , intendedUrl = Nothing
    , pendingClearHistory = False
    }

instance ToJSON FlashBag where
  toJSON bag =
    object
      [ "flashSuccess" .= bag.flashSuccess
      , "flashNotice" .= bag.flashNotice
      , "flashError" .= bag.flashError
      , "pendingErrors" .= bag.pendingErrors
      , "oldInput" .= bag.oldInput
      , "intendedUrl" .= bag.intendedUrl
      , "pendingClearHistory" .= bag.pendingClearHistory
      ]

instance FromJSON FlashBag where
  parseJSON = withObject "FlashBag" $ \o ->
    FlashBag
      <$> o .:? "flashSuccess"
      <*> o .:? "flashNotice"
      <*> o .:? "flashError"
      <*> o .:? "pendingErrors" .!= KM.empty
      <*> o .:? "oldInput" .!= Map.empty
      <*> o .:? "intendedUrl"
      <*> o .:? "pendingClearHistory" .!= False

encodeFlashBagText :: FlashBag -> Text
encodeFlashBagText = TE.decodeUtf8Lenient . LBS.toStrict . encode

decodeFlashBagText :: Text -> FlashBag
decodeFlashBagText raw =
  case eitherDecodeStrict' (TE.encodeUtf8 raw) of
    Right bag -> bag
    Left _ -> emptyFlashBag

clearOneShotFlashes :: FlashBag -> FlashBag
clearOneShotFlashes bag = emptyFlashBag {intendedUrl = bag.intendedUrl}

data SessionRecord = SessionRecord
  { sessionHash :: !TokenHash
  , accountId :: !(Maybe Int64)
  , csrfToken :: !Text
  , flashBag :: !FlashBag
  , ipAddress :: !(Maybe Text)
  , userAgent :: !(Maybe Text)
  , lastActivityAt :: !UTCTime
  , expiresAt :: !UTCTime
  , createdAt :: !UTCTime
  }
  deriving stock (Eq, Show)

{- | Typed exception thrown by external session backends (such as Redis/Valkey)
when the backing store is unreachable. Caught by observability middleware to
return HTTP 503 Service Unavailable rather than fabricating a guest session.
-}
newtype SessionStoreUnavailable = SessionStoreUnavailable
  { sessionUnavailableReason :: Text
  }
  deriving stock (Eq, Show)

instance Exception SessionStoreUnavailable

data SessionStore = SessionStore
  { loadSession :: SessionId -> IO (Maybe SessionRecord)
  , createSession :: Maybe Int64 -> Maybe Text -> Maybe Text -> IO (SessionId, SessionRecord)
  , saveFlash :: SessionId -> (FlashBag -> FlashBag) -> IO ()
  , popFlash :: SessionId -> IO (FlashBag, Text)
  , rotateSession ::
      SessionId ->
      Maybe Int64 ->
      Maybe Text ->
      Maybe Text ->
      IO (SessionId, SessionRecord)
  , bindAccount :: SessionId -> Int64 -> IO ()
  , revokeSession :: SessionId -> IO ()
  , revokeAccountSessions :: Int64 -> Maybe SessionId -> IO Int64
  , pruneExpiredSessions :: IO Int64
  }

data ActiveSessionState = ActiveSessionState
  { activeSessionId :: !SessionId
  , activeCsrfToken :: !Text
  , activeAccountId :: !(Maybe Int64)
  , activeRevoked :: !Bool
  , activeMaterialized :: !Bool
  }
  deriving stock (Eq, Show)

-- | Opaque per-request memoization cache stored in @Wai.vault@ to avoid duplicate session loads.
data RequestSessionCache = RequestSessionCache
  { cachedInitialLookup :: !(IORef (Maybe (Maybe (SessionId, SessionRecord))))
  , cachedPostAuthState :: !(IORef (Maybe Bool))
  }

{-# NOINLINE requestSessionCacheKey #-}
requestSessionCacheKey :: Vault.Key RequestSessionCache
requestSessionCacheKey = unsafePerformIO Vault.newKey

{- | Installs a per-request session lookup cache into @Wai.vault@ so rate
limiting, CSRF verification, request context creation, and security headers
share a single session-store lookup per request without serving stale state
after rotation or revocation.
-}
withRequestSessionMemoization :: Wai.Middleware
withRequestSessionMemoization app req respond =
  case Vault.lookup requestSessionCacheKey (Wai.vault req) of
    Just _ -> app req respond
    Nothing -> do
      initRef <- newIORef Nothing
      authRef <- newIORef Nothing
      let cache =
            RequestSessionCache
              { cachedInitialLookup = initRef
              , cachedPostAuthState = authRef
              }
          req' = req {Wai.vault = Vault.insert requestSessionCacheKey cache (Wai.vault req)}
      app req' respond

-- | Loads the signed request session at most once per request when 'withRequestSessionMemoization' is mounted.
loadRequestSessionMemoized ::
  SessionStore ->
  Secret ByteString ->
  Wai.Request ->
  IO (Maybe (SessionId, SessionRecord))
loadRequestSessionMemoized store secretKey req =
  case Vault.lookup requestSessionCacheKey (Wai.vault req) of
    Just cache -> do
      cached <- readIORef cache.cachedInitialLookup
      case cached of
        Just res -> pure res
        Nothing -> do
          res <- loadFresh
          writeIORef cache.cachedInitialLookup (Just res)
          pure res
    Nothing -> loadFresh
  where
    loadFresh = do
      let cookies = maybe [] parseCookies (lookup hCookie (Wai.requestHeaders req))
          mSid = lookup sessionCookieName cookies >>= verifySessionToken secretKey
      case mSid of
        Nothing -> pure Nothing
        Just sid -> fmap (sid,) <$> store.loadSession sid

-- | Reads the post-handler authentication state recorded by 'SessionHandle' mutations in this request.
lookupRequestPostAuthState :: Wai.Request -> IO (Maybe Bool)
lookupRequestPostAuthState req =
  case Vault.lookup requestSessionCacheKey (Wai.vault req) of
    Nothing -> pure Nothing
    Just cache -> readIORef cache.cachedPostAuthState

recordRequestSessionMutation :: Maybe RequestSessionCache -> Bool -> IO ()
recordRequestSessionMutation Nothing _ = pure ()
recordRequestSessionMutation (Just cache) isAuthed = do
  writeIORef cache.cachedInitialLookup Nothing
  writeIORef cache.cachedPostAuthState (Just isAuthed)

data SessionHandle = SessionHandle
  { activeStateRef :: !(IORef ActiveSessionState)
  , store :: !SessionStore
  , secret :: !(Secret ByteString)
  , errorBag :: !(Maybe Text)
  , requestIp :: !(Maybe Text)
  , requestUserAgent :: !(Maybe Text)
  , sessionConfig :: !SessionConfig
  , requestCache :: !(Maybe RequestSessionCache)
  , encryptHistoryRef :: !(IORef Bool)
  , pendingClearHistoryCookieRef :: !(IORef Bool)
  , incomingClearHistoryCookie :: !Bool
  , consumeClearHistoryCookieRef :: !(IORef Bool)
  }

sessionCookieName, xsrfCookieName, clearHistoryCookieName :: ByteString
sessionCookieName = "haskavel_session"
xsrfCookieName = "XSRF-TOKEN"
clearHistoryCookieName = "haskavel_clear_history"

randomTokenText :: IO Text
randomTokenText = do
  raw <- getRandomBytes 32 :: IO ByteString
  pure (TE.decodeUtf8Lenient (convertToBase Base64URLUnpadded raw))

signSessionToken :: Secret ByteString -> SessionId -> ByteString
signSessionToken secretKey sid =
  let rawSid = TE.encodeUtf8 sid.unSessionId
      sigHex = convertToBase Base16 (hmacGetDigest (hmac (exposeSecret secretKey) rawSid :: HMAC SHA256))
   in convertToBase Base64URLUnpadded (rawSid <> "." <> sigHex)

verifySessionToken :: Secret ByteString -> ByteString -> Maybe SessionId
verifySessionToken secretKey cookieVal =
  case convertFromBase Base64URLUnpadded cookieVal :: Either String ByteString of
    Left _ -> Nothing
    Right decoded ->
      case BS.break (== 0x2E) decoded of
        (rawSid, dotSig)
          | not (BS.null rawSid) && BS.length dotSig > 1 ->
              let expectedSig :: ByteString
                  expectedSig =
                    convertToBase Base16 (hmacGetDigest (hmac (exposeSecret secretKey) rawSid :: HMAC SHA256))
               in if constEq expectedSig (BS.drop 1 dotSig)
                    then Just (SessionId (TE.decodeUtf8Lenient rawSid))
                    else Nothing
        _ -> Nothing

{- | Accepts only safe relative paths starting with a single '/'.
Rejects protocol-relative URLs ("//evil.test"), backslashes ("/\\evil.test"),
control characters, and absolute origins ("https://evil.test").
-}
sanitizeSafeRelativeUrl :: Text -> Maybe Text
sanitizeSafeRelativeUrl raw =
  let candidate = T.strip raw
   in if "/" `T.isPrefixOf` candidate
        && not ("//" `T.isPrefixOf` candidate)
        && not (T.any (\c -> c == '\\' || ord c < 0x20 || ord c == 0x7f) candidate)
        then Just candidate
        else Nothing

{-# NOINLINE readOnlySessionThreadsRef #-}
readOnlySessionThreadsRef :: IORef (Map ThreadId Int)
readOnlySessionThreadsRef = unsafePerformIO (newIORef Map.empty)

{- | Runs an action with session activity-touch writes suppressed on the current
thread so read-only checks (such as SSE revocation polling) verify revocation,
absolute expiry, and idle timeout without refreshing @last_activity_at@ or TTLs.
-}
withReadOnlySessionLoad :: IO a -> IO a
withReadOnlySessionLoad action = do
  tid <- myThreadId
  bracket_
    (atomicModifyIORef' readOnlySessionThreadsRef (\m -> (Map.insertWith (+) tid 1 m, ())))
    ( atomicModifyIORef' readOnlySessionThreadsRef $ \m ->
        (Map.update (\n -> if n <= 1 then Nothing else Just (n - 1)) tid m, ())
    )
    action

-- | Returns True when the current thread is inside 'withReadOnlySessionLoad'.
isReadOnlySessionLoad :: IO Bool
isReadOnlySessionLoad = do
  tid <- myThreadId
  Map.member tid <$> readIORef readOnlySessionThreadsRef

data InMemoryEntry = InMemoryEntry
  { entryRecord :: !SessionRecord
  , entryRevokedAt :: !(Maybe UTCTime)
  }

isEntryActive :: SessionConfig -> UTCTime -> InMemoryEntry -> Bool
isEntryActive cfg now entry =
  case entry.entryRevokedAt of
    Just _ -> False
    Nothing ->
      let rec = entry.entryRecord
          idleCutoff = addUTCTime (negate cfg.idleTimeout) now
       in rec.expiresAt > now && rec.lastActivityAt > idleCutoff

newInMemorySessionStore :: Clock -> SessionConfig -> IO SessionStore
newInMemorySessionStore clock cfg = do
  sessionsVar <- newTVarIO (Map.empty :: Map TokenHash InMemoryEntry)
  pure
    SessionStore
      { loadSession = \sid -> do
          now <- clock.nowUtc
          readOnly <- isReadOnlySessionLoad
          let key = hashTokenSha256 sid.unSessionId
          atomically $ stateTVar sessionsVar $ \m ->
            case Map.lookup key m of
              Just entry
                | isEntryActive cfg now entry ->
                    let rec = entry.entryRecord
                        needsTouch = not readOnly && diffUTCTime now rec.lastActivityAt >= cfg.touchInterval
                        rec' = if needsTouch then rec {lastActivityAt = now} else rec
                        m' = if needsTouch then Map.insert key entry {entryRecord = rec'} m else m
                     in (Just rec', m')
              _ -> (Nothing, m)
      , createSession = \mAcct mIp mUa -> do
          now <- clock.nowUtc
          freshSid <- SessionId <$> randomTokenText
          freshCsrf <- randomTokenText
          let shash = hashTokenSha256 freshSid.unSessionId
              rec =
                SessionRecord
                  { sessionHash = shash
                  , accountId = mAcct
                  , csrfToken = freshCsrf
                  , flashBag = emptyFlashBag
                  , ipAddress = mIp
                  , userAgent = fmap (T.take 512) mUa
                  , lastActivityAt = now
                  , expiresAt = addUTCTime cfg.absoluteLifetime now
                  , createdAt = now
                  }
          atomically $
            modifyTVar'
              sessionsVar
              (Map.insert shash InMemoryEntry {entryRecord = rec, entryRevokedAt = Nothing})
          pure (freshSid, rec)
      , saveFlash = \sid f -> do
          let key = hashTokenSha256 sid.unSessionId
          atomically $
            modifyTVar'
              sessionsVar
              ( Map.adjust
                  ( \e ->
                      case e.entryRevokedAt of
                        Just _ -> e
                        Nothing ->
                          let rec = e.entryRecord
                           in e {entryRecord = rec {flashBag = f rec.flashBag}}
                  )
                  key
              )
      , popFlash = \sid -> do
          let key = hashTokenSha256 sid.unSessionId
          atomically $ stateTVar sessionsVar $ \m ->
            case Map.lookup key m of
              Just e
                | e.entryRevokedAt == Nothing ->
                    let rec = e.entryRecord
                        clearedRec = rec {flashBag = clearOneShotFlashes rec.flashBag}
                     in ((rec.flashBag, rec.csrfToken), Map.insert key e {entryRecord = clearedRec} m)
              _ -> ((emptyFlashBag, ""), m)
      , rotateSession = \oldSid mAcct mIp mUa -> do
          now <- clock.nowUtc
          freshSid <- SessionId <$> randomTokenText
          freshCsrf <- randomTokenText
          let oldKey = hashTokenSha256 oldSid.unSessionId
              newKey = hashTokenSha256 freshSid.unSessionId
          atomically $ stateTVar sessionsVar $ \m ->
            let (inheritedFlash, mRevoked) =
                  case Map.lookup oldKey m of
                    Just e
                      | e.entryRevokedAt == Nothing ->
                          ( e.entryRecord.flashBag
                          , Map.insert oldKey e {entryRevokedAt = Just now} m
                          )
                    _ -> (emptyFlashBag, m)
                newRec =
                  SessionRecord
                    { sessionHash = newKey
                    , accountId = mAcct
                    , csrfToken = freshCsrf
                    , flashBag = inheritedFlash
                    , ipAddress = mIp
                    , userAgent = fmap (T.take 512) mUa
                    , lastActivityAt = now
                    , expiresAt = addUTCTime cfg.absoluteLifetime now
                    , createdAt = now
                    }
                mFinal =
                  Map.insert
                    newKey
                    InMemoryEntry {entryRecord = newRec, entryRevokedAt = Nothing}
                    mRevoked
             in ((freshSid, newRec), mFinal)
      , bindAccount = \sid acctId -> do
          let key = hashTokenSha256 sid.unSessionId
          atomically $
            modifyTVar'
              sessionsVar
              ( Map.adjust
                  ( \e ->
                      case e.entryRevokedAt of
                        Just _ -> e
                        Nothing -> e {entryRecord = e.entryRecord {accountId = Just acctId}}
                  )
                  key
              )
      , revokeSession = \sid -> do
          now <- clock.nowUtc
          let key = hashTokenSha256 sid.unSessionId
          atomically $
            modifyTVar'
              sessionsVar
              ( Map.adjust
                  ( \e ->
                      case e.entryRevokedAt of
                        Just _ -> e
                        Nothing -> e {entryRevokedAt = Just now}
                  )
                  key
              )
      , revokeAccountSessions = \acctId mKeepSid -> do
          now <- clock.nowUtc
          let mKeepHash = fmap (hashTokenSha256 . (.unSessionId)) mKeepSid
          atomically $ stateTVar sessionsVar $ \m ->
            let step (cnt, acc) (k, e) =
                  if e.entryRecord.accountId == Just acctId
                    && e.entryRevokedAt == Nothing
                    && Just k /= mKeepHash
                    then (cnt + 1, Map.insert k e {entryRevokedAt = Just now} acc)
                    else (cnt, Map.insert k e acc)
             in foldl' step (0 :: Int64, Map.empty) (Map.toList m)
      , pruneExpiredSessions = do
          now <- clock.nowUtc
          atomically $ stateTVar sessionsVar $ \m ->
            let (active, expired) = Map.partition (isEntryActive cfg now) m
             in (fromIntegral (Map.size expired), active)
      }

postgresSessionStore :: Pool SqlBackend -> Clock -> SessionConfig -> SessionStore
postgresSessionStore pool clock cfg =
  SessionStore
    { loadSession = \sid -> do
        now <- clock.nowUtc
        readOnly <- isReadOnlySessionLoad
        let shash = hashTokenSha256 sid.unSessionId
            idleCutoff = addUTCTime (negate cfg.idleTimeout) now
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              rows <-
                PG.query
                  conn
                  "SELECT session_hash, account_id, csrf_token, flash_json::text, ip_address, user_agent, last_activity_at, expires_at, created_at \
                  \FROM auth_session \
                  \WHERE session_hash = ? AND revoked_at IS NULL AND expires_at > ? AND last_activity_at > ?"
                  (shash.unTokenHash, now, idleCutoff) ::
                  IO [(Text, Maybe Int64, Text, Text, Maybe Text, Maybe Text, UTCTime, UTCTime, UTCTime)]
              case rows of
                [(h, mAcct, csrf, flashTxt, mIp, mUa, lastAct, expAt, createdAt)] -> do
                  let needsTouch = not readOnly && diffUTCTime now lastAct >= cfg.touchInterval
                  when needsTouch $
                    void $
                      PG.execute
                        conn
                        "UPDATE auth_session SET last_activity_at = ? WHERE session_hash = ? AND revoked_at IS NULL"
                        (now, h)
                  pure $
                    Just
                      SessionRecord
                        { sessionHash = TokenHash h
                        , accountId = mAcct
                        , csrfToken = csrf
                        , flashBag = decodeFlashBagText flashTxt
                        , ipAddress = mIp
                        , userAgent = mUa
                        , lastActivityAt = if needsTouch then now else lastAct
                        , expiresAt = expAt
                        , createdAt = createdAt
                        }
                _ -> pure Nothing
            DbSqlite -> do
              rows <-
                runReaderT
                  ( rawSql
                      "SELECT session_hash, account_id, csrf_token, flash_json, ip_address, user_agent, last_activity_at, expires_at, created_at \
                      \FROM auth_session \
                      \WHERE session_hash = ? AND revoked_at IS NULL AND expires_at > ? AND last_activity_at > ?"
                      [toPersistValue shash.unTokenHash, toPersistValue now, toPersistValue idleCutoff]
                  )
                  backend ::
                  IO
                    [ ( (Single Text, Single (Maybe Int64), Single Text, Single Text, Single (Maybe Text))
                      , (Single (Maybe Text), Single UTCTime, Single UTCTime, Single UTCTime)
                      )
                    ]
              case rows of
                [ ( (Single h, Single mAcct, Single csrf, Single flashTxt, Single mIp)
                    , (Single mUa, Single lastAct, Single expAt, Single createdAt)
                    )
                  ] -> do
                    let needsTouch = not readOnly && diffUTCTime now lastAct >= cfg.touchInterval
                    when needsTouch $
                      runReaderT
                        ( rawExecute
                            "UPDATE auth_session SET last_activity_at = ? WHERE session_hash = ? AND revoked_at IS NULL"
                            [toPersistValue now, toPersistValue h]
                        )
                        backend
                    pure $
                      Just
                        SessionRecord
                          { sessionHash = TokenHash h
                          , accountId = mAcct
                          , csrfToken = csrf
                          , flashBag = decodeFlashBagText flashTxt
                          , ipAddress = mIp
                          , userAgent = mUa
                          , lastActivityAt = if needsTouch then now else lastAct
                          , expiresAt = expAt
                          , createdAt = createdAt
                          }
                _ -> pure Nothing
    , createSession = \mAcct mIp mUa -> do
        now <- clock.nowUtc
        freshSid <- SessionId <$> randomTokenText
        freshCsrf <- randomTokenText
        let shash = hashTokenSha256 freshSid.unSessionId
            expAt = addUTCTime cfg.absoluteLifetime now
            cleanUa = fmap (T.take 512) mUa
            flashTxt = encodeFlashBagText emptyFlashBag
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "INSERT INTO auth_session (session_hash, account_id, csrf_token, flash_json, ip_address, user_agent, last_activity_at, expires_at, created_at) \
                  \VALUES (?, ?, ?, ?::jsonb, ?, ?, ?, ?, ?)"
                  (shash.unTokenHash, mAcct, freshCsrf, flashTxt, mIp, cleanUa, now, expAt, now)
            DbSqlite ->
              runReaderT
                ( rawExecute
                    "INSERT INTO auth_session (session_hash, account_id, csrf_token, flash_json, ip_address, user_agent, last_activity_at, expires_at, created_at) \
                    \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
                    [ toPersistValue shash.unTokenHash
                    , toPersistValue mAcct
                    , toPersistValue freshCsrf
                    , toPersistValue flashTxt
                    , toPersistValue mIp
                    , toPersistValue cleanUa
                    , toPersistValue now
                    , toPersistValue expAt
                    , toPersistValue now
                    ]
                )
                backend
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
    , saveFlash = \sid f -> do
        let shash = hashTokenSha256 sid.unSessionId
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PGTx.withTransaction conn $ do
                rows <-
                  PG.query
                    conn
                    "SELECT flash_json::text FROM auth_session WHERE session_hash = ? AND revoked_at IS NULL FOR UPDATE"
                    (PG.Only shash.unTokenHash) ::
                    IO [PG.Only Text]
                case rows of
                  [PG.Only flashTxt] -> do
                    let updated = f (decodeFlashBagText flashTxt)
                    void $
                      PG.execute
                        conn
                        "UPDATE auth_session SET flash_json = ?::jsonb WHERE session_hash = ?"
                        (encodeFlashBagText updated, shash.unTokenHash)
                  _ -> pure ()
            DbSqlite ->
              withSqliteImmediateTx backend $ do
                rows <-
                  runReaderT
                    ( rawSql
                        "SELECT flash_json FROM auth_session WHERE session_hash = ? AND revoked_at IS NULL"
                        [toPersistValue shash.unTokenHash]
                    )
                    backend ::
                    IO [Single Text]
                case rows of
                  [Single flashTxt] -> do
                    let updated = f (decodeFlashBagText flashTxt)
                    runReaderT
                      ( rawExecute
                          "UPDATE auth_session SET flash_json = ? WHERE session_hash = ?"
                          [toPersistValue (encodeFlashBagText updated), toPersistValue shash.unTokenHash]
                      )
                      backend
                  _ -> pure ()
    , popFlash = \sid -> do
        let shash = hashTokenSha256 sid.unSessionId
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PGTx.withTransaction conn $ do
                rows <-
                  PG.query
                    conn
                    "SELECT flash_json::text, csrf_token FROM auth_session WHERE session_hash = ? AND revoked_at IS NULL FOR UPDATE"
                    (PG.Only shash.unTokenHash) ::
                    IO [(Text, Text)]
                case rows of
                  [(flashTxt, csrf)] -> do
                    let bag = decodeFlashBagText flashTxt
                        cleared = clearOneShotFlashes bag
                    void $
                      PG.execute
                        conn
                        "UPDATE auth_session SET flash_json = ?::jsonb WHERE session_hash = ?"
                        (encodeFlashBagText cleared, shash.unTokenHash)
                    pure (bag, csrf)
                  _ -> pure (emptyFlashBag, "")
            DbSqlite ->
              withSqliteImmediateTx backend $ do
                rows <-
                  runReaderT
                    ( rawSql
                        "SELECT flash_json, csrf_token FROM auth_session WHERE session_hash = ? AND revoked_at IS NULL"
                        [toPersistValue shash.unTokenHash]
                    )
                    backend ::
                    IO [(Single Text, Single Text)]
                case rows of
                  [(Single flashTxt, Single csrf)] -> do
                    let bag = decodeFlashBagText flashTxt
                        cleared = clearOneShotFlashes bag
                    runReaderT
                      ( rawExecute
                          "UPDATE auth_session SET flash_json = ? WHERE session_hash = ?"
                          [toPersistValue (encodeFlashBagText cleared), toPersistValue shash.unTokenHash]
                      )
                      backend
                    pure (bag, csrf)
                  _ -> pure (emptyFlashBag, "")
    , rotateSession = \oldSid mAcct mIp mUa -> do
        now <- clock.nowUtc
        freshSid <- SessionId <$> randomTokenText
        freshCsrf <- randomTokenText
        let oldHash = hashTokenSha256 oldSid.unSessionId
            newHash = hashTokenSha256 freshSid.unSessionId
            expAt = addUTCTime cfg.absoluteLifetime now
            cleanUa = fmap (T.take 512) mUa
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PGTx.withTransaction conn $ do
                oldRows <-
                  PG.query
                    conn
                    "UPDATE auth_session SET revoked_at = ? WHERE session_hash = ? AND revoked_at IS NULL RETURNING flash_json::text"
                    (now, oldHash.unTokenHash) ::
                    IO [PG.Only Text]
                let inheritedFlash =
                      case oldRows of
                        [PG.Only txt] -> decodeFlashBagText txt
                        _ -> emptyFlashBag
                void $
                  PG.execute
                    conn
                    "INSERT INTO auth_session (session_hash, account_id, csrf_token, flash_json, ip_address, user_agent, last_activity_at, expires_at, created_at) \
                    \VALUES (?, ?, ?, ?::jsonb, ?, ?, ?, ?, ?)"
                    ( newHash.unTokenHash
                    , mAcct
                    , freshCsrf
                    , encodeFlashBagText inheritedFlash
                    , mIp
                    , cleanUa
                    , now
                    , expAt
                    , now
                    )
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
            DbSqlite ->
              withSqliteImmediateTx backend $ do
                oldRows <-
                  runReaderT
                    ( rawSql
                        "SELECT flash_json FROM auth_session WHERE session_hash = ? AND revoked_at IS NULL"
                        [toPersistValue oldHash.unTokenHash]
                    )
                    backend ::
                    IO [Single Text]
                inheritedFlash <-
                  case oldRows of
                    [Single txt] -> do
                      revokedCnt <-
                        runReaderT
                          ( rawExecuteCount
                              "UPDATE auth_session SET revoked_at = ? WHERE session_hash = ? AND revoked_at IS NULL"
                              [toPersistValue now, toPersistValue oldHash.unTokenHash]
                          )
                          backend
                      pure (if revokedCnt > 0 then decodeFlashBagText txt else emptyFlashBag)
                    _ -> pure emptyFlashBag
                runReaderT
                  ( rawExecute
                      "INSERT INTO auth_session (session_hash, account_id, csrf_token, flash_json, ip_address, user_agent, last_activity_at, expires_at, created_at) \
                      \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
                      [ toPersistValue newHash.unTokenHash
                      , toPersistValue mAcct
                      , toPersistValue freshCsrf
                      , toPersistValue (encodeFlashBagText inheritedFlash)
                      , toPersistValue mIp
                      , toPersistValue cleanUa
                      , toPersistValue now
                      , toPersistValue expAt
                      , toPersistValue now
                      ]
                  )
                  backend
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
        let shash = hashTokenSha256 sid.unSessionId
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "UPDATE auth_session SET account_id = ? WHERE session_hash = ? AND revoked_at IS NULL"
                  (acctId, shash.unTokenHash)
            DbSqlite ->
              runReaderT
                ( rawExecute
                    "UPDATE auth_session SET account_id = ? WHERE session_hash = ? AND revoked_at IS NULL"
                    [toPersistValue acctId, toPersistValue shash.unTokenHash]
                )
                backend
    , revokeSession = \sid -> do
        now <- clock.nowUtc
        let shash = hashTokenSha256 sid.unSessionId
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              void $
                PG.execute
                  conn
                  "UPDATE auth_session SET revoked_at = ? WHERE session_hash = ? AND revoked_at IS NULL"
                  (now, shash.unTokenHash)
            DbSqlite ->
              runReaderT
                ( rawExecute
                    "UPDATE auth_session SET revoked_at = ? WHERE session_hash = ? AND revoked_at IS NULL"
                    [toPersistValue now, toPersistValue shash.unTokenHash]
                )
                backend
    , revokeAccountSessions = \acctId mKeepSid -> do
        now <- clock.nowUtc
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              case mKeepSid of
                Nothing ->
                  PG.execute
                    conn
                    "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL"
                    (now, acctId)
                Just keepSid ->
                  let keepHash = (hashTokenSha256 keepSid.unSessionId).unTokenHash
                   in PG.execute
                        conn
                        "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL AND session_hash <> ?"
                        (now, acctId, keepHash)
            DbSqlite ->
              case mKeepSid of
                Nothing ->
                  runReaderT
                    ( rawExecuteCount
                        "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL"
                        [toPersistValue now, toPersistValue acctId]
                    )
                    backend
                Just keepSid ->
                  let keepHash = (hashTokenSha256 keepSid.unSessionId).unTokenHash
                   in runReaderT
                        ( rawExecuteCount
                            "UPDATE auth_session SET revoked_at = ? WHERE account_id = ? AND revoked_at IS NULL AND session_hash <> ?"
                            [toPersistValue now, toPersistValue acctId, toPersistValue keepHash]
                        )
                        backend
    , pruneExpiredSessions = do
        now <- clock.nowUtc
        let idleCutoff = addUTCTime (negate cfg.idleTimeout) now
        withBackend $ \backend ->
          case sqlBackendDialect backend of
            DbPostgres -> do
              conn <- extractSimpleConn backend
              PG.execute
                conn
                "DELETE FROM auth_session WHERE expires_at <= ? OR last_activity_at <= ? OR revoked_at IS NOT NULL"
                (now, idleCutoff)
            DbSqlite ->
              runReaderT
                ( rawExecuteCount
                    "DELETE FROM auth_session WHERE expires_at <= ? OR last_activity_at <= ? OR revoked_at IS NOT NULL"
                    [toPersistValue now, toPersistValue idleCutoff]
                )
                backend
    }
  where
    withBackend :: (SqlBackend -> IO a) -> IO a
    withBackend = withResource pool

    withSqliteImmediateTx :: SqlBackend -> IO a -> IO a
    withSqliteImmediateTx backend action = mask $ \restore -> do
      runReaderT (rawExecute "BEGIN IMMEDIATE" []) backend
      res <- try @SomeException (restore action)
      case res of
        Left ex -> do
          _ <- try @SomeException (runReaderT (rawExecute "ROLLBACK" []) backend)
          throwIO ex
        Right val -> do
          runReaderT (rawExecute "COMMIT" []) backend
          pure val

resolveOrInitSession ::
  SessionStore ->
  Secret ByteString ->
  SessionConfig ->
  Maybe Text ->
  Wai.Request ->
  IO (SessionHandle, Text)
resolveOrInitSession store secretKey cfg mClientIp req = do
  let hdrs = Wai.requestHeaders req
      mBag = lookup "X-Inertia-Error-Bag" hdrs >>= sanitizeErrorBag . TE.decodeUtf8Lenient
      mUa = fmap (T.take 512 . TE.decodeUtf8Lenient) (lookup hUserAgent hdrs)
      mCache = Vault.lookup requestSessionCacheKey (Wai.vault req)
  existing <- loadRequestSessionMemoized store secretKey req
  (activeSid, rec) <- case existing of
    Just pair -> pure pair
    Nothing -> store.createSession Nothing mClientIp mUa
  case mCache of
    Just cache -> writeIORef cache.cachedPostAuthState (Just (maybe False (const True) rec.accountId))
    Nothing -> pure ()
  stateRef <-
    newIORef
      ActiveSessionState
        { activeSessionId = activeSid
        , activeCsrfToken = rec.csrfToken
        , activeAccountId = rec.accountId
        , activeRevoked = False
        , activeMaterialized = True
        }
  let cookies = maybe [] parseCookies (lookup hCookie hdrs)
      hasClearCookie = lookup clearHistoryCookieName cookies == Just "1"
  encRef <- newIORef False
  pendClearCookieRef <- newIORef False
  consumeClearCookieRef <- newIORef False
  let handle =
        SessionHandle
          { activeStateRef = stateRef
          , store = store
          , secret = secretKey
          , errorBag = mBag
          , requestIp = mClientIp
          , requestUserAgent = mUa
          , sessionConfig = cfg
          , requestCache = mCache
          , encryptHistoryRef = encRef
          , pendingClearHistoryCookieRef = pendClearCookieRef
          , incomingClearHistoryCookie = hasClearCookie
          , consumeClearHistoryCookieRef = consumeClearCookieRef
          }
  pure (handle, rec.csrfToken)

{- | Resolves an existing session cookie without creating a new row in the
session store until a handler accesses flash state, rotates the session, or
emits session cookies.
-}
resolveSessionLazy ::
  SessionStore ->
  Secret ByteString ->
  SessionConfig ->
  Maybe Text ->
  Wai.Request ->
  IO (SessionHandle, Text)
resolveSessionLazy store secretKey cfg mClientIp req = do
  let hdrs = Wai.requestHeaders req
      mBag = lookup "X-Inertia-Error-Bag" hdrs >>= sanitizeErrorBag . TE.decodeUtf8Lenient
      mUa = fmap (T.take 512 . TE.decodeUtf8Lenient) (lookup hUserAgent hdrs)
      mCache = Vault.lookup requestSessionCacheKey (Wai.vault req)
  existing <- loadRequestSessionMemoized store secretKey req
  let initState =
        case existing of
          Just (activeSid, rec) ->
            ActiveSessionState
              { activeSessionId = activeSid
              , activeCsrfToken = rec.csrfToken
              , activeAccountId = rec.accountId
              , activeRevoked = False
              , activeMaterialized = True
              }
          Nothing ->
            ActiveSessionState
              { activeSessionId = SessionId ""
              , activeCsrfToken = ""
              , activeAccountId = Nothing
              , activeRevoked = False
              , activeMaterialized = False
              }
  case mCache of
    Just cache -> writeIORef cache.cachedPostAuthState (Just (maybe False (const True) initState.activeAccountId))
    Nothing -> pure ()
  stateRef <- newIORef initState
  let cookies = maybe [] parseCookies (lookup hCookie hdrs)
      hasClearCookie = lookup clearHistoryCookieName cookies == Just "1"
  encRef <- newIORef False
  pendClearCookieRef <- newIORef False
  consumeClearCookieRef <- newIORef False
  let handle =
        SessionHandle
          { activeStateRef = stateRef
          , store = store
          , secret = secretKey
          , errorBag = mBag
          , requestIp = mClientIp
          , requestUserAgent = mUa
          , sessionConfig = cfg
          , requestCache = mCache
          , encryptHistoryRef = encRef
          , pendingClearHistoryCookieRef = pendClearCookieRef
          , incomingClearHistoryCookie = hasClearCookie
          , consumeClearHistoryCookieRef = consumeClearCookieRef
          }
  pure (handle, initState.activeCsrfToken)

isSessionMaterialized :: SessionHandle -> IO Bool
isSessionMaterialized sh = (.activeMaterialized) <$> readIORef sh.activeStateRef

ensureSessionMaterialized :: SessionHandle -> IO ActiveSessionState
ensureSessionMaterialized sh = do
  st <- readIORef sh.activeStateRef
  if st.activeMaterialized || st.activeRevoked
    then pure st
    else do
      (sid, rec) <- sh.store.createSession Nothing sh.requestIp sh.requestUserAgent
      let nextState =
            ActiveSessionState
              { activeSessionId = sid
              , activeCsrfToken = rec.csrfToken
              , activeAccountId = rec.accountId
              , activeRevoked = False
              , activeMaterialized = True
              }
      writeIORef sh.activeStateRef nextState
      pure nextState

currentSessionState :: SessionHandle -> IO ActiveSessionState
currentSessionState sh = readIORef sh.activeStateRef

rotateHandleSession :: SessionHandle -> Maybe Int64 -> IO ActiveSessionState
rotateHandleSession sh mAcct = do
  prev <- readIORef sh.activeStateRef
  (newSid, newRec) <-
    if prev.activeMaterialized && not prev.activeRevoked
      then sh.store.rotateSession prev.activeSessionId mAcct sh.requestIp sh.requestUserAgent
      else sh.store.createSession mAcct sh.requestIp sh.requestUserAgent
  let nextState =
        ActiveSessionState
          { activeSessionId = newSid
          , activeCsrfToken = newRec.csrfToken
          , activeAccountId = newRec.accountId
          , activeRevoked = False
          , activeMaterialized = True
          }
  writeIORef sh.activeStateRef nextState
  recordRequestSessionMutation sh.requestCache (maybe False (const True) nextState.activeAccountId)
  pure nextState

bindHandleAccount :: SessionHandle -> Int64 -> IO ()
bindHandleAccount sh acctId = do
  st <- ensureSessionMaterialized sh
  sh.store.bindAccount st.activeSessionId acctId
  writeIORef sh.activeStateRef st {activeAccountId = Just acctId}
  recordRequestSessionMutation sh.requestCache True

revokeHandleSession :: SessionHandle -> IO ()
revokeHandleSession sh = do
  st <- readIORef sh.activeStateRef
  when st.activeMaterialized $ do
    mRec <- sh.store.loadSession st.activeSessionId
    case mRec of
      Just rec
        | rec.flashBag.pendingClearHistory ->
            writeIORef sh.pendingClearHistoryCookieRef True
      _ -> pure ()
    sh.store.revokeSession st.activeSessionId
  writeIORef sh.activeStateRef st {activeAccountId = Nothing, activeRevoked = True}
  recordRequestSessionMutation sh.requestCache False

revokeAccountSessionsFromHandle :: SessionHandle -> Int64 -> Maybe SessionId -> IO Int64
revokeAccountSessionsFromHandle sh acctId mKeepSid =
  sh.store.revokeAccountSessions acctId mKeepSid

sanitizeErrorBag :: Text -> Maybe Text
sanitizeErrorBag raw =
  let trimmed = T.strip raw
   in if not (T.null trimmed) && T.all isAllowedBagChar trimmed
        then Just trimmed
        else Nothing
  where
    isAllowedBagChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '-' || c == '_'

verifyCsrfConstantTime :: Text -> Text -> Bool
verifyCsrfConstantTime expected provided =
  let e = TE.encodeUtf8 expected
   in not (BS.null e) && constEq e (TE.encodeUtf8 provided)

checkRequestCsrf :: SessionHandle -> Wai.Request -> IO Bool
checkRequestCsrf sh req = checkRequestOrFormCsrf sh req Nothing

checkRequestOrFormCsrf :: SessionHandle -> Wai.Request -> Maybe Text -> IO Bool
checkRequestOrFormCsrf sh req mFormToken = do
  let hdrs = Wai.requestHeaders req
      mHeaderToken =
        case lookup "X-XSRF-TOKEN" hdrs of
          Just v -> Just (TE.decodeUtf8Lenient (urlDecode False v))
          Nothing -> TE.decodeUtf8Lenient <$> lookup "X-CSRF-Token" hdrs
      mProvided =
        case mHeaderToken of
          Just tok -> Just tok
          Nothing -> mFormToken
  st <- readIORef sh.activeStateRef
  if st.activeRevoked || not st.activeMaterialized
    then pure False
    else do
      mRec <- sh.store.loadSession st.activeSessionId
      pure $ case (mRec, mProvided) of
        (Just rec, Just provided) -> verifyCsrfConstantTime rec.csrfToken provided
        _ -> False

modifyFlashBag :: SessionHandle -> (FlashBag -> FlashBag) -> IO ()
modifyFlashBag sh f = do
  st <- ensureSessionMaterialized sh
  sh.store.saveFlash st.activeSessionId f

putFlashErrors :: SessionHandle -> Map Text Text -> IO ()
putFlashErrors sh fieldErrs =
  let flatObj = KM.fromList [(Key.fromText k, String v) | (k, v) <- Map.toList fieldErrs]
      scopedObj = case sh.errorBag of
        Just bag | not (BS.null (TE.encodeUtf8 bag)) -> KM.singleton (Key.fromText bag) (Object flatObj)
        _ -> flatObj
   in modifyFlashBag sh (\bag -> bag {pendingErrors = scopedObj})

putFlashSuccess :: SessionHandle -> Text -> IO ()
putFlashSuccess sh msg =
  modifyFlashBag sh (\bag -> bag {flashSuccess = Just msg, pendingErrors = KM.empty})

putFlashNotice :: SessionHandle -> Text -> IO ()
putFlashNotice sh msg =
  modifyFlashBag sh (\bag -> bag {flashNotice = Just msg})

putFlashError :: SessionHandle -> Text -> IO ()
putFlashError sh msg =
  modifyFlashBag sh (\bag -> bag {flashError = Just msg})

{- | Filter out sensitive field keys (passwords, secrets, tokens, card details)
before storing form input in session flash state.
-}
stripSecretInputKeys :: Map Text Text -> Map Text Text
stripSecretInputKeys =
  Map.filterWithKey (\k _ -> not (isSecretFieldName k))
  where
    isSecretFieldName key =
      let lower = T.toLower (T.strip key)
       in lower == "_method"
            || any
              (`T.isInfixOf` lower)
              [ "password"
              , "secret"
              , "token"
              , "csrf"
              , "session_id"
              , "sessionid"
              , "private_key"
              , "cvv"
              , "cvc"
              , "card_number"
              , "credit_card"
              , "api_key"
              , "authorization"
              ]

putFlashOldInput :: SessionHandle -> Map Text Text -> IO ()
putFlashOldInput sh inputMap =
  let sanitized = stripSecretInputKeys inputMap
   in modifyFlashBag sh (\bag -> bag {oldInput = sanitized})

{- | Schedules Inertia v3 @clearHistory: true@ for the current or next redirected
GET response. On live sessions this persists inside 'FlashBag'; on revoked
sessions (such as @POST /logout@ after 'revokeHandleSession') it emits a
one-shot @HttpOnly@ cookie so the post-logout @303 -> GET@ receives
@clearHistory: true@ while still expiring @haskavel_session@ with @Max-Age=0@.
-}
putFlashClearHistory :: SessionHandle -> IO ()
putFlashClearHistory sh = do
  st <- readIORef sh.activeStateRef
  if st.activeRevoked
    then writeIORef sh.pendingClearHistoryCookieRef True
    else modifyFlashBag sh (\bag -> bag {pendingClearHistory = True})

-- | Enables Inertia v3 @encryptHistory: true@ for the current response.
markEncryptHistoryHandle :: SessionHandle -> IO ()
markEncryptHistoryHandle sh = writeIORef sh.encryptHistoryRef True

-- | Reads whether 'markEncryptHistoryHandle' was enabled on this request.
readEncryptHistoryHandle :: SessionHandle -> IO Bool
readEncryptHistoryHandle sh = readIORef sh.encryptHistoryRef

putIntendedUrl :: SessionHandle -> Text -> IO ()
putIntendedUrl sh rawUrl =
  case sanitizeSafeRelativeUrl rawUrl of
    Nothing -> pure ()
    Just safeUrl -> modifyFlashBag sh (\bag -> bag {intendedUrl = Just safeUrl})

popIntendedUrl :: SessionHandle -> IO (Maybe Text)
popIntendedUrl sh = do
  st <- readIORef sh.activeStateRef
  if not st.activeMaterialized || st.activeRevoked
    then pure Nothing
    else do
      mRec <- sh.store.loadSession st.activeSessionId
      let mTarget = mRec >>= (.flashBag.intendedUrl) >>= sanitizeSafeRelativeUrl
      sh.store.saveFlash st.activeSessionId (\bag -> bag {intendedUrl = Nothing})
      pure mTarget

{- | Non-destructive read of pending flash state and CSRF token (used for HEAD
requests so prefetchers and probes do not clear one-shot flashes).
-}
peekFlashBag :: SessionHandle -> IO (FlashBag, Text)
peekFlashBag sh = do
  st <- readIORef sh.activeStateRef
  let withIncomingClear b =
        if sh.incomingClearHistoryCookie
          then b {pendingClearHistory = True}
          else b
  if not st.activeMaterialized || st.activeRevoked
    then pure (withIncomingClear emptyFlashBag, st.activeCsrfToken)
    else do
      mRec <- sh.store.loadSession st.activeSessionId
      case mRec of
        Nothing -> pure (withIncomingClear emptyFlashBag, st.activeCsrfToken)
        Just rec ->
          let effectiveCsrf = if T.null rec.csrfToken then st.activeCsrfToken else rec.csrfToken
           in pure (withIncomingClear rec.flashBag, effectiveCsrf)

popFlashBag :: SessionHandle -> IO (FlashBag, Text)
popFlashBag sh = do
  st <- ensureSessionMaterialized sh
  (bag, csrf) <- sh.store.popFlash st.activeSessionId
  let effectiveCsrf = if T.null csrf then st.activeCsrfToken else csrf
  if sh.incomingClearHistoryCookie
    then do
      writeIORef sh.consumeClearHistoryCookieRef True
      pure (bag {pendingClearHistory = True}, effectiveCsrf)
    else pure (bag, effectiveCsrf)

popFlashAndErrors :: SessionHandle -> IO (Value, Value, Text)
popFlashAndErrors sh = do
  (bag, csrf) <- popFlashBag sh
  let flashVal =
        object
          [ "success" .= bag.flashSuccess
          , "notice" .= bag.flashNotice
          , "error" .= bag.flashError
          , "oldInput" .= bag.oldInput
          ]
  pure (Object bag.pendingErrors, flashVal, csrf)

sessionSetCookieHeaders :: Bool -> Secret ByteString -> SessionId -> Text -> [Header]
sessionSetCookieHeaders isSecure secretKey sid csrf =
  sessionSetCookieHeadersWithMaxAge isSecure defaultSessionConfig.absoluteLifetime secretKey sid csrf

sessionSetCookieHeadersWithMaxAge ::
  Bool -> NominalDiffTime -> Secret ByteString -> SessionId -> Text -> [Header]
sessionSetCookieHeadersWithMaxAge isSecure maxAgeSecs secretKey sid csrf =
  [ ("Set-Cookie", mkCookie sessionCookieName (signSessionToken secretKey sid) True)
  , ("Set-Cookie", mkCookie xsrfCookieName (TE.encodeUtf8 csrf) False)
  ]
  where
    maxAgeDiff = secondsToDiffTime (max 1 (round maxAgeSecs))
    mkCookie name val httpOnly =
      LBS.toStrict . Builder.toLazyByteString . renderSetCookie $
        defaultSetCookie
          { setCookieName = name
          , setCookieValue = val
          , setCookiePath = Just "/"
          , setCookieMaxAge = Just maxAgeDiff
          , setCookieHttpOnly = httpOnly
          , setCookieSameSite = Just sameSiteLax
          , setCookieSecure = isSecure
          }

clearedSessionCookieHeaders :: Bool -> [Header]
clearedSessionCookieHeaders isSecure =
  [ ("Set-Cookie", mkExpired sessionCookieName True)
  , ("Set-Cookie", mkExpired xsrfCookieName False)
  ]
  where
    mkExpired name httpOnly =
      LBS.toStrict . Builder.toLazyByteString . renderSetCookie $
        defaultSetCookie
          { setCookieName = name
          , setCookieValue = ""
          , setCookiePath = Just "/"
          , setCookieMaxAge = Just 0
          , setCookieHttpOnly = httpOnly
          , setCookieSameSite = Just sameSiteLax
          , setCookieSecure = isSecure
          }

clearHistorySetCookieHeaders :: Bool -> SessionHandle -> IO [Header]
clearHistorySetCookieHeaders effectiveSecure sh = do
  shouldEmit <- readIORef sh.pendingClearHistoryCookieRef
  shouldClear <- readIORef sh.consumeClearHistoryCookieRef
  let mkCookie val maxAge =
        ( "Set-Cookie"
        , LBS.toStrict . Builder.toLazyByteString . renderSetCookie $
            defaultSetCookie
              { setCookieName = clearHistoryCookieName
              , setCookieValue = val
              , setCookiePath = Just "/"
              , setCookieMaxAge = Just maxAge
              , setCookieHttpOnly = True
              , setCookieSameSite = Just sameSiteLax
              , setCookieSecure = effectiveSecure
              }
        )
  pure $
    if shouldEmit
      then [mkCookie "1" 60]
      else if shouldClear then [mkCookie "" 0] else []

sessionSetCookieHeadersFromHandle :: Bool -> SessionHandle -> IO [Header]
sessionSetCookieHeadersFromHandle isSecure sh = do
  st0 <- readIORef sh.activeStateRef
  let effectiveSecure = isSecure || sh.sessionConfig.secureCookies
  clearHdrs <- clearHistorySetCookieHeaders effectiveSecure sh
  if st0.activeRevoked
    then pure (clearedSessionCookieHeaders effectiveSecure <> clearHdrs)
    else do
      st <- ensureSessionMaterialized sh
      pure
        ( sessionSetCookieHeadersWithMaxAge
            effectiveSecure
            sh.sessionConfig.absoluteLifetime
            sh.secret
            st.activeSessionId
            st.activeCsrfToken
            <> clearHdrs
        )

sessionSetCookieHeadersIfMaterialized :: Bool -> SessionHandle -> IO [Header]
sessionSetCookieHeadersIfMaterialized isSecure sh = do
  st <- readIORef sh.activeStateRef
  let effectiveSecure = isSecure || sh.sessionConfig.secureCookies
  clearHdrs <- clearHistorySetCookieHeaders effectiveSecure sh
  if st.activeRevoked
    then pure (clearedSessionCookieHeaders effectiveSecure <> clearHdrs)
    else
      if st.activeMaterialized
        then
          pure
            ( sessionSetCookieHeadersWithMaxAge
                effectiveSecure
                sh.sessionConfig.absoluteLifetime
                sh.secret
                st.activeSessionId
                st.activeCsrfToken
                <> clearHdrs
            )
        else pure clearHdrs
