{- |
Module      : Haskavel.Broadcast
Description : Stream-safe multiplexed SSE channels, Inertia 3.11 liveProps wire envelopes, and PostgreSQL LISTEN/NOTIFY broadcasting.
License     : MIT

Provides typed public and private broadcast channels aligned with
@\@inertiajs/core 3.11.0@ @liveProps@, fail-closed async 'AppM' channel
authorization, periodic session revocation enforcement on open private SSE
streams, a dedicated PostgreSQL 16 @LISTEN/NOTIFY@ broker outside the
@SqlBackend@ pool, and a pluggable 'BroadcastTransport' seam for external
adapters such as Valkey/Redis Pub/Sub.
-}
module Haskavel.Broadcast (
  -- * Channel and message types
  ChannelType (..),
  channelTypeText,
  parseChannelType,
  Channel (..),
  mkChannel,
  channelWireKey,
  parseChannelWireKey,
  BroadcastMessage (..),
  encodeBroadcastEnvelopeBytes,
  decodeBroadcastEnvelopeBytes,
  formatSseEvent,
  formatSseComment,
  hXSocketId,
  requestSocketId,

  -- * Configuration and startup validation
  BroadcastDriverMode (..),
  BroadcastConfig (..),
  defaultBroadcastConfig,
  parseBroadcastConfigForMode,
  BroadcastError (..),

  -- * Pluggable transport and broker runtime
  BroadcastTransport (..),
  StreamEvent (..),
  LocalSubscriber,
  BroadcastBroker (..),
  pgNotifyChannelName,
  defaultMaxBroadcastPayloadBytes,
  acquireBroadcastBroker,
  newBroadcastBrokerFromTransport,
  newInMemoryBroadcastBroker,
  newPgNotifyBroadcastBroker,
  closeBroadcastBroker,
  pgNotifyListenerPid,
  publishBroadcast,
  broadcastTx,
  subscribeBrokerChannel,
  subscribeBrokerResync,
  triggerBrokerResync,

  -- * Fail-closed async channel authorization registry
  ChannelAuthorizer,
  ChannelAuthRule (..),
  ChannelAuthDecision (..),
  ChannelRegistry (..),
  emptyChannelRegistry,
  registerPublicChannel,
  registerPrivateChannel,
  authorizeChannelRequest,

  -- * Multiplexed SSE WAI sub-application (mountSubApp)
  BroadcastStreamConfig (..),
  defaultBroadcastStreamConfig,
  broadcastStreamWaiApp,
  broadcastStreamMount,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, cancel, race)
import Control.Concurrent.STM (
  STM,
  TBQueue,
  TVar,
  atomically,
  flushTBQueue,
  isEmptyTBQueue,
  isFullTBQueue,
  modifyTVar',
  newTBQueueIO,
  newTVarIO,
  orElse,
  readTVar,
  readTVarIO,
  registerDelay,
  retry,
  tryReadTBQueue,
  writeTBQueue,
  writeTVar,
 )
import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  bracket,
  finally,
  fromException,
  mask,
  onException,
  throwIO,
  try,
 )
import Control.Monad (unless, void, when)
import Control.Monad.Reader (ReaderT (..))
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
  (.:),
  (.:?),
  (.=),
 )
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum)
import Data.Foldable (forM_, traverse_)
import Data.Int (Int64)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Pool (defaultPoolConfig, destroyAllResources, newPool, withResource)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import Database.PostgreSQL.Simple qualified as PG
import Database.PostgreSQL.Simple.Notification qualified as PGNotif
import Haskavel.Auth (Principal (..), isAuthenticated)
import Haskavel.Auth.Policy (PolicyError (..))
import Haskavel.Cache (CacheBackendScope (..))
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource (..),
  ConfigSourceKind (..),
  CoreConfig (..),
  DbDialect (..),
 )
import Haskavel.Config.Secret (DatabaseUrl, exposeDatabaseUrl)
import Haskavel.Core.App (AppEnv (..), AppM, runAppM, sessionConfigFromCore)
import Haskavel.Core.Lifecycle (
  ResourceScope,
  ShutdownHandle,
  acquireInScope,
  isShuttingDown,
  raceWithDeadline,
  waitForShutdown,
 )
import Haskavel.Data.Tx (TxM)
import Haskavel.Data.Tx.Internal (
  TxBackendHandle (..),
  TxEnv (..),
  TxM (..),
  registerTxPostCommitHook,
 )
import Haskavel.Extension (MountedWai)
import Haskavel.Observability (scrubSecretsText)
import Haskavel.Routing (mountWai)
import Haskavel.Services (LogLevel (..), Logger, logWithLevel, noopLogger)
import Haskavel.Web.Security (defaultSecretAuditConfig)
import Haskavel.Web.Session (
  ActiveSessionState (..),
  SessionId (..),
  SessionRecord (..),
  SessionStore (..),
  SessionStoreUnavailable (..),
  currentSessionState,
  resolveSessionLazy,
  withReadOnlySessionLoad,
 )
import Network.HTTP.Types (
  HeaderName,
  hContentType,
  methodGet,
  status200,
  status400,
  status401,
  status403,
  status404,
  status405,
  status503,
 )
import Network.Wai qualified as Wai
import Text.Read (readMaybe)

-- * Channel and message types

-- | Supported v1 broadcast channel visibilities aligned with @\@inertiajs/core 3.11.0@.
data ChannelType
  = PublicChannel
  | PrivateChannel
  deriving stock (Eq, Ord, Show)

channelTypeText :: ChannelType -> Text
channelTypeText PublicChannel = "public"
channelTypeText PrivateChannel = "private"

parseChannelType :: Text -> Either Text ChannelType
parseChannelType raw =
  case T.toLower (T.strip raw) of
    "public" -> Right PublicChannel
    "private" -> Right PrivateChannel
    other -> Left ("Unsupported broadcast channel type: " <> other)

instance ToJSON ChannelType where
  toJSON = toJSON . channelTypeText

instance FromJSON ChannelType where
  parseJSON v = do
    raw <- parseJSON v
    either (fail . T.unpack) pure (parseChannelType raw)

-- | Typed broadcast channel pairing visibility with an unprefixed ASCII channel name.
data Channel = Channel
  { channelType :: !ChannelType
  , channelName :: !Text
  }
  deriving stock (Eq, Ord, Show)

isValidChannelChar :: Char -> Bool
isValidChannelChar c = isAlphaNum c || c == '.' || c == '-' || c == '_'

-- | Validates and constructs a typed broadcast 'Channel'.
mkChannel :: ChannelType -> Text -> Either Text Channel
mkChannel cType rawName =
  let clean = T.strip rawName
   in if T.null clean || T.length clean > 128 || not (T.all isValidChannelChar clean)
        then Left ("Invalid broadcast channel name: " <> rawName)
        else Right Channel {channelType = cType, channelName = clean}

-- | Wire key representation: @public:\<name\>@ or @private:\<name\>@.
channelWireKey :: Channel -> Text
channelWireKey ch = channelTypeText ch.channelType <> ":" <> ch.channelName

parseChannelWireKey :: Text -> Either Text Channel
parseChannelWireKey raw =
  case T.breakOn ":" (T.strip raw) of
    (typePart, rest)
      | not (T.null rest) -> do
          cType <- parseChannelType typePart
          mkChannel cType (T.drop 1 rest)
    _ -> Left ("Expected <type>:<name> channel key, got: " <> raw)

instance ToJSON Channel where
  toJSON ch =
    object
      [ "name" .= ch.channelName
      , "type" .= ch.channelType
      ]

instance FromJSON Channel where
  parseJSON = withObject "Channel" $ \o -> do
    cType <- o .: "type"
    cName <- o .: "name"
    either (fail . T.unpack) pure (mkChannel cType cName)

{- | Broadcast message serialized onto SSE frames with the reserved
@__inertia@ envelope expected by @\@inertiajs/core 3.11.0@ @LiveChannelTransport@.
-}
data BroadcastMessage = BroadcastMessage
  { broadcastChannel :: !Channel
  , broadcastEvent :: !Text
  , broadcastProps :: !(Maybe Object)
  , broadcastPayload :: !(Maybe Value)
  , broadcastExcludeSocketId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

instance ToJSON BroadcastMessage where
  toJSON msg =
    let inertiaFields =
          ("event" .= msg.broadcastEvent)
            : ["props" .= p | Just p <- [msg.broadcastProps]]
              <> ["socketId" .= sid | Just sid <- [msg.broadcastExcludeSocketId]]
        topFields =
          [ "channel" .= msg.broadcastChannel
          , "__inertia" .= object inertiaFields
          ]
            <> ["payload" .= pl | Just pl <- [msg.broadcastPayload]]
     in object topFields

instance FromJSON BroadcastMessage where
  parseJSON = withObject "BroadcastMessage" $ \o -> do
    ch <- o .: "channel"
    inertiaObj <- o .: "__inertia"
    ev <- inertiaObj .: "event"
    mProps <- inertiaObj .:? "props"
    mSocket <- inertiaObj .:? "socketId"
    mPayload <- o .:? "payload"
    pure
      BroadcastMessage
        { broadcastChannel = ch
        , broadcastEvent = ev
        , broadcastProps = mProps
        , broadcastPayload = mPayload
        , broadcastExcludeSocketId = mSocket
        }

encodeBroadcastEnvelopeBytes :: BroadcastMessage -> ByteString
encodeBroadcastEnvelopeBytes = LBS.toStrict . encode

decodeBroadcastEnvelopeBytes :: ByteString -> Either Text BroadcastMessage
decodeBroadcastEnvelopeBytes raw =
  case eitherDecodeStrict' raw of
    Left err -> Left (T.pack err)
    Right msg -> Right msg

-- | Header sent by Inertia 3.11 clients so @toOthers@ broadcasts exclude the originating tab.
hXSocketId :: HeaderName
hXSocketId = "X-Socket-Id"

-- | Extracts a sanitized non-empty @X-Socket-Id@ header from a WAI request.
requestSocketId :: Wai.Request -> Maybe Text
requestSocketId req = do
  raw <- lookup hXSocketId (Wai.requestHeaders req)
  let txt = T.strip (TE.decodeUtf8Lenient raw)
  if T.null txt || T.length txt > 128 || T.any (\c -> c == '\r' || c == '\n') txt
    then Nothing
    else Just txt

-- | Formats one SSE event frame (@event:@ + @data:@ lines terminated by a blank line).
formatSseEvent :: Text -> ByteString -> Builder
formatSseEvent eventName dataBytes =
  let safeEvent = T.filter (\c -> c /= '\r' && c /= '\n') eventName
      dataLines = BS.split 10 (BS.filter (/= 13) dataBytes)
      renderLine ln = Builder.byteString "data: " <> Builder.byteString ln <> Builder.char7 '\n'
   in Builder.byteString "event: "
        <> Builder.byteString (TE.encodeUtf8 safeEvent)
        <> Builder.char7 '\n'
        <> mconcat (map renderLine dataLines)
        <> Builder.char7 '\n'

-- | Formats an SSE heartbeat comment line (@: \<comment\>\\n\\n@).
formatSseComment :: Text -> Builder
formatSseComment commentTxt =
  let safe = T.filter (\c -> c /= '\r' && c /= '\n') commentTxt
   in Builder.byteString ": " <> Builder.byteString (TE.encodeUtf8 safe) <> Builder.byteString "\n\n"

-- * Configuration and startup validation

data BroadcastDriverMode
  = BroadcastInMemory
  | BroadcastPgNotify
  | BroadcastExternal !Text
  deriving stock (Eq, Show)

data BroadcastConfig = BroadcastConfig
  { broadcastDriver :: !BroadcastDriverMode
  , broadcastHeartbeatInterval :: !NominalDiffTime
  , broadcastRevocationCheckInterval :: !NominalDiffTime
  , broadcastAuthTimeout :: !NominalDiffTime
  , broadcastMaxPayloadBytes :: !Int
  , broadcastSubscriberQueueSize :: !Int
  , broadcastRetryMs :: !Int
  }
  deriving stock (Eq, Show)

-- | Default 7 KiB payload ceiling safely below PostgreSQL's 8000-byte NOTIFY limit.
defaultMaxBroadcastPayloadBytes :: Int
defaultMaxBroadcastPayloadBytes = 7168

defaultBroadcastConfig :: AppEnvMode -> DbDialect -> BroadcastConfig
defaultBroadcastConfig mode dialect =
  BroadcastConfig
    { broadcastDriver =
        if mode == Production && dialect == DbPostgres
          then BroadcastPgNotify
          else BroadcastInMemory
    , broadcastHeartbeatInterval = 15
    , broadcastRevocationCheckInterval = 30
    , broadcastAuthTimeout = 3
    , broadcastMaxPayloadBytes = defaultMaxBroadcastPayloadBytes
    , broadcastSubscriberQueueSize = 128
    , broadcastRetryMs = 3000
    }

data BroadcastError
  = BroadcastPayloadTooLarge !Int !Int
  | BroadcastPgBouncerUnsupported !Text
  | BroadcastDriverUnsupported !Text
  | BroadcastTransportError !Text
  deriving stock (Eq, Show)

instance Exception BroadcastError

parseBroadcastConfigForMode ::
  AppEnvMode ->
  DbDialect ->
  ConfigSource ->
  Either [ConfigError] BroadcastConfig
parseBroadcastConfigForMode mode dialect src =
  let defaults = defaultBroadcastConfig mode dialect
      allowLocalInProd =
        case src.lookupConfigKey "ALLOW_LOCAL_STATE_IN_PRODUCTION" of
          Just (_, raw) -> T.toLower (T.strip raw) `elem` ["true", "1", "yes"]
          Nothing -> False
      eDriver =
        case src.lookupConfigKey "BROADCAST_DRIVER" of
          Nothing ->
            if mode == Production && defaults.broadcastDriver == BroadcastInMemory && not allowLocalInProd
              then
                Left
                  [ ConfigError
                      { errKind = UnsafeProductionDefault
                      , errKey = "BROADCAST_DRIVER"
                      , errSource = SourceDefault
                      , errExpected = "pgnotify or redis in Production"
                      , errMessage =
                          "Default BROADCAST_DRIVER=memory is rejected in Production unless ALLOW_LOCAL_STATE_IN_PRODUCTION=true"
                      , errRedacted = False
                      }
                  ]
              else Right defaults.broadcastDriver
          Just (kind, raw) ->
            case T.toLower (T.strip raw) of
              "memory" ->
                if mode == Production && not allowLocalInProd
                  then
                    Left
                      [ ConfigError
                          { errKind = InvalidEnvValue
                          , errKey = "BROADCAST_DRIVER"
                          , errSource = kind
                          , errExpected = "pgnotify or redis in Production"
                          , errMessage =
                              "BROADCAST_DRIVER=memory is rejected in Production unless ALLOW_LOCAL_STATE_IN_PRODUCTION=true"
                          , errRedacted = False
                          }
                      ]
                  else Right BroadcastInMemory
              "pgnotify" ->
                if dialect == DbSqlite
                  then
                    Left
                      [ ConfigError
                          { errKind = InvalidEnvValue
                          , errKey = "BROADCAST_DRIVER"
                          , errSource = kind
                          , errExpected = "memory (or redis) when DB_CONNECTION=sqlite"
                          , errMessage =
                              "BROADCAST_DRIVER=pgnotify requires PostgreSQL 16 and is not supported on SQLite"
                          , errRedacted = False
                          }
                      ]
                  else Right BroadcastPgNotify
              "redis" -> Right (BroadcastExternal "redis")
              other ->
                Left
                  [ ConfigError
                      { errKind = InvalidEnvValue
                      , errKey = "BROADCAST_DRIVER"
                      , errSource = kind
                      , errExpected = "memory, pgnotify, or redis"
                      , errMessage = "Unsupported BROADCAST_DRIVER value: " <> other
                      , errRedacted = False
                      }
                  ]
      parseBoundedInt key fallback lo hi =
        case src.lookupConfigKey key of
          Nothing -> Right fallback
          Just (kind, raw) ->
            case readMaybe @Int (T.unpack (T.strip raw)) of
              Just n | n >= lo && n <= hi -> Right n
              _ ->
                Left
                  [ ConfigError
                      { errKind = InvalidEnvValue
                      , errKey = key
                      , errSource = kind
                      , errExpected = "integer in [" <> T.pack (show lo) <> ", " <> T.pack (show hi) <> "]"
                      , errMessage = "Out-of-range or non-integer broadcast configuration value"
                      , errRedacted = False
                      }
                  ]
      eHb = parseBoundedInt "BROADCAST_HEARTBEAT_SECONDS" 15 1 15
      eRev = parseBoundedInt "BROADCAST_REVOCATION_CHECK_SECONDS" 30 1 30
      eAuthMs = parseBoundedInt "BROADCAST_AUTH_TIMEOUT_MS" 3000 50 30000
      eMaxBytes =
        parseBoundedInt
          "BROADCAST_MAX_PAYLOAD_BYTES"
          defaultMaxBroadcastPayloadBytes
          256
          defaultMaxBroadcastPayloadBytes
      errs =
        either id (const []) eDriver
          <> either id (const []) eHb
          <> either id (const []) eRev
          <> either id (const []) eAuthMs
          <> either id (const []) eMaxBytes
   in case (eDriver, eHb, eRev, eAuthMs, eMaxBytes) of
        (Right drv, Right hb, Right rev, Right authMs, Right maxB)
          | null errs ->
              Right
                defaults
                  { broadcastDriver = drv
                  , broadcastHeartbeatInterval = fromIntegral hb
                  , broadcastRevocationCheckInterval = fromIntegral rev
                  , broadcastAuthTimeout = fromIntegral authMs / 1000
                  , broadcastMaxPayloadBytes = maxB
                  }
        _ -> Left errs

-- * Pluggable transport and broker runtime

-- | Dedicated PostgreSQL LISTEN/NOTIFY channel used by Haskavel broadcasting.
pgNotifyChannelName :: Text
pgNotifyChannelName = "haskavel_broadcast"

-- | Pluggable pub/sub transport seam implemented by InMemory, PostgreSQL LISTEN/NOTIFY, and Valkey Pub/Sub.
data BroadcastTransport = BroadcastTransport
  { transportScope :: !CacheBackendScope
  , transportPublish :: BroadcastMessage -> IO ()
  , transportSubscribe :: (BroadcastMessage -> IO ()) -> IO (IO ())
  , transportOnResync :: IO () -> IO (IO ())
  , transportSupportsNativePgNotify :: !Bool
  }

data StreamEvent
  = StreamMessage !BroadcastMessage
  | StreamResync
  deriving stock (Eq, Show)

data LocalSubscriber = LocalSubscriber
  { subChannels :: !(Set Channel)
  , subSocketId :: !(Maybe Text)
  , subQueue :: !(TBQueue StreamEvent)
  }

data BroadcastBroker = BroadcastBroker
  { brokerTransport :: !BroadcastTransport
  , brokerMaxPayloadBytes :: !Int
  , brokerLogger :: !Logger
  , brokerSubscribersVar :: !(TVar (Map Word64 LocalSubscriber))
  , brokerResyncVar :: !(TVar (Map Word64 (IO ())))
  , brokerNextIdVar :: !(TVar Word64)
  , brokerUnsubscribeTransport :: !(IO ())
  , brokerClose :: !(IO ())
  , brokerListenerPid :: !(IO (Maybe Int))
  }

nextSubId :: TVar Word64 -> IO Word64
nextSubId var =
  atomically $ do
    n <- readTVar var
    let !n' = n + 1
    writeTVar var n'
    pure n'

tryEnqueueBounded :: TBQueue StreamEvent -> StreamEvent -> STM ()
tryEnqueueBounded q ev = do
  full <- isFullTBQueue q
  if full
    then do
      _ <- tryReadTBQueue q
      writeTBQueue q StreamResync
    else writeTBQueue q ev

dispatchToLocalSubscribers :: TVar (Map Word64 LocalSubscriber) -> BroadcastMessage -> IO ()
dispatchToLocalSubscribers subsVar msg =
  atomically $ do
    subs <- readTVar subsVar
    forM_ (Map.elems subs) $ \sub ->
      when (Set.member msg.broadcastChannel sub.subChannels) $
        when (msg.broadcastExcludeSocketId /= sub.subSocketId || msg.broadcastExcludeSocketId == Nothing) $
          tryEnqueueBounded sub.subQueue (StreamMessage msg)

dispatchResyncToLocalSubscribers ::
  TVar (Map Word64 LocalSubscriber) ->
  TVar (Map Word64 (IO ())) ->
  IO ()
dispatchResyncToLocalSubscribers subsVar resyncVar = do
  atomically $ do
    subs <- readTVar subsVar
    forM_ (Map.elems subs) $ \sub ->
      tryEnqueueBounded sub.subQueue StreamResync
  cbs <- Map.elems <$> readTVarIO resyncVar
  forM_ cbs $ \cb -> do
    res <- try @SomeException cb
    case res of
      Left ex
        | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
        | otherwise -> pure ()
      Right () -> pure ()

-- | Wraps any 'BroadcastTransport' in a local fan-out 'BroadcastBroker'.
newBroadcastBrokerFromTransport :: Logger -> Int -> BroadcastTransport -> IO BroadcastBroker
newBroadcastBrokerFromTransport logger maxPayloadBytes transport = do
  subsVar <- newTVarIO Map.empty
  resyncVar <- newTVarIO Map.empty
  nextIdVar <- newTVarIO 0
  unsubMsg <- transport.transportSubscribe (dispatchToLocalSubscribers subsVar)
  unsubResync <-
    transport.transportOnResync (dispatchResyncToLocalSubscribers subsVar resyncVar)
      `onException` unsubMsg
  let unsubAll = do
        _ <- trySync unsubResync
        _ <- trySync unsubMsg
        pure ()
  pure
    BroadcastBroker
      { brokerTransport = transport
      , brokerMaxPayloadBytes = max 256 (min defaultMaxBroadcastPayloadBytes maxPayloadBytes)
      , brokerLogger = logger
      , brokerSubscribersVar = subsVar
      , brokerResyncVar = resyncVar
      , brokerNextIdVar = nextIdVar
      , brokerUnsubscribeTransport = unsubAll
      , brokerClose = unsubAll
      , brokerListenerPid = pure Nothing
      }

-- | Acquires a 'BroadcastBroker' from any 'BroadcastTransport' and binds teardown to 'ResourceScope'.
acquireBroadcastBroker :: ResourceScope -> Logger -> Int -> BroadcastTransport -> IO BroadcastBroker
acquireBroadcastBroker scope logger maxPayloadBytes transport =
  acquireInScope
    scope
    "broadcast-broker"
    (newBroadcastBrokerFromTransport logger maxPayloadBytes transport)
    closeBroadcastBroker

-- | Process-local in-memory 'BroadcastBroker' for development, tests, and single-node SQLite.
newInMemoryBroadcastBroker :: IO BroadcastBroker
newInMemoryBroadcastBroker = do
  msgListenersVar <- newTVarIO (Map.empty :: Map Word64 (BroadcastMessage -> IO ()))
  resyncListenersVar <- newTVarIO (Map.empty :: Map Word64 (IO ()))
  idVar <- newTVarIO 0
  let transport =
        BroadcastTransport
          { transportScope = LocalProcessOnly
          , transportPublish = \msg -> do
              cbs <- Map.elems <$> readTVarIO msgListenersVar
              forM_ cbs $ \cb -> cb msg
          , transportSubscribe = \cb -> do
              lid <- nextSubId idVar
              atomically (modifyTVar' msgListenersVar (Map.insert lid cb))
              pure (atomically (modifyTVar' msgListenersVar (Map.delete lid)))
          , transportOnResync = \cb -> do
              lid <- nextSubId idVar
              atomically (modifyTVar' resyncListenersVar (Map.insert lid cb))
              pure (atomically (modifyTVar' resyncListenersVar (Map.delete lid)))
          , transportSupportsNativePgNotify = False
          }
  newBroadcastBrokerFromTransport noopLogger defaultMaxBroadcastPayloadBytes transport

closeBroadcastBroker :: BroadcastBroker -> IO ()
closeBroadcastBroker broker = broker.brokerClose

pgNotifyListenerPid :: BroadcastBroker -> IO (Maybe Int)
pgNotifyListenerPid broker = broker.brokerListenerPid

-- | Checks whether a PostgreSQL connection URL explicitly indicates PgBouncer transaction pooling.
hasPgBouncerTransactionUrlHint :: ByteString -> Bool
hasPgBouncerTransactionUrlHint rawUrl =
  let lower = T.toLower (TE.decodeUtf8Lenient rawUrl)
   in "pgbouncer=true" `T.isInfixOf` lower
        || "pool_mode=transaction" `T.isInfixOf` lower

connectDedicatedPgListener :: ByteString -> IO (PG.Connection, Int)
connectDedicatedPgListener rawUrl = do
  when (hasPgBouncerTransactionUrlHint rawUrl) $
    throwIO
      ( BroadcastPgBouncerUnsupported
          "PgBouncer transaction pooling is incompatible with PostgreSQL LISTEN/NOTIFY; connect BROADCAST_DRIVER=pgnotify directly to PostgreSQL or use session pooling / Valkey Pub/Sub."
      )
  conn <- PG.connectPostgreSQL rawUrl
  res <-
    try @SomeException $ do
      -- Probe LISTEN support and verify session state persists across statements (catches PgBouncer transaction mode).
      _ <- PG.execute_ conn "LISTEN haskavel_broadcast"
      chans <- PG.query_ conn "SELECT pg_listening_channels()" :: IO [PG.Only Text]
      unless (PG.Only pgNotifyChannelName `elem` chans) $
        throwIO
          ( BroadcastPgBouncerUnsupported
              "PostgreSQL LISTEN session state did not persist (likely PgBouncer transaction pooling); use a direct PostgreSQL connection or Valkey Pub/Sub."
          )
      pid <- PGNotif.getBackendPID conn
      pure (conn, fromIntegral pid)
  case res of
    Right pair -> pure pair
    Left ex -> do
      _ <- trySync (PG.close conn)
      throwIO ex

{- | Acquires a PostgreSQL 16 @LISTEN/NOTIFY@ 'BroadcastBroker' backed by a dedicated
@postgresql-simple@ connection outside the persistent @Pool SqlBackend@.
Automatically reconnects with bounded exponential backoff when the listener
backend terminates, re-issues @LISTEN haskavel_broadcast@, and triggers resync
events for all active SSE subscribers.
-}
newPgNotifyBroadcastBroker ::
  ResourceScope ->
  DatabaseUrl ->
  Logger ->
  IO BroadcastBroker
newPgNotifyBroadcastBroker scope dbUrl logger = do
  let rawUrl = exposeDatabaseUrl dbUrl
  closedVar <- newTVarIO False
  msgListenersVar <- newTVarIO (Map.empty :: Map Word64 (BroadcastMessage -> IO ()))
  resyncListenersVar <- newTVarIO (Map.empty :: Map Word64 (IO ()))
  idVar <- newTVarIO 0
  connVar <- newTVarIO (Nothing :: Maybe PG.Connection)
  pidVar <- newTVarIO (Nothing :: Maybe Int)

  let deliverNotification notif =
        when (notif.notificationChannel == TE.encodeUtf8 pgNotifyChannelName) $
          case decodeBroadcastEnvelopeBytes notif.notificationData of
            Left err ->
              logWithLevel
                logger
                LogWarn
                Nothing
                "broadcast.pgnotify.decode_error"
                (Map.fromList [("reason", toJSON err)])
            Right msg -> do
              cbs <- Map.elems <$> readTVarIO msgListenersVar
              forM_ cbs $ \cb -> cb msg

      fireResync = do
        cbs <- Map.elems <$> readTVarIO resyncListenersVar
        forM_ cbs $ \cb -> do
          res <- try @SomeException cb
          case res of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> pure ()
            Right () -> pure ()

      closeCurrentConn = do
        mConn <- atomically $ do
          c <- readTVar connVar
          writeTVar connVar Nothing
          writeTVar pidVar Nothing
          pure c
        traverse_ (void . trySync . PG.close) mConn

      listenLoop :: PG.Connection -> IO ()
      listenLoop conn = do
        closed <- readTVarIO closedVar
        unless closed $ do
          notif <- PGNotif.getNotification conn
          deliverNotification notif
          listenLoop conn

      reconnectAndListen :: Int -> IO ()
      reconnectAndListen backoffUs = do
        closed <- readTVarIO closedVar
        unless closed $ do
          mConn <- readTVarIO connVar
          case mConn of
            Just conn -> do
              outcome <- try @SomeException (listenLoop conn)
              case outcome of
                Right () -> pure ()
                Left ex
                  | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                  | otherwise -> do
                      closeCurrentConn
                      stillClosed <- readTVarIO closedVar
                      unless stillClosed $ do
                        logWithLevel
                          logger
                          LogWarn
                          Nothing
                          "broadcast.pgnotify.reconnecting"
                          ( Map.fromList
                              [ ("backoffMs", toJSON (backoffUs `div` 1000))
                              , ("reason", toJSON (T.pack (show ex)))
                              ]
                          )
                        threadDelay backoffUs
                        reconnectAndListen (min 2_000_000 (backoffUs * 2))
            Nothing -> do
              connRes <-
                mask $ \restore -> do
                  res <- try @SomeException (restore (connectDedicatedPgListener rawUrl))
                  case res of
                    Right (freshConn, freshPid) -> do
                      installed <- atomically $ do
                        isClosed <- readTVar closedVar
                        if isClosed
                          then pure False
                          else do
                            writeTVar connVar (Just freshConn)
                            writeTVar pidVar (Just freshPid)
                            pure True
                      if installed
                        then pure (Right (Just freshPid))
                        else do
                          void (trySync (PG.close freshConn))
                          pure (Right Nothing)
                    Left ex -> pure (Left ex)
              case connRes of
                Right Nothing -> pure ()
                Right (Just freshPid) -> do
                  logWithLevel
                    logger
                    LogInfo
                    Nothing
                    "broadcast.pgnotify.reconnected"
                    (Map.fromList [("backendPid", toJSON freshPid)])
                  fireResync
                  reconnectAndListen 50_000
                Left ex
                  | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
                  | otherwise -> do
                      stillClosed <- readTVarIO closedVar
                      unless stillClosed $ do
                        logWithLevel
                          logger
                          LogWarn
                          Nothing
                          "broadcast.pgnotify.reconnect_failed"
                          ( Map.fromList
                              [ ("backoffMs", toJSON (backoffUs `div` 1000))
                              , ("reason", toJSON (T.pack (show ex)))
                              ]
                          )
                        threadDelay backoffUs
                        reconnectAndListen (min 2_000_000 (backoffUs * 2))

  workerAsync <-
    mask $ \restore -> do
      (initialConn, initialPid) <- restore (connectDedicatedPgListener rawUrl)
      atomically $ do
        writeTVar connVar (Just initialConn)
        writeTVar pidVar (Just initialPid)
      acquireInScope
        scope
        "broadcast-pgnotify-listener"
        (async (finally (reconnectAndListen 50_000) closeCurrentConn))
        (\a -> atomically (writeTVar closedVar True) >> cancel a >> closeCurrentConn)
        `onException` closeCurrentConn

  pubPool <-
    acquireInScope
      scope
      "broadcast-pgnotify-publisher-pool"
      (newPool (defaultPoolConfig (PG.connectPostgreSQL rawUrl) (void . trySync . PG.close) 60 4))
      destroyAllResources

  let publishOnce :: Text -> IO ()
      publishOnce payloadTxt =
        withResource pubPool $ \pubConn ->
          void
            ( PG.query
                pubConn
                "SELECT pg_notify(?, ?)"
                (pgNotifyChannelName, payloadTxt) ::
                IO [PG.Only ()]
            )

      publishViaPg :: BroadcastMessage -> IO ()
      publishViaPg msg = do
        let payloadBytes = encodeBroadcastEnvelopeBytes msg
            payloadTxt = TE.decodeUtf8Lenient payloadBytes
        res <- trySync (publishOnce payloadTxt)
        case res of
          Right () -> pure ()
          Left _ -> publishOnce payloadTxt

      transport =
        BroadcastTransport
          { transportScope = SharedPostgres
          , transportPublish = publishViaPg
          , transportSubscribe = \cb -> do
              lid <- nextSubId idVar
              atomically (modifyTVar' msgListenersVar (Map.insert lid cb))
              pure (atomically (modifyTVar' msgListenersVar (Map.delete lid)))
          , transportOnResync = \cb -> do
              lid <- nextSubId idVar
              atomically (modifyTVar' resyncListenersVar (Map.insert lid cb))
              pure (atomically (modifyTVar' resyncListenersVar (Map.delete lid)))
          , transportSupportsNativePgNotify = True
          }

  baseBroker <-
    newBroadcastBrokerFromTransport logger defaultMaxBroadcastPayloadBytes transport
      `onException` (atomically (writeTVar closedVar True) >> cancel workerAsync >> closeCurrentConn)
  let fullClose = do
        atomically (writeTVar closedVar True)
        baseBroker.brokerUnsubscribeTransport
        cancel workerAsync
        closeCurrentConn
        destroyAllResources pubPool
  pure
    baseBroker
      { brokerClose = fullClose
      , brokerListenerPid = readTVarIO pidVar
      }

validateBroadcastSize :: BroadcastBroker -> BroadcastMessage -> IO ByteString
validateBroadcastSize broker msg = do
  let encoded = encodeBroadcastEnvelopeBytes msg
      len = BS.length encoded
  when (len > broker.brokerMaxPayloadBytes) $
    throwIO (BroadcastPayloadTooLarge len broker.brokerMaxPayloadBytes)
  pure encoded

-- | Immediately publishes a broadcast message through the broker's transport (validating payload size).
publishBroadcast :: BroadcastBroker -> BroadcastMessage -> IO ()
publishBroadcast broker msg = do
  _ <- validateBroadcastSize broker msg
  broker.brokerTransport.transportPublish msg

{- | Atomically broadcasts a message scoped to 'TxM':
* When backed by PostgreSQL @LISTEN/NOTIFY@ on a PostgreSQL transaction, calls
  @SELECT pg_notify('haskavel_broadcast', ?)@ directly inside the SQL
  transaction so PostgreSQL delivers it atomically only on @COMMIT@.
* On in-memory, SQLite, or external (Valkey) transports, registers a post-commit
  hook that publishes strictly after @COMMIT@ succeeds and discards it on
  transaction or savepoint rollback.
-}
broadcastTx :: BroadcastBroker -> BroadcastMessage -> TxM ()
broadcastTx broker msg = do
  TxM . ReaderT $ \env -> do
    encoded <- validateBroadcastSize broker msg
    case (env.backendHandle, broker.brokerTransport.transportSupportsNativePgNotify) of
      (TxPostgres pgConn, True) -> do
        let payloadTxt = TE.decodeUtf8Lenient encoded
        void
          ( PG.query
              pgConn
              "SELECT pg_notify(?, ?)"
              (pgNotifyChannelName, payloadTxt) ::
              IO [PG.Only ()]
          )
      _ -> pure ()
  TxM . ReaderT $ \env ->
    case (env.backendHandle, broker.brokerTransport.transportSupportsNativePgNotify) of
      (TxPostgres _, True) -> pure ()
      _ ->
        runReaderT
          ( registerTxPostCommitHook $ do
              res <- trySync (broker.brokerTransport.transportPublish msg)
              case res of
                Right () -> pure ()
                Left ex ->
                  logWithLevel
                    broker.brokerLogger
                    LogWarn
                    Nothing
                    "broadcast.post_commit.publish_failed"
                    (Map.fromList [("reason", toJSON (T.pack (show ex)))])
          ).unTxM
          env

-- | Subscribes a bounded callback to one or more channels on a local 'BroadcastBroker'.
subscribeBrokerChannel ::
  BroadcastBroker ->
  Set Channel ->
  Maybe Text ->
  Int ->
  IO (TBQueue StreamEvent, IO ())
subscribeBrokerChannel broker chans mSocketId queueCap = do
  q <- newTBQueueIO (fromIntegral (max 8 queueCap))
  sid <- nextSubId broker.brokerNextIdVar
  let sub =
        LocalSubscriber
          { subChannels = chans
          , subSocketId = mSocketId
          , subQueue = q
          }
  atomically (modifyTVar' broker.brokerSubscribersVar (Map.insert sid sub))
  pure (q, atomically (modifyTVar' broker.brokerSubscribersVar (Map.delete sid)))

-- | Registers a callback invoked whenever the underlying broadcast transport reconnects.
subscribeBrokerResync :: BroadcastBroker -> IO () -> IO (IO ())
subscribeBrokerResync broker cb = do
  sid <- nextSubId broker.brokerNextIdVar
  atomically (modifyTVar' broker.brokerResyncVar (Map.insert sid cb))
  pure (atomically (modifyTVar' broker.brokerResyncVar (Map.delete sid)))

-- | Explicitly triggers a resync cycle across all active SSE clients (used by adapters and tests).
triggerBrokerResync :: BroadcastBroker -> IO ()
triggerBrokerResync broker =
  dispatchResyncToLocalSubscribers broker.brokerSubscribersVar broker.brokerResyncVar

-- * Fail-closed async channel authorization registry

-- | Async @AppM@ channel authorizer supporting PostgreSQL/SQLite membership checks.
type ChannelAuthorizer = Principal -> Channel -> AppM (Either PolicyError ())

data ChannelAuthRule = ChannelAuthRule
  { ruleChannelType :: !ChannelType
  , ruleMatchesName :: Text -> Bool
  , ruleAuthorize :: ChannelAuthorizer
  }

newtype ChannelRegistry = ChannelRegistry
  { registryRules :: [ChannelAuthRule]
  }

emptyChannelRegistry :: ChannelRegistry
emptyChannelRegistry = ChannelRegistry {registryRules = []}

registerPublicChannel :: (Text -> Bool) -> ChannelRegistry -> ChannelRegistry
registerPublicChannel matches reg =
  reg
    { registryRules =
        reg.registryRules
          <> [ ChannelAuthRule
                 { ruleChannelType = PublicChannel
                 , ruleMatchesName = matches
                 , ruleAuthorize = \_ _ -> pure (Right ())
                 }
             ]
    }

registerPrivateChannel ::
  (Text -> Bool) ->
  ChannelAuthorizer ->
  ChannelRegistry ->
  ChannelRegistry
registerPrivateChannel matches authFn reg =
  reg
    { registryRules =
        reg.registryRules
          <> [ ChannelAuthRule
                 { ruleChannelType = PrivateChannel
                 , ruleMatchesName = matches
                 , ruleAuthorize = authFn
                 }
             ]
    }

data ChannelAuthDecision
  = ChannelAllowed
  | ChannelUnauthenticated !Text
  | ChannelForbidden !Text
  | ChannelAuthUnavailable !Text
  deriving stock (Eq, Show)

-- | Fail-closed authorization check for a single channel against 'ChannelRegistry'.
authorizeChannelRequest ::
  ChannelRegistry ->
  AppEnv ->
  NominalDiffTime ->
  Maybe Principal ->
  Channel ->
  IO ChannelAuthDecision
authorizeChannelRequest registry env authTimeout mPrincipal ch =
  case find
    (\r -> r.ruleChannelType == ch.channelType && r.ruleMatchesName ch.channelName)
    registry.registryRules of
    Nothing -> pure (ChannelForbidden ("Unregistered channel: " <> channelWireKey ch))
    Just rule ->
      case ch.channelType of
        PublicChannel -> pure ChannelAllowed
        PrivateChannel ->
          case mPrincipal of
            Nothing -> pure (ChannelUnauthenticated "Authentication required for private channel.")
            Just p
              | not (isAuthenticated p) ->
                  pure (ChannelUnauthenticated "Authentication required for private channel.")
              | otherwise -> do
                  outcome <- trySync (raceWithDeadline authTimeout (runAppM env (rule.ruleAuthorize p ch)))
                  case outcome of
                    Left _ -> pure (ChannelAuthUnavailable "Channel authorization failed.")
                    Right Nothing -> pure (ChannelAuthUnavailable "Channel authorization timed out.")
                    Right (Just (Right ())) -> pure ChannelAllowed
                    Right (Just (Left _)) -> pure (ChannelForbidden "Channel authorization denied.")

-- * Multiplexed SSE WAI sub-application

data BroadcastStreamConfig = BroadcastStreamConfig
  { streamBroker :: !BroadcastBroker
  , streamRegistry :: !ChannelRegistry
  , streamAppEnv :: !AppEnv
  , streamConfig :: !BroadcastConfig
  , streamShutdown :: !ShutdownHandle
  , streamMountPath :: ![Text]
  }

defaultBroadcastStreamConfig ::
  BroadcastBroker ->
  ChannelRegistry ->
  AppEnv ->
  BroadcastConfig ->
  BroadcastStreamConfig
defaultBroadcastStreamConfig broker registry env cfg =
  BroadcastStreamConfig
    { streamBroker = broker
    , streamRegistry = registry
    , streamAppEnv = env
    , streamConfig = cfg
    , streamShutdown = env.shutdown
    , streamMountPath = ["broadcasting", "stream"]
    }

mintSocketId :: IO Text
mintSocketId = do
  raw <- getRandomBytes 16 :: IO ByteString
  pure ("sock_" <> TE.decodeUtf8 (convertToBase Base16 raw))

parseChannelsQuery :: Wai.Request -> Either Text [Text]
parseChannelsQuery req =
  let rawParams =
        [ TE.decodeUtf8Lenient val
        | (k, Just val) <- Wai.queryString req
        , k == "channels" || k == "channel"
        ]
      parts =
        filter (not . T.null)
          . map T.strip
          . concatMap (T.splitOn ",")
          $ rawParams
   in if null parts
        then Left "Missing required channels query parameter."
        else
          if length parts > 32
            then Left "Too many channels requested on one SSE stream (max 32)."
            else Right parts

querySocketId :: Wai.Request -> Maybe Text
querySocketId req =
  case requestSocketId req of
    Just sid -> Just sid
    Nothing ->
      case [TE.decodeUtf8Lenient val | (k, Just val) <- Wai.queryString req, k == "socketId"] of
        (raw : _) ->
          let clean = T.strip raw
           in if T.null clean || T.length clean > 128 || T.any (\c -> c == '\r' || c == '\n') clean
                then Nothing
                else Just clean
        [] -> Nothing

jsonErrorResponse :: Wai.Request -> (Int, Text) -> Wai.Response
jsonErrorResponse _ (code, msg) =
  let st =
        case code of
          400 -> status400
          401 -> status401
          403 -> status403
          404 -> status404
          405 -> status405
          _ -> status503
   in Wai.responseLBS
        st
        [ (hContentType, "application/json; charset=utf-8")
        , ("Cache-Control", "no-store")
        ]
        (encode (object ["error" .= msg]))

resolveStreamSessionAndPrincipal ::
  AppEnv ->
  Wai.Request ->
  IO (Either Text (Maybe (ActiveSessionState, Maybe Int64, Maybe Principal)))
resolveStreamSessionAndPrincipal env req = do
  outcome <- try @SomeException $ do
    (sessHandle, _csrf) <-
      resolveSessionLazy
        env.sessionStore
        env.config.sessionSecret
        (sessionConfigFromCore env.config)
        Nothing
        req
    st <- currentSessionState sessHandle
    case st.activeAccountId of
      Nothing -> pure (Just (st, Nothing, Nothing))
      Just acctId -> do
        mPrincipal <- env.principalLoader acctId
        let mPrincipalWithSid =
              fmap (\p -> p {principalSessionId = Just st.activeSessionId.unSessionId}) mPrincipal
        pure (Just (st, Just acctId, mPrincipalWithSid))
  case outcome of
    Right r -> pure (Right r)
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | Just (SessionStoreUnavailable reason) <- fromException ex -> pure (Left reason)
      | otherwise -> pure (Left "Session resolution failed.")

nominalToMicros :: NominalDiffTime -> Int
nominalToMicros dt =
  let us :: Integer
      us = ceiling (toRational dt * 1_000_000)
   in fromInteger (max 10_000 (min (toInteger (maxBound :: Int)) us))

{- | Multiplexed Server-Sent Events WAI application mounted via 'mountSubApp'.
Validates every requested channel fail-closed, emits strict SSE headers without
permissive CORS, sends periodic heartbeats @<= 15s@, re-validates private
sessions @<= 30s@ (closing with @event: revoked@ on logout/revocation), and
drains immediately on 'ShutdownHandle'.
-}
broadcastStreamWaiApp :: BroadcastStreamConfig -> Wai.Application
broadcastStreamWaiApp scfg req respond
  | not (null (Wai.pathInfo req)) =
      respond (jsonErrorResponse req (404, "Not found."))
  | Wai.requestMethod req /= methodGet =
      respond (jsonErrorResponse req (405, "Method not allowed."))
  | otherwise = do
      draining <- isShuttingDown scfg.streamShutdown
      if draining
        then respond (jsonErrorResponse req (503, "Server is shutting down."))
        else case parseChannelsQuery req of
          Left errTxt -> respond (jsonErrorResponse req (400, errTxt))
          Right rawKeys ->
            case traverse parseChannelWireKey rawKeys of
              Left badChan -> respond (jsonErrorResponse req (403, badChan))
              Right channels -> do
                let hasPrivate = any (\c -> c.channelType == PrivateChannel) channels
                sessRes <-
                  if hasPrivate
                    then resolveStreamSessionAndPrincipal scfg.streamAppEnv req
                    else pure (Right Nothing)
                case sessRes of
                  Left internalReason -> do
                    let scrubbed = scrubSecretsText (defaultSecretAuditConfig scfg.streamAppEnv.config) internalReason
                    logWithLevel
                      scfg.streamAppEnv.logger
                      LogWarn
                      Nothing
                      "broadcast.sse.session_store_unavailable"
                      (Map.singleton "reason" (toJSON scrubbed))
                    respond (jsonErrorResponse req (503, "Session store temporarily unavailable."))
                  Right mSessInfo -> do
                    let mPrincipal = mSessInfo >>= (\(_, _, mp) -> mp)
                        mPrivateCheck =
                          case mSessInfo of
                            Just (st, Just acctId, _) -> Just (st.activeSessionId, acctId)
                            _ -> Nothing
                    decisions <-
                      traverse
                        ( authorizeChannelRequest
                            scfg.streamRegistry
                            scfg.streamAppEnv
                            scfg.streamConfig.broadcastAuthTimeout
                            mPrincipal
                        )
                        channels
                    case firstNonAllowed decisions of
                      Just (ChannelUnauthenticated msg) -> respond (jsonErrorResponse req (401, msg))
                      Just (ChannelForbidden msg) -> respond (jsonErrorResponse req (403, msg))
                      Just (ChannelAuthUnavailable msg) -> respond (jsonErrorResponse req (503, msg))
                      Just ChannelAllowed -> pure (error "unreachable")
                      Nothing -> do
                        sockId <- maybe mintSocketId pure (querySocketId req)
                        let chanSet = Set.fromList channels
                            sseHeaders =
                              [ (hContentType, "text/event-stream; charset=utf-8")
                              , ("Cache-Control", "no-cache, no-transform")
                              , ("X-Accel-Buffering", "no")
                              , ("Connection", "keep-alive")
                              ]
                        respond $
                          Wai.responseStream status200 sseHeaders $ \send flush ->
                            bracket
                              ( subscribeBrokerChannel
                                  scfg.streamBroker
                                  chanSet
                                  (Just sockId)
                                  scfg.streamConfig.broadcastSubscriberQueueSize
                              )
                              (\(_, unsub) -> unsub)
                              $ \(evQueue, _) -> do
                                let connectedPayload =
                                      LBS.toStrict
                                        ( encode
                                            ( object
                                                [ "socketId" .= sockId
                                                , "channels" .= map channelWireKey channels
                                                ]
                                            )
                                        )
                                okInit <-
                                  trySend $ do
                                    send $
                                      Builder.byteString "retry: "
                                        <> Builder.intDec (max 500 scfg.streamConfig.broadcastRetryMs)
                                        <> Builder.byteString "\n\n"
                                        <> formatSseEvent "connected" connectedPayload
                                    flush
                                when okInit $
                                  streamLoop scfg mPrivateCheck evQueue send flush
  where
    firstNonAllowed [] = Nothing
    firstNonAllowed (ChannelAllowed : rest) = firstNonAllowed rest
    firstNonAllowed (other : _) = Just other

data LoopWake
  = WakeShutdown
  | WakeEvents ![StreamEvent]
  | WakeHeartbeat
  | WakeRevocationCheck

streamLoop ::
  BroadcastStreamConfig ->
  Maybe (SessionId, Int64) ->
  TBQueue StreamEvent ->
  (Builder -> IO ()) ->
  IO () ->
  IO ()
streamLoop scfg mPrivateCheck evQueue send flush = do
  let hbMicros = nominalToMicros scfg.streamConfig.broadcastHeartbeatInterval
      revMicros = nominalToMicros scfg.streamConfig.broadcastRevocationCheckInterval
  hbDelayRef <- newTVarIO =<< registerDelay hbMicros
  revDelayRef <-
    case mPrivateCheck of
      Nothing -> pure Nothing
      Just _ -> Just <$> (newTVarIO =<< registerDelay revMicros)
  go hbMicros revMicros hbDelayRef revDelayRef
  where
    go hbMicros revMicros hbDelayRef mRevDelayRef = do
      drainingNow <- isShuttingDown scfg.streamShutdown
      unless drainingNow $ do
        hbVar <- readTVarIO hbDelayRef
        mRevVar <- traverse readTVarIO mRevDelayRef
        racedWake <-
          race
            (waitForShutdown scfg.streamShutdown)
            ( atomically $
                ( do
                    done <- readTVar hbVar
                    if done then pure WakeHeartbeat else retry
                )
                  `orElse` ( case mRevVar of
                               Nothing -> retry
                               Just rv -> do
                                 done <- readTVar rv
                                 if done then pure WakeRevocationCheck else retry
                           )
                  `orElse` ( do
                               emptyQ <- isEmptyTBQueue evQueue
                               if emptyQ
                                 then retry
                                 else WakeEvents <$> flushTBQueue evQueue
                           )
            )
        let wake = either (const WakeShutdown) id racedWake
        case wake of
          WakeShutdown -> pure ()
          WakeEvents evs -> do
            ok <-
              trySend $ do
                forM_ evs $ \ev ->
                  case ev of
                    StreamMessage msg ->
                      send (formatSseEvent "inertia.live" (encodeBroadcastEnvelopeBytes msg))
                    StreamResync ->
                      send (formatSseEvent "resync" "{\"reason\":\"transport_reconnected\"}")
                flush
            when ok $
              go hbMicros revMicros hbDelayRef mRevDelayRef
          WakeHeartbeat -> do
            freshHb <- registerDelay hbMicros
            atomically (writeTVar hbDelayRef freshHb)
            ok <-
              trySend $ do
                send (formatSseComment "heartbeat")
                flush
            when ok $
              go hbMicros revMicros hbDelayRef mRevDelayRef
          WakeRevocationCheck -> do
            case mPrivateCheck of
              Nothing -> go hbMicros revMicros hbDelayRef mRevDelayRef
              Just (sid, expectedAcctId) -> do
                case mRevDelayRef of
                  Nothing -> pure ()
                  Just revRef -> do
                    freshRev <- registerDelay revMicros
                    atomically (writeTVar revRef freshRev)
                stillValid <- checkSessionStillValid scfg.streamAppEnv.sessionStore sid expectedAcctId
                if stillValid
                  then go hbMicros revMicros hbDelayRef mRevDelayRef
                  else void . trySend $ do
                    send (formatSseEvent "revoked" "{\"reason\":\"session_revoked\"}")
                    flush

trySend :: IO () -> IO Bool
trySend action = do
  res <- trySync action
  pure (either (const False) (const True) res)

checkSessionStillValid :: SessionStore -> SessionId -> Int64 -> IO Bool
checkSessionStillValid store sid expectedAcctId = do
  outcome <- trySync (withReadOnlySessionLoad (store.loadSession sid))
  case outcome of
    Right (Just rec) -> pure (rec.accountId == Just expectedAcctId)
    Right Nothing -> pure False
    Left _ -> pure False

-- | Mounts the multiplexed SSE WAI app via 'mountWai' (excluded from @routes.ts@).
broadcastStreamMount :: BroadcastStreamConfig -> MountedWai
broadcastStreamMount scfg =
  mountWai scfg.streamMountPath "broadcast-sse" (broadcastStreamWaiApp scfg)

trySync :: IO a -> IO (Either SomeException a)
trySync action = do
  res <- try @SomeException action
  case res of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
    other -> pure other
