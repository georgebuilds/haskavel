{- |
Module      : Haskavel.Notifications
Description : Transactional multi-channel notifications backed by migration 0010, versioned durable jobs, and IDOR-safe inbox queries.
License     : MIT

Provides atomic 'TxM'-scoped notification fan-out across database inbox rows
(@notification_record@), idempotent mail jobs (@notif:\<id\>:mail@), and live
broadcast jobs (@notification.broadcast@), plus retention pruning and strict
@404 Not Found@ cross-user IDOR protection.
-}
module Haskavel.Notifications (
  -- * Types and constants
  NotificationId (..),
  NotificationChannel (..),
  NotificationRecord (..),
  NotificationSpec (..),
  NotificationDispatchResult (..),
  NotificationBroadcastJobV1 (..),
  NotificationError (..),
  notificationBroadcastJobType,
  notificationMailIdempotencyKey,
  notificationBroadcastIdempotencyKey,

  -- * Transactional fan-out and inbox queries
  enqueueNotificationTx,
  listNotificationsForRecipientTx,
  countUnreadNotificationsTx,
  markNotificationReadTx,
  markNotificationReadOr404,
  pruneReadNotificationsTx,

  -- * Worker job definition for broadcast delivery
  notificationBroadcastJobDefinition,
) where

import Control.Exception (Exception, SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT (..), runReaderT)
import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value (..),
  eitherDecodeStrict',
  encode,
  fromJSON,
  object,
  withObject,
  (.:),
  (.:?),
  (.=),
 )
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.List (nub)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Database.Persist.Sql (PersistValue (..), Single (..), SqlBackend, rawExecuteCount, rawSql)
import Database.PostgreSQL.Simple (Only (..))
import Database.PostgreSQL.Simple qualified as PG
import Haskavel.Broadcast (
  BroadcastBroker,
  BroadcastError (..),
  BroadcastMessage (..),
  Channel (..),
  publishBroadcast,
 )
import Haskavel.Core.App (AppHttpError (..), WebM, liftApp)
import Haskavel.Data (transaction)
import Haskavel.Data.Tx (TxM, withSavepoint)
import Haskavel.Data.Tx.Internal (TxBackendHandle (..), TxEnv (..), TxM (..))
import Haskavel.Jobs.Store (enqueueRawJobTx)
import Haskavel.Jobs.Types (
  EnqueueOptions (..),
  JobError (..),
  JobId (..),
  defaultEnqueueOptions,
 )
import Haskavel.Jobs.Worker (JobDefinition (..))
import Haskavel.Mail (MailError, enqueueMailTx)
import Haskavel.Services (MailMessage (..))

-- * Types and constants

newtype NotificationId = NotificationId {unNotificationId :: Int64}
  deriving stock (Eq, Ord, Show)

instance ToJSON NotificationId where
  toJSON (NotificationId n) = toJSON n

instance FromJSON NotificationId where
  parseJSON v = NotificationId <$> parseJSON v

data NotificationChannel
  = NotifyDatabase
  | NotifyMail
  | NotifyBroadcast !Channel
  deriving stock (Eq, Ord, Show)

data NotificationRecord = NotificationRecord
  { notifId :: !NotificationId
  , notifVersion :: !Int
  , notifRecipientId :: !Int64
  , notifType :: !Text
  , notifPayload :: !Value
  , notifReadAt :: !(Maybe UTCTime)
  , notifCreatedAt :: !UTCTime
  }
  deriving stock (Eq, Show)

instance ToJSON NotificationRecord where
  toJSON r =
    object
      [ "id" .= r.notifId
      , "notificationVersion" .= r.notifVersion
      , "recipientId" .= r.notifRecipientId
      , "notificationType" .= r.notifType
      , "payload" .= r.notifPayload
      , "readAt" .= r.notifReadAt
      , "createdAt" .= r.notifCreatedAt
      ]

data NotificationSpec = NotificationSpec
  { specRecipientId :: !Int64
  , specType :: !Text
  , specVersion :: !Int
  , specPayload :: !Value
  , specChannels :: ![NotificationChannel]
  , specMailMessage :: !(Maybe MailMessage)
  , specBroadcastEvent :: !Text
  , specExcludeSocketId :: !(Maybe Text)
  , specCorrelationId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data NotificationDispatchResult = NotificationDispatchResult
  { dispatchRecord :: !(Maybe NotificationRecord)
  , dispatchMailJobId :: !(Maybe JobId)
  , dispatchBroadcastJobIds :: ![JobId]
  }
  deriving stock (Eq, Show)

data NotificationBroadcastJobV1 = NotificationBroadcastJobV1
  { nbjPayloadVersion :: !Int
  , nbjNotificationId :: !(Maybe NotificationId)
  , nbjRecipientId :: !Int64
  , nbjNotificationType :: !Text
  , nbjNotificationVersion :: !Int
  , nbjChannel :: !Channel
  , nbjEvent :: !Text
  , nbjPayload :: !Value
  , nbjExcludeSocketId :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

instance ToJSON NotificationBroadcastJobV1 where
  toJSON j =
    object
      [ "payloadVersion" .= j.nbjPayloadVersion
      , "notificationId" .= j.nbjNotificationId
      , "recipientId" .= j.nbjRecipientId
      , "notificationType" .= j.nbjNotificationType
      , "notificationVersion" .= j.nbjNotificationVersion
      , "channel" .= j.nbjChannel
      , "event" .= j.nbjEvent
      , "payload" .= j.nbjPayload
      , "excludeSocketId" .= j.nbjExcludeSocketId
      ]

instance FromJSON NotificationBroadcastJobV1 where
  parseJSON = withObject "NotificationBroadcastJobV1" $ \o ->
    NotificationBroadcastJobV1
      <$> o .: "payloadVersion"
      <*> o .:? "notificationId"
      <*> o .: "recipientId"
      <*> o .: "notificationType"
      <*> o .: "notificationVersion"
      <*> o .: "channel"
      <*> o .: "event"
      <*> o .: "payload"
      <*> o .:? "excludeSocketId"

data NotificationError
  = NotificationInvalidSpec !Text
  | NotificationMailEnqueueFailed !MailError
  | NotificationJobEnqueueFailed !JobError
  | NotificationStorageError !Text
  deriving stock (Eq, Show)

instance Exception NotificationError

notificationBroadcastJobType :: Text
notificationBroadcastJobType = "notification.broadcast"

-- | Deterministic mail idempotency key preventing duplicate emails on worker retries.
notificationMailIdempotencyKey :: NotificationId -> Text
notificationMailIdempotencyKey (NotificationId nid) =
  "notif:" <> T.pack (show nid) <> ":mail"

notificationBroadcastIdempotencyKey :: NotificationId -> Int -> Text
notificationBroadcastIdempotencyKey (NotificationId nid) idx =
  "notif:" <> T.pack (show nid) <> ":broadcast:" <> T.pack (show idx)

-- * Transactional fan-out and inbox queries

insertNotificationRowTx ::
  Int64 ->
  Text ->
  Int ->
  Value ->
  TxM (Either NotificationError NotificationRecord)
insertNotificationRowTx recipientId notifType notifVer payloadVal =
  TxM . ReaderT $ \txEnv -> do
    let payloadBytes = LBS.toStrict (encode payloadVal)
        payloadTxt = TE.decodeUtf8Lenient payloadBytes
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "INSERT INTO notification_record (notification_version, recipient_id, notification_type, payload_json) \
            \VALUES (?, ?, ?, ?::jsonb) \
            \RETURNING id, notification_version, recipient_id, notification_type, payload_json::text, read_at, created_at"
            (notifVer, recipientId, notifType, payloadBytes) ::
            IO [(Int64, Int, Int64, Text, Text, Maybe UTCTime, UTCTime)]
        case rows of
          [(nid, ver, recId, nType, rawJson, mRead, createdAt)] ->
            pure
              ( Right
                  NotificationRecord
                    { notifId = NotificationId nid
                    , notifVersion = ver
                    , notifRecipientId = recId
                    , notifType = nType
                    , notifPayload = either (const payloadVal) id (eitherDecodeStrict' (TE.encodeUtf8 rawJson))
                    , notifReadAt = mRead
                    , notifCreatedAt = createdAt
                    }
              )
          _ -> pure (Left (NotificationStorageError "Failed to insert notification_record row in PostgreSQL"))
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          _ <-
            rawExecuteCount
              "INSERT INTO notification_record (notification_version, recipient_id, notification_type, payload_json) \
              \VALUES (?, ?, ?, ?)"
              [ PersistInt64 (fromIntegral notifVer)
              , PersistInt64 recipientId
              , PersistText notifType
              , PersistText payloadTxt
              ]
          rows <-
            rawSql
              "SELECT id, notification_version, recipient_id, notification_type, payload_json, read_at, created_at \
              \FROM notification_record WHERE id = last_insert_rowid()"
              [] ::
              ReaderT
                SqlBackend
                IO
                [ ( Single Int64
                  , Single Int
                  , Single Int64
                  , Single Text
                  , Single Text
                  , Single (Maybe UTCTime)
                  , Single UTCTime
                  )
                ]
          case rows of
            [ (Single nid, Single ver, Single recId, Single nType, Single rawJson, Single mRead, Single createdAt)
              ] ->
                pure
                  ( Right
                      NotificationRecord
                        { notifId = NotificationId nid
                        , notifVersion = ver
                        , notifRecipientId = recId
                        , notifType = nType
                        , notifPayload = either (const payloadVal) id (eitherDecodeStrict' (TE.encodeUtf8 rawJson))
                        , notifReadAt = mRead
                        , notifCreatedAt = createdAt
                        }
                  )
            _ -> pure (Left (NotificationStorageError "Failed to insert notification_record row in SQLite"))

{- | Atomically persists the database notification (when 'NotifyDatabase' is
requested) and enqueues versioned durable @mail.send@ (stamped with
@notif:\<id\>:mail@ when paired with 'NotifyDatabase') and
@notification.broadcast@ jobs inside the same 'TxM'.
Wrapped in a savepoint so returning 'Left' never leaves partial writes inside
an outer 'TxM'; rolling back 'TxM' guarantees zero DB rows, zero mail jobs,
and zero broadcast jobs.
-}
enqueueNotificationTx ::
  NotificationSpec ->
  TxM (Either NotificationError NotificationDispatchResult)
enqueueNotificationTx spec
  | spec.specVersion < 1 =
      pure (Left (NotificationInvalidSpec "specVersion must be >= 1"))
  | T.null (T.strip spec.specType) =
      pure (Left (NotificationInvalidSpec "specType must not be blank"))
  | null spec.specChannels =
      pure (Left (NotificationInvalidSpec "specChannels must not be empty"))
  | NotifyMail `elem` spec.specChannels && isNothing spec.specMailMessage =
      pure (Left (NotificationInvalidSpec "NotifyMail channel requires specMailMessage"))
  | otherwise =
      withSavepoint "enqueue_notification" $ do
        let channels = nub spec.specChannels
            wantsDb = NotifyDatabase `elem` channels
            wantsMail = NotifyMail `elem` channels
            broadcastChans = [ch | NotifyBroadcast ch <- channels]
        mRecRes <-
          if wantsDb
            then
              fmap Just
                <$> insertNotificationRowTx
                  spec.specRecipientId
                  (T.strip spec.specType)
                  spec.specVersion
                  spec.specPayload
            else pure (Right Nothing)
        case mRecRes of
          Left err -> pure (Left err)
          Right mRec -> do
            eMailJob <-
              if not wantsMail
                then pure (Right Nothing)
                else case spec.specMailMessage of
                  Nothing ->
                    pure (Left (NotificationInvalidSpec "NotifyMail channel requires specMailMessage"))
                  Just rawMail -> do
                    let mailWithIdem =
                          case mRec of
                            Just rec ->
                              rawMail {mailIdempotencyKey = Just (notificationMailIdempotencyKey rec.notifId)}
                            Nothing -> rawMail
                    res <- enqueueMailTx mailWithIdem
                    pure (either (Left . NotificationMailEnqueueFailed) (Right . Just) res)
            case eMailJob of
              Left err -> pure (Left err)
              Right mMailJobId -> do
                eBcJobs <- enqueueBroadcastJobs mRec broadcastChans
                case eBcJobs of
                  Left err -> pure (Left err)
                  Right bcJobIds ->
                    pure
                      ( Right
                          NotificationDispatchResult
                            { dispatchRecord = mRec
                            , dispatchMailJobId = mMailJobId
                            , dispatchBroadcastJobIds = bcJobIds
                            }
                      )
  where
    enqueueBroadcastJobs ::
      Maybe NotificationRecord ->
      [Channel] ->
      TxM (Either NotificationError [JobId])
    enqueueBroadcastJobs mRec chans = do
      let evName =
            if T.null (T.strip spec.specBroadcastEvent)
              then "notification.created"
              else T.strip spec.specBroadcastEvent
      results <-
        forM (zip [0 :: Int ..] chans) $ \(idx, ch) -> do
          let payloadObj =
                toJSON
                  NotificationBroadcastJobV1
                    { nbjPayloadVersion = 1
                    , nbjNotificationId = fmap (.notifId) mRec
                    , nbjRecipientId = spec.specRecipientId
                    , nbjNotificationType = T.strip spec.specType
                    , nbjNotificationVersion = spec.specVersion
                    , nbjChannel = ch
                    , nbjEvent = evName
                    , nbjPayload = spec.specPayload
                    , nbjExcludeSocketId = spec.specExcludeSocketId
                    }
              opts =
                defaultEnqueueOptions
                  { enqQueue = Just "default"
                  , enqIdempotencyKey = fmap (\r -> notificationBroadcastIdempotencyKey r.notifId idx) mRec
                  , enqCorrelationId = spec.specCorrelationId
                  }
          enqueueRawJobTx "default" notificationBroadcastJobType 1 payloadObj opts 5 60
      pure (either (Left . NotificationJobEnqueueFailed) Right (sequence results))

-- | Lists notifications strictly scoped to @recipient_id@, newest first.
listNotificationsForRecipientTx :: Int64 -> Int -> TxM [NotificationRecord]
listNotificationsForRecipientTx recipientId rawLimit =
  let lim = max 1 (min 200 rawLimit)
   in TxM . ReaderT $ \txEnv ->
        case txEnv.backendHandle of
          TxPostgres conn -> do
            rows <-
              PG.query
                conn
                "SELECT id, notification_version, recipient_id, notification_type, payload_json::text, read_at, created_at \
                \FROM notification_record \
                \WHERE recipient_id = ? \
                \ORDER BY created_at DESC, id DESC \
                \LIMIT ?"
                (recipientId, lim) ::
                IO [(Int64, Int, Int64, Text, Text, Maybe UTCTime, UTCTime)]
            pure (map decodeRow rows)
          TxSqlite ->
            flip runReaderT txEnv.sqlBackend $ do
              rows <-
                rawSql
                  "SELECT id, notification_version, recipient_id, notification_type, payload_json, read_at, created_at \
                  \FROM notification_record \
                  \WHERE recipient_id = ? \
                  \ORDER BY created_at DESC, id DESC \
                  \LIMIT ?"
                  [PersistInt64 recipientId, PersistInt64 (fromIntegral lim)] ::
                  ReaderT
                    SqlBackend
                    IO
                    [ ( Single Int64
                      , Single Int
                      , Single Int64
                      , Single Text
                      , Single Text
                      , Single (Maybe UTCTime)
                      , Single UTCTime
                      )
                    ]
              pure
                [ decodeRow (nid, ver, recId, nType, rawJson, mRead, createdAt)
                | (Single nid, Single ver, Single recId, Single nType, Single rawJson, Single mRead, Single createdAt) <-
                    rows
                ]
  where
    decodeRow (nid, ver, recId, nType, rawJson, mRead, createdAt) =
      NotificationRecord
        { notifId = NotificationId nid
        , notifVersion = ver
        , notifRecipientId = recId
        , notifType = nType
        , notifPayload = either (const Null) id (eitherDecodeStrict' (TE.encodeUtf8 rawJson))
        , notifReadAt = mRead
        , notifCreatedAt = createdAt
        }

-- | Counts unread notifications strictly scoped to @recipient_id@.
countUnreadNotificationsTx :: Int64 -> TxM Int64
countUnreadNotificationsTx recipientId =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        rows <-
          PG.query
            conn
            "SELECT count(*)::bigint FROM notification_record WHERE recipient_id = ? AND read_at IS NULL"
            (Only recipientId) ::
            IO [Only Int64]
        pure (case rows of [Only n] -> n; _ -> 0)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          rows <-
            rawSql
              "SELECT count(*) FROM notification_record WHERE recipient_id = ? AND read_at IS NULL"
              [PersistInt64 recipientId] ::
              ReaderT SqlBackend IO [Single Int64]
          pure (case rows of [Single n] -> n; _ -> 0)

{- | Marks a notification read strictly scoped to @WHERE id = ? AND recipient_id = ?@.
Returns @False@ when zero rows match (whether nonexistent or owned by another user).
-}
markNotificationReadTx :: NotificationId -> Int64 -> UTCTime -> TxM Bool
markNotificationReadTx (NotificationId nid) recipientId readAt =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn -> do
        affected <-
          PG.execute
            conn
            "UPDATE notification_record \
            \SET read_at = COALESCE(read_at, ?) \
            \WHERE id = ? AND recipient_id = ?"
            (readAt, nid, recipientId)
        pure (affected > 0)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $ do
          affected <-
            rawExecuteCount
              "UPDATE notification_record \
              \SET read_at = COALESCE(read_at, ?) \
              \WHERE id = ? AND recipient_id = ?"
              [PersistUTCTime readAt, PersistInt64 nid, PersistInt64 recipientId]
          pure (affected > 0)

{- | Marks a notification read for the authenticated recipient or throws
'NotFoundError' (HTTP @404 Not Found@, never @403@) on zero matching rows
to prevent cross-user ID enumeration.
-}
markNotificationReadOr404 :: NotificationId -> Int64 -> UTCTime -> WebM ()
markNotificationReadOr404 nid recipientId readAt = do
  updated <- liftApp (transaction (Right <$> markNotificationReadTx nid recipientId readAt))
  case updated of
    Right True -> pure ()
    _ -> liftIO (throwIO (NotFoundError "Notification not found."))

-- | Retention pruning helper deleting read notifications with @read_at < cutoff@.
pruneReadNotificationsTx :: UTCTime -> TxM Int64
pruneReadNotificationsTx cutoff =
  TxM . ReaderT $ \txEnv ->
    case txEnv.backendHandle of
      TxPostgres conn ->
        PG.execute
          conn
          "DELETE FROM notification_record WHERE read_at IS NOT NULL AND read_at < ?"
          (Only cutoff)
      TxSqlite ->
        flip runReaderT txEnv.sqlBackend $
          rawExecuteCount
            "DELETE FROM notification_record WHERE read_at IS NOT NULL AND read_at < ?"
            [PersistUTCTime cutoff]

-- * Worker job definition for broadcast delivery

-- | Durable worker job handler consuming versioned @notification.broadcast@ jobs and publishing via 'BroadcastBroker'.
notificationBroadcastJobDefinition :: BroadcastBroker -> JobDefinition NotificationBroadcastJobV1
notificationBroadcastJobDefinition broker =
  JobDefinition
    { jobTypeName = notificationBroadcastJobType
    , jobPayloadVersion = 1
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 5
    , jobDefaultTimeout = 30
    , jobEncodePayload = toJSON
    , jobDecodePayload = \ver val ->
        if ver /= 1
          then Left (JobUnsupportedPayloadVersion notificationBroadcastJobType ver [1])
          else case fromJSON val of
            Aeson.Success decoded -> Right decoded
            Aeson.Error err -> Left (JobDecodeError ver (T.pack err))
    , jobHandler = \_ctx jobPayload -> do
        let msg =
              BroadcastMessage
                { broadcastChannel = jobPayload.nbjChannel
                , broadcastEvent = jobPayload.nbjEvent
                , broadcastProps = Nothing
                , broadcastPayload =
                    Just
                      ( object
                          [ "notificationId" .= jobPayload.nbjNotificationId
                          , "notificationType" .= jobPayload.nbjNotificationType
                          , "notificationVersion" .= jobPayload.nbjNotificationVersion
                          , "payload" .= jobPayload.nbjPayload
                          ]
                      )
                , broadcastExcludeSocketId = jobPayload.nbjExcludeSocketId
                }
        res <- liftIO (try @SomeException (publishBroadcast broker msg))
        case res of
          Right () -> pure ()
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> liftIO (throwIO ex)
            | Just (je :: JobError) <- fromException ex -> liftIO (throwIO je)
            | Just (BroadcastPayloadTooLarge actual limit) <- fromException ex ->
                liftIO $
                  throwIO
                    ( JobPermanentError
                        ( "Broadcast payload too large ("
                            <> T.pack (show actual)
                            <> " bytes > "
                            <> T.pack (show limit)
                            <> " bytes)"
                        )
                    )
            | otherwise -> liftIO (throwIO (JobTransientError (T.pack (show ex))))
    }
