module Jobs.NotifyPostPublished
  ( NotifyPostPublished (..)
  , PublishActionError (..)
  , mkPostPublishedIdempotencyKey
  , publishPostAndEnqueue
  , publishPostAndEnqueueWithFirstTx
  , handleNotifyPostPublished
  ) where

import Application.Monad
  ( AppEnv (..)
  , AppM
  , CapturedMail (..)
  , TxInfrastructureError (..)
  , TxM
  , runAppM
  , runSql
  , transaction
  )
import Config (AppConfig (..))
import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Exception (throwIO, try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Domain.Posts
  ( DomainPost (..)
  , PostId (..)
  , PostStatus (..)
  , PublishError (..)
  , UserId (..)
  , publishPost
  )
import Framework.Jobs
  ( EnqueueError
  , IsJob (..)
  , JobOutcome (..)
  , enqueue
  )
import Mail.PostPublished
  ( PostPublishedMailView (..)
  , RenderedMail (..)
  , renderPostPublishedMail
  )
import Models.Accounts qualified as Accounts
import Models.Publishing qualified as Publishing

-- | Versioned durable job payload. Field names align 1-for-1 with Square 0.5's
-- Mail.PostPublished.PostPublishedMailView. Live AccountRecord and PostRecord
-- structs are never stored in JSONB.
data NotifyPostPublished = NotifyPostPublished
  { postId            :: !PostId
  , recipientUserId   :: !UserId
  , publishedByUserId :: !UserId
  , publishedAt       :: !UTCTime
  , payloadVersion    :: !Int
  , idempotencyKey    :: !Text
  , notifyChannel     :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

mkPostPublishedIdempotencyKey :: PostId -> Text
mkPostPublishedIdempotencyKey pid =
  "post.published:" <> T.pack (show pid.unPostId)

instance ToJSON NotifyPostPublished where
  toJSON j =
    object $
      [ "jobType" .= ("posts.notify_published" :: Text)
      , "postId" .= j.postId.unPostId
      , "recipientUserId" .= j.recipientUserId.unUserId
      , "publishedByUserId" .= j.publishedByUserId.unUserId
      , "publishedAt" .= j.publishedAt
      , "payloadVersion" .= j.payloadVersion
      , "idempotencyKey" .= j.idempotencyKey
      ]
        <> maybe [] (\ch -> ["notifyChannel" .= ch]) j.notifyChannel

-- | Supports backward-compatible decoding of both v1 payloads (where "notifyChannel"
-- is absent) and v2 payloads (where "notifyChannel" is present or defaulted).
instance FromJSON NotifyPostPublished where
  parseJSON = withObject "NotifyPostPublished" $ \o -> do
    ver <- o .:? "payloadVersion" .!= 1
    pid <- PostId <$> o .: "postId"
    recId <- UserId <$> o .: "recipientUserId"
    pubId <- UserId <$> o .: "publishedByUserId"
    pubAt <- o .: "publishedAt"
    idem <- o .:? "idempotencyKey" .!= mkPostPublishedIdempotencyKey pid
    chan <- o .:? "notifyChannel"
    let resolvedChan =
          case (ver, chan) of
            (1, Nothing) -> Just "email"
            (_, Just c)  -> Just c
            (_, Nothing) -> Just "email"
    pure
      NotifyPostPublished
        { postId = pid
        , recipientUserId = recId
        , publishedByUserId = pubId
        , publishedAt = pubAt
        , payloadVersion = ver
        , idempotencyKey = idem
        , notifyChannel = resolvedChan
        }

instance IsJob NotifyPostPublished where
  jobTypeName _ = "posts.notify_published"
  currentPayloadVersion _ = 2
  jobIdempotencyKey j = Just j.idempotencyKey

data PublishActionError
  = PostNotFound !PostId
  | DomainPublishRejected !PublishError
  | QueueEnqueueFailed !EnqueueError
  deriving stock (Eq, Show)

publishPostAndEnqueue :: UserId -> PostId -> AppM (Either PublishActionError DomainPost)
publishPostAndEnqueue = publishPostAndEnqueueWithFirstTx transaction

-- | Runs the initial publish+enqueue attempt with the provided transaction runner
-- and reconciles once via standard `transaction` if `TxCommitOutcomeUnknown` is raised.
publishPostAndEnqueueWithFirstTx ::
  (TxM (Either PublishActionError DomainPost) -> AppM (Either PublishActionError DomainPost)) ->
  UserId ->
  PostId ->
  AppM (Either PublishActionError DomainPost)
publishPostAndEnqueueWithFirstTx firstTxRunner reviewerId targetPostId = do
  env <- ask
  now <- liftIO env.nowUtc
  let idemKey = mkPostPublishedIdempotencyKey targetPostId
      txBody :: Bool -> TxM (Either PublishActionError DomainPost)
      txBody allowIdempotentReconcile = do
        mCurrent <- runSql (Publishing.loadDomainPost targetPostId)
        case mCurrent of
          Nothing -> pure (Left (PostNotFound targetPostId))
          Just existing
            | allowIdempotentReconcile, Published pubAt pubBy <- existing.status -> do
                enqRes <-
                  enqueue
                    NotifyPostPublished
                      { postId = targetPostId
                      , recipientUserId = existing.authorId
                      , publishedByUserId = pubBy
                      , publishedAt = pubAt
                      , payloadVersion = 2
                      , idempotencyKey = idemKey
                      , notifyChannel = Just "email"
                      }
                case enqRes of
                  Left qErr -> pure (Left (QueueEnqueueFailed qErr))
                  Right _   -> pure (Right existing)
            | otherwise ->
                case publishPost reviewerId now existing of
                  Left domErr -> pure (Left (DomainPublishRejected domErr))
                  Right updated -> do
                    runSql (Publishing.persistPublishedState updated)
                    enqRes <-
                      enqueue
                        NotifyPostPublished
                          { postId = targetPostId
                          , recipientUserId = updated.authorId
                          , publishedByUserId = reviewerId
                          , publishedAt = now
                          , payloadVersion = 2
                          , idempotencyKey = idemKey
                          , notifyChannel = Just "email"
                          }
                    case enqRes of
                      Left qErr -> pure (Left (QueueEnqueueFailed qErr))
                      Right _   -> pure (Right updated)
  attempt <- liftIO $ try @TxInfrastructureError (runAppM env (firstTxRunner (txBody False)))
  case attempt of
    Right outcome -> pure outcome
    Left (TxCommitOutcomeUnknown _) ->
      transaction (txBody True)
    Left otherInfraErr ->
      liftIO (throwIO otherInfraErr)

-- | Worker job handler running strictly outside TxM after transaction commit.
handleNotifyPostPublished :: NotifyPostPublished -> AppM JobOutcome
handleNotifyPostPublished payload = do
  env <- ask
  hydrated <-
    transaction $ do
      mPost <- runSql (Publishing.loadDomainPost payload.postId)
      mAcct <- runSql (Accounts.loadAccountById payload.recipientUserId)
      pure (Right @(Maybe Text) (mPost, mAcct))
  case hydrated of
    Right (Just post, Just acct)
      | Published _ _ <- post.status -> do
          let mailView =
                PostPublishedMailView
                  { postId = payload.postId
                  , recipientUserId = payload.recipientUserId
                  , publishedByUserId = payload.publishedByUserId
                  , publishedAt = payload.publishedAt
                  , payloadVersion = payload.payloadVersion
                  , idempotencyKey = payload.idempotencyKey
                  , recipientEmail = Accounts.accountRecordEmail acct
                  , recipientName = Accounts.accountRecordDisplayName acct
                  , postTitle = post.title
                  , postSubtitle = post.subtitle
                  , appBaseUrl = env.config.appBaseUrl
                  }
              rendered = renderPostPublishedMail mailView
              captured =
                CapturedMail
                  { mailTo = rendered.mailTo
                  , mailSubject = rendered.mailSubject
                  , mailHtmlBody = rendered.mailHtmlBody
                  , mailTextBody = rendered.mailTextBody
                  , mailIdempotencyKey = rendered.mailIdempotencyKey
                  }
          liftIO . atomically . modifyTVar' env.mailSink $ \existing ->
            if any (\m -> m.mailIdempotencyKey == captured.mailIdempotencyKey) existing
              then existing
              else existing <> [captured]
          pure JobSucceeded
    _ ->
      pure (JobPermanentFailure "Target post or recipient account missing or not Published")
