module Jobs.NotifyPostPublished (
  NotifyPostPublishedPayload (..),
  notifyPostPublishedJobType,
  notifyPostPublishedPayloadVersion,
  encodeNotifyPostPublished,
  decodeNotifyPostPublished,
  handleNotifyPostPublished,
  notifyPostPublishedJob,
) where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (FromJSON (..), Value (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Posts (
  DomainPost (..),
  PostId (..),
  PostStatus (..),
  UserId (..),
  unPostSubtitle,
  unPostTitle,
 )
import Haskavel.Core.App (AppEnv (..), AppM)
import Haskavel.Data (runSql, transaction)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobContext (..),
  JobDefinition (..),
  JobError (..),
  JobId (..),
  defaultEnqueueOptions,
  enqueueJobTx,
  mailSendJobDefinition,
 )
import Haskavel.Mail (
  MailMessage (..),
  mkMailAddress,
  mkMailRenderContext,
  renderMailableChecked,
 )
import Haskavel.Services (
  LogCorrelation (..),
  LogLevel (..),
  logWithCorrelation,
 )
import Mail.PostPublished (PostPublishedMail (..))
import Models.Accounts (AccountRecord (..), loadAccountById)
import Models.Publishing (loadDomainPost)
import Text.Read (readMaybe)

-- | Versioned ID-only payload (v1 -> v2 upcasts missing notifyChannel to "email").
data NotifyPostPublishedPayload = NotifyPostPublishedPayload
  { nppPostId :: !PostId
  , nppRecipientAccountId :: !Int64
  , nppNotifyChannel :: !Text
  }
  deriving stock (Eq, Show)

notifyPostPublishedJobType :: Text
notifyPostPublishedJobType = "starter.notify_post_published"

notifyPostPublishedPayloadVersion :: Int
notifyPostPublishedPayloadVersion = 2

encodeNotifyPostPublished :: NotifyPostPublishedPayload -> Value
encodeNotifyPostPublished payload =
  object
    [ "notifyChannel" .= payload.nppNotifyChannel
    , "payloadVersion" .= notifyPostPublishedPayloadVersion
    , "postId" .= payload.nppPostId.unPostId
    , "recipientAccountId" .= payload.nppRecipientAccountId
    ]

parseInt64Flexible :: Value -> Parser Int64
parseInt64Flexible (String t) =
  case readMaybe @Int64 (T.unpack (T.strip t)) of
    Just n -> pure n
    Nothing -> fail ("Expected numeric Int64 string, got: " <> T.unpack t)
parseInt64Flexible v = parseJSON @Int64 v

decodeNotifyPostPublished :: Int -> Value -> Either JobError NotifyPostPublishedPayload
decodeNotifyPostPublished 1 val =
  case parseEither parseV1 val of
    Left err -> Left (JobDecodeError 1 (T.pack err))
    Right payload -> Right payload
  where
    parseV1 = withObject "NotifyPostPublishedV1" $ \o -> do
      pid <- PostId <$> (o .: "postId" >>= parseInt64Flexible)
      acctId <- o .: "recipientAccountId" >>= parseInt64Flexible
      pure
        NotifyPostPublishedPayload
          { nppPostId = pid
          , nppRecipientAccountId = acctId
          , nppNotifyChannel = "email"
          }
decodeNotifyPostPublished 2 val =
  case parseEither parseV2 val of
    Left err -> Left (JobDecodeError 2 (T.pack err))
    Right payload -> Right payload
  where
    parseV2 = withObject "NotifyPostPublishedV2" $ \o -> do
      pid <- PostId <$> (o .: "postId" >>= parseInt64Flexible)
      acctId <- o .: "recipientAccountId" >>= parseInt64Flexible
      channel <- o .: "notifyChannel"
      let trimmedChannel = T.strip channel
      if T.null trimmedChannel
        then fail "notifyChannel must not be blank"
        else
          pure
            NotifyPostPublishedPayload
              { nppPostId = pid
              , nppRecipientAccountId = acctId
              , nppNotifyChannel = trimmedChannel
              }
decodeNotifyPostPublished unsupported _ =
  Left (JobUnsupportedPayloadVersion notifyPostPublishedJobType unsupported [1, 2])

handleNotifyPostPublished :: JobContext -> NotifyPostPublishedPayload -> AppM ()
handleNotifyPostPublished ctx payload = do
  env <- asks id
  loadedRes <-
    transaction $ do
      mPost <- runSql (loadDomainPost payload.nppPostId)
      mAcct <- runSql (loadAccountById (UserId payload.nppRecipientAccountId))
      pure (Right (mPost, mAcct) :: Either () (Maybe DomainPost, Maybe AccountRecord))
  let (mPost, mAcct) = either (\() -> (Nothing, Nothing)) id loadedRes
  case (mPost, mAcct) of
    (Nothing, _) ->
      logSkip env ctx payload "post_deleted"
    (Just post, Nothing) ->
      logSkip env ctx payload ("recipient_missing_for_post_" <> T.pack (show post.postId.unPostId))
    (Just post, Just acct) ->
      case post.status of
        Published pubAt _ -> do
          mailCtx <-
            either
              (\e -> liftIO (throwIO (JobPermanentError ("Invalid mail render config: " <> T.pack (show e)))))
              pure
              (mkMailRenderContext env.config)
          recipientAddr <-
            either
              (\e -> liftIO (throwIO (JobPermanentError ("Invalid recipient address: " <> T.pack (show e)))))
              pure
              (mkMailAddress (accountRecordEmail acct))
          let idemKey =
                "notify-post-published:"
                  <> T.pack (show payload.nppPostId.unPostId)
                  <> ":"
                  <> T.pack (show payload.nppRecipientAccountId)
              mailable =
                PostPublishedMail
                  { recipientAddress = recipientAddr
                  , recipientName = accountRecordDisplayName acct
                  , postId = post.postId
                  , postTitle = unPostTitle post.title
                  , postSubtitle = fmap unPostSubtitle post.subtitle
                  , publishedAt = pubAt
                  , idempotencyKey = idemKey
                  }
          mailMsg <-
            either
              (\e -> liftIO (throwIO (JobPermanentError ("Invalid mail message: " <> T.pack (show e)))))
              pure
              (renderMailableChecked mailCtx mailable)
          enqRes <-
            transaction $
              enqueueJobTx
                mailSendJobDefinition
                ( defaultEnqueueOptions
                    { enqIdempotencyKey = mailMsg.mailIdempotencyKey
                    , enqCorrelationId = ctx.jobCtxCorrelationId
                    }
                )
                mailMsg
          mailJobId <- either (liftIO . throwIO) pure enqRes
          liftIO $
            logWithCorrelation
              env.clock
              env.logger
              LogInfo
              LogCorrelation
                { corrRequestId = ctx.jobCtxCorrelationId
                , corrJobId = Just ctx.jobCtxId.unJobId
                , corrTraceId = ctx.jobCtxTraceId
                , corrSpanId = Nothing
                }
              "job.notify_post_published.enqueued_mail"
              ( Map.fromList
                  [ ("correlationId", toJSONTextMaybe ctx.jobCtxCorrelationId)
                  , ("jobId", String ctx.jobCtxId.unJobId)
                  , ("mailJobId", String mailJobId.unJobId)
                  , ("notifyChannel", String payload.nppNotifyChannel)
                  , ("postId", Number (fromIntegral payload.nppPostId.unPostId))
                  , ("recipientAccountId", Number (fromIntegral payload.nppRecipientAccountId))
                  ]
              )
        _ ->
          logSkip env ctx payload "post_not_published"

logSkip :: AppEnv -> JobContext -> NotifyPostPublishedPayload -> Text -> AppM ()
logSkip env ctx payload reason =
  liftIO $
    logWithCorrelation
      env.clock
      env.logger
      LogInfo
      LogCorrelation
        { corrRequestId = ctx.jobCtxCorrelationId
        , corrJobId = Just ctx.jobCtxId.unJobId
        , corrTraceId = ctx.jobCtxTraceId
        , corrSpanId = Nothing
        }
      "job.notify_post_published.skipped"
      ( Map.fromList
          [ ("correlationId", toJSONTextMaybe ctx.jobCtxCorrelationId)
          , ("jobId", String ctx.jobCtxId.unJobId)
          , ("postId", Number (fromIntegral payload.nppPostId.unPostId))
          , ("reason", String reason)
          , ("recipientAccountId", Number (fromIntegral payload.nppRecipientAccountId))
          ]
      )

toJSONTextMaybe :: Maybe Text -> Value
toJSONTextMaybe Nothing = Null
toJSONTextMaybe (Just t) = String t

notifyPostPublishedJob :: JobDefinition NotifyPostPublishedPayload
notifyPostPublishedJob =
  JobDefinition
    { jobTypeName = notifyPostPublishedJobType
    , jobPayloadVersion = notifyPostPublishedPayloadVersion
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 5
    , jobDefaultTimeout = 60
    , jobEncodePayload = encodeNotifyPostPublished
    , jobDecodePayload = decodeNotifyPostPublished
    , jobHandler = handleNotifyPostPublished
    }
