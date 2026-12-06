{-# LANGUAGE ImportQualifiedPost #-}

module Snippet_hs_10_job_enqueue where

import Data.Aeson (Value (Null))
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Core.App (AppM, RequestContext (..))
import Haskavel.Data (transaction)
import Haskavel.Data.Tx (TxM)
import Haskavel.Jobs (
  EnqueueOptions (..),
  JobDefinition (..),
  JobError,
  JobId,
  defaultEnqueueOptions,
  enqueueJobTx,
 )

data NotifyPostPublishedPayload = NotifyPostPublishedPayload
  { postId :: !Int64
  , recipientId :: !Int64
  , channel :: !Text
  }

notifyPostPublishedJob :: JobDefinition NotifyPostPublishedPayload
notifyPostPublishedJob =
  JobDefinition
    { jobTypeName = "publishing.notify_post_published"
    , jobPayloadVersion = 2
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 5
    , jobDefaultTimeout = 60
    , jobEncodePayload = const Null
    , jobDecodePayload = \_ _ -> Right (NotifyPostPublishedPayload 1 1 "email")
    , jobHandler = \_ _ -> pure ()
    }

insertPostTx :: Text -> TxM Int64
insertPostTx _ = pure 1

enqueueDemo :: RequestContext -> Text -> Int64 -> AppM (Either JobError JobId)
enqueueDemo reqCtx input recipientId = do
  -- @SNIPPET_BODY@
  pure enqueueRes
