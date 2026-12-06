module Snippet_hs_06_job_definition where

import Data.Aeson (Value (Null))
import Haskavel.Jobs (
  JobDefinition (..),
  JobRegistry,
  emptyJobRegistry,
  registerJob,
  registerMailSendJob,
 )

notifyPostPublishedJob :: JobDefinition ()
notifyPostPublishedJob =
  JobDefinition
    { jobTypeName = "publishing.notify_post_published"
    , jobPayloadVersion = 2
    , jobDefaultQueue = "default"
    , jobDefaultMaxAttempts = 5
    , jobDefaultTimeout = 60
    , jobEncodePayload = const Null
    , jobDecodePayload = \_ _ -> Right ()
    , jobHandler = \_ _ -> pure ()
    }

-- @SNIPPET_BODY@
