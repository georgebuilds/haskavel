{-# LANGUAGE ImportQualifiedPost #-}

module Snippet_hs_05_mailable_queue where

import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Haskavel.Data.Tx (TxM)
import Haskavel.Jobs.Types (JobId)
import Haskavel.Mail (
  MailAddress,
  MailError,
  MailRenderContext (..),
  Mailable (..),
  enqueueMailableTx,
  mkMailAddress,
  unMailAddress,
 )
import Haskavel.Services (MailMessage (..))

-- @SNIPPET_BODY@
