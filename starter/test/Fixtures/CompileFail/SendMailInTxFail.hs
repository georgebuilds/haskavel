{-# LANGUAGE OverloadedRecordDot #-}

module SendMailInTxFail (illegalSendInsideTx) where

import Control.Monad.IO.Class (liftIO)
import Haskavel.Core.App (AppEnv (..))
import Haskavel.Data.Tx (TxM)
import Haskavel.Services (MailMessage, Mailer (..))

-- Intentional compile failure: TxM intentionally does not implement MonadIO,
-- so calling Mailer.sendMail inside a database transaction must fail type-checking.
illegalSendInsideTx :: AppEnv -> MailMessage -> TxM ()
illegalSendInsideTx env msg = liftIO (env.mailer.sendMail msg)
