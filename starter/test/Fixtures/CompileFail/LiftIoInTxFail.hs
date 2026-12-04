module LiftIoInTxFail where

import Control.Monad.IO.Class (liftIO)
import Laravel.Data (TxM)

badLiftIo :: TxM ()
badLiftIo = liftIO (putStrLn "escape")
