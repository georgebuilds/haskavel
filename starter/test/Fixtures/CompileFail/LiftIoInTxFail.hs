module LiftIoInTxFail where

import Control.Monad.IO.Class (liftIO)
import Haskavel.Data (TxM)

badLiftIo :: TxM ()
badLiftIo = liftIO (putStrLn "escape")
