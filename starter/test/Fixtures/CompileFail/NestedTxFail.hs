module NestedTxFail where

import Data.Text (Text)
import Haskavel.Data (TxM, transaction)

badNested :: TxM (Either Text ())
badNested = transaction (pure (Right ()))
