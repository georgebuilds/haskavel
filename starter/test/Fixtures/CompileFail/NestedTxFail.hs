module NestedTxFail where

import Data.Text (Text)
import Laravel.Data (TxM, transaction)

badNested :: TxM (Either Text ())
badNested = transaction (pure (Right ()))
