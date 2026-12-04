module NegativeNestedTx where

import Application.Monad (TxM, transaction)
import Control.Monad.IO.Class (liftIO)

-- | Intentionally ill-typed fixture proving TX-05:
-- 1. Nested `transaction` cannot execute inside `TxM`.
-- 2. Arbitrary `liftIO` cannot execute inside `TxM`.
illegalNestedTransaction :: TxM (Either () ())
illegalNestedTransaction = transaction (pure (Right ()))

illegalExternalIo :: TxM ()
illegalExternalIo = liftIO (putStrLn "external side effect inside DB tx")
