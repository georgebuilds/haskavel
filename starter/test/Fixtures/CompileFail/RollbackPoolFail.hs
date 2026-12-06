{-# LANGUAGE OverloadedRecordDot #-}

module RollbackPoolFail where

import Data.Text (Text)
import Haskavel.Core.App (runAppM)
import Haskavel.Data (transaction)
import Haskavel.Test (MigratedTestSchema, RollbackTestEnv, runRollbackTxTest)

badRollbackPool :: MigratedTestSchema -> IO (Either Text ())
badRollbackPool schema =
  runRollbackTxTest schema $ \(renv :: RollbackTestEnv) ->
    runAppM renv.appEnv (transaction (pure (Right ())))
