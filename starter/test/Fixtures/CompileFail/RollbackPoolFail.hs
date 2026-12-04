{-# LANGUAGE OverloadedRecordDot #-}

module RollbackPoolFail where

import Data.Text (Text)
import Laravel.Core.App (runAppM)
import Laravel.Data (transaction)
import Laravel.Test (MigratedTestSchema, RollbackTestEnv, runRollbackTxTest)

badRollbackPool :: MigratedTestSchema -> IO (Either Text ())
badRollbackPool schema =
  runRollbackTxTest schema $ \(renv :: RollbackTestEnv) ->
    runAppM renv.appEnv (transaction (pure (Right ())))
