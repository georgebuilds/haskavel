module Snippet_hs_07_schedule_cache_obs where

import Control.Exception (throwIO)
import Control.Monad.IO.Class (liftIO)
import Data.Int (Int64)
import Haskavel.Cache (mkCacheKey)
import Haskavel.Core.App (AppM, rememberCached)
import Haskavel.Data (transaction_)
import Haskavel.Data.Tx (TxM)

runTxReadOnly :: TxM a -> AppM a
runTxReadOnly = transaction_

countPublishedPostsTx :: TxM Int64
countPublishedPostsTx = pure 0

cachedPublishedCount :: AppM Int64
cachedPublishedCount = do
  -- @SNIPPET_BODY@
  pure total
