module WorkflowMonadIOFail where

import Control.Monad.IO.Class (liftIO)
import Data.Time (UTCTime, getCurrentTime)
import Haskavel.Workflow (WorkflowM)

-- | Must fail to compile: WorkflowM intentionally omits a MonadIO instance.
illegalIoInWorkflow :: WorkflowM UTCTime
illegalIoInWorkflow = liftIO getCurrentTime
