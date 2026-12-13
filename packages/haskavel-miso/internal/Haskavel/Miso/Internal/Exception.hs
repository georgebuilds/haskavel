module Haskavel.Miso.Internal.Exception (catchSync) where

import Control.Exception (SomeAsyncException, SomeException, catchJust, fromException)
import Data.Maybe (isNothing)

-- Cancellation belongs to the caller. Only synchronous failures become browser errors.
catchSync :: IO a -> (SomeException -> IO a) -> IO a
catchSync = catchJust (\ex -> if isNothing (fromException @SomeAsyncException ex) then Just ex else Nothing)
