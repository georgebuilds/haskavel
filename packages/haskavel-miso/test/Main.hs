module Main (main) where

import Control.Exception (AsyncException (ThreadKilled), throwIO, try)
import Control.Monad (unless)
import Haskavel.Contract (Patch (..))
import Haskavel.Miso.Internal.Exception (catchSync)
import Haskavel.Miso.Patch (
  clearPatchDraft,
  editPatchDraft,
  mkPatchDraft,
  resetPatchDraft,
  toPatchValue,
 )

main :: IO ()
main = do
  cancelled <- try @AsyncException (catchSync (throwIO ThreadKilled) (const (pure ())))
  unless (cancelled == Left ThreadKilled) (fail "Fetch setup swallowed cancellation")
  handled <- catchSync (ioError (userError "browser setup failed")) (const (pure True))
  unless handled (fail "Synchronous fetch setup error escaped")
  let draft = mkPatchDraft (Just (1 :: Int))
  unless
    ( map
        toPatchValue
        [draft, editPatchDraft 2 draft, clearPatchDraft draft, resetPatchDraft (clearPatchDraft draft)]
        == [Keep, Set 2, Clear, Keep]
    )
    (fail "Public PatchDraft round trip failed")
  putStrLn "WASM fetch cancellation, synchronous error handling and PatchDraft checks passed."
