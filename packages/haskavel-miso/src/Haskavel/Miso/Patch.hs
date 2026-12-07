{- |
Module      : Haskavel.Miso.Patch
Description : Three-state Patch form field helpers for Haskavel Miso/WASM clients.
License     : MIT

Mirrors Haskavel's TypeScript @diffNullableField@ / @applyPatchField@ workflow
over 'Haskavel.Contract.Patch' so browser forms only emit changed ('Set') or
explicitly cleared ('Clear') fields while keeping untouched fields as 'Keep'.
-}
module Haskavel.Miso.Patch (
  PatchDraft (..),
  mkPatchDraft,
  editPatchDraft,
  clearPatchDraft,
  resetPatchDraft,
  toPatchValue,
  isPatchDirty,
) where

import Haskavel.Contract (Patch (..))

-- | Tracks initial server value alongside local browser edits for 3-state 'Patch' submission.
data PatchDraft a = PatchDraft
  { patchInitial :: !(Maybe a)
  , patchCurrent :: !(Maybe a)
  }
  deriving stock (Eq, Show, Functor)

-- | Initializes an unmodified draft from a nullable server field.
mkPatchDraft :: Maybe a -> PatchDraft a
mkPatchDraft initial = PatchDraft {patchInitial = initial, patchCurrent = initial}

-- | Updates the draft with a new non-null user value.
editPatchDraft :: a -> PatchDraft a -> PatchDraft a
editPatchDraft nextVal draft = draft {patchCurrent = Just nextVal}

-- | Marks the draft as explicitly cleared ('Nothing' -> 'Clear' if initially present).
clearPatchDraft :: PatchDraft a -> PatchDraft a
clearPatchDraft draft = draft {patchCurrent = Nothing}

-- | Resets the draft back to its initial server value ('Keep').
resetPatchDraft :: PatchDraft a -> PatchDraft a
resetPatchDraft draft = draft {patchCurrent = draft.patchInitial}

-- | Converts the draft into a wire 'Patch' value ('Keep', 'Clear', or 'Set').
toPatchValue :: Eq a => PatchDraft a -> Patch a
toPatchValue draft
  | draft.patchCurrent == draft.patchInitial = Keep
  | otherwise =
      case draft.patchCurrent of
        Nothing -> Clear
        Just val -> Set val

-- | Returns 'True' when the local draft differs from the initial server value.
isPatchDirty :: Eq a => PatchDraft a -> Bool
isPatchDirty draft = draft.patchCurrent /= draft.patchInitial
