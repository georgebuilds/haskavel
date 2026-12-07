{- |
Module      : Domain.Notes
Description : Pure shared contracts and validators for the Miso Notes example (native + WASM).
License     : MIT

Compiled identically on native GHC (server) and GHC WASM (browser client) with
zero CPP forks and strictly pure zero-C dependencies via @haskavel-contract@.
-}
module Domain.Notes (
  NoteId (..),
  NoteDto (..),
  CreateNoteRequest (..),
  PatchNoteRequest (..),
  NotesPageProps (..),
  ValidatedCreateNote (..),
  ValidatedPatchNote (..),
  validateCreateNote,
  validatePatchNote,
  applyNotePatch,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Haskavel.Contract (
  HasContract (..),
  Patch (..),
  ViaContract (..),
  idContract,
  listContract,
  nullableField,
  objectContract,
  patchField,
  reqField,
  textContract,
 )
import Haskavel.Contract.Validation (
  FieldErrors,
  Validation (..),
  failField,
  maxLength,
  minLength,
  requireNonBlank,
  validateAll,
  validatePatch,
 )
import Text.Read (readMaybe)

newtype NoteId = NoteId {unNoteId :: Int64}
  deriving stock (Eq, Ord, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NoteId)

instance HasContract NoteId where
  contract =
    idContract
      "NoteId"
      (T.pack . show . (.unNoteId))
      (\raw -> maybe (Left ("Invalid NoteId: " <> raw)) (Right . NoteId) (readMaybe @Int64 (T.unpack raw)))

data NoteDto = NoteDto
  { id :: !NoteId
  , title :: !Text
  , summary :: !(Maybe Text)
  , body :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NoteDto)

instance HasContract NoteDto where
  contract =
    objectContract
      "NoteDto"
      ( NoteDto
          <$> reqField "id" (.id) (contract @NoteId)
          <*> reqField "title" (.title) textContract
          <*> nullableField "summary" (.summary) textContract
          <*> reqField "body" (.body) textContract
      )

data CreateNoteRequest = CreateNoteRequest
  { title :: !Text
  , summary :: !(Maybe Text)
  , body :: !Text
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract CreateNoteRequest)

instance HasContract CreateNoteRequest where
  contract =
    objectContract
      "CreateNoteRequest"
      ( CreateNoteRequest
          <$> reqField "title" (.title) textContract
          <*> nullableField "summary" (.summary) textContract
          <*> reqField "body" (.body) textContract
      )

data PatchNoteRequest = PatchNoteRequest
  { title :: !(Patch Text)
  , summary :: !(Patch Text)
  , body :: !(Patch Text)
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract PatchNoteRequest)

instance HasContract PatchNoteRequest where
  contract =
    objectContract
      "PatchNoteRequest"
      ( PatchNoteRequest
          <$> patchField "title" (.title) textContract
          <*> patchField "summary" (.summary) textContract
          <*> patchField "body" (.body) textContract
      )

data NotesPageProps = NotesPageProps
  { csrfToken :: !Text
  , notes :: ![NoteDto]
  }
  deriving stock (Eq, Show)
  deriving (ToJSON, FromJSON) via (ViaContract NotesPageProps)

instance HasContract NotesPageProps where
  contract =
    objectContract
      "NotesPageProps"
      ( NotesPageProps
          <$> reqField "csrfToken" (.csrfToken) textContract
          <*> reqField "notes" (.notes) (listContract (contract @NoteDto))
      )

data ValidatedCreateNote = ValidatedCreateNote
  { title :: !Text
  , summary :: !(Maybe Text)
  , body :: !Text
  }
  deriving stock (Eq, Show)

data ValidatedPatchNote = ValidatedPatchNote
  { title :: !(Patch Text)
  , summary :: !(Patch Text)
  , body :: !(Patch Text)
  }
  deriving stock (Eq, Show)

validateTitle :: Text -> Validation FieldErrors Text
validateTitle raw =
  validateAll
    [ requireNonBlank "title"
    , minLength "title" 3 . T.strip
    , maxLength "title" 120 . T.strip
    ]
    raw
    *> pure (T.strip raw)

validateBody :: Text -> Validation FieldErrors Text
validateBody raw =
  validateAll
    [ requireNonBlank "body"
    , maxLength "body" 4000 . T.strip
    ]
    raw
    *> pure (T.strip raw)

validateSummary :: Text -> Validation FieldErrors Text
validateSummary raw =
  maxLength "summary" 240 (T.strip raw)

validateCreateNote :: CreateNoteRequest -> Validation FieldErrors ValidatedCreateNote
validateCreateNote req =
  ValidatedCreateNote
    <$> validateTitle req.title
    <*> traverse validateSummary req.summary
    <*> validateBody req.body

validateRequiredPatch ::
  Text -> (a -> Validation FieldErrors b) -> Patch a -> Validation FieldErrors (Patch b)
validateRequiredPatch fieldName validator p =
  case p of
    Keep -> VSuccess Keep
    Clear -> failField fieldName (fieldName <> " cannot be cleared")
    Set v -> Set <$> validator v

validatePatchNote :: PatchNoteRequest -> Validation FieldErrors ValidatedPatchNote
validatePatchNote req =
  ValidatedPatchNote
    <$> validateRequiredPatch "title" validateTitle req.title
    <*> validatePatch "summary" validateSummary req.summary
    <*> validateRequiredPatch "body" validateBody req.body

applyNotePatch :: ValidatedPatchNote -> NoteDto -> NoteDto
applyNotePatch p note =
  NoteDto
    { id = note.id
    , title = case p.title of
        Set t -> t
        _ -> note.title
    , summary = case p.summary of
        Keep -> note.summary
        Clear -> Nothing
        Set s -> Just s
    , body = case p.body of
        Set b -> b
        _ -> note.body
    }
