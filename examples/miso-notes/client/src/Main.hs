module Main (main) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Domain.Notes (
  CreateNoteRequest (..),
  NoteDto (..),
  NoteId (..),
  NotesPageProps (..),
  PatchNoteRequest (..),
  validateCreateNote,
 )
import Haskavel.Contract (Patch (..))
import Haskavel.Contract.Validation (
  FieldErrors,
  Validation (..),
  emptyFieldErrors,
  firstFieldErrors,
 )
import Haskavel.Miso (
  ApiClientError (..),
  PatchDraft,
  clearPatchDraft,
  editPatchDraft,
  hydratePropsFromScript,
  mkPatchDraft,
  patchContract,
  postContract,
  toPatchValue,
 )
import Miso (App, View, component, defaultEvents, startApp, text)
import Miso.Effect (Effect)
import Miso.Html (button_, div_, form_, h1_, h2_, input_, li_, p_, span_, textarea_, ul_)
import Miso.Html.Event (onClick, onInput, onSubmit)
import Miso.Html.Property (placeholder_, type_, value_)
import Miso.State (get, put)
import Miso.String (MisoString, fromMisoString, ms)

data Model = Model
  { csrfToken :: !Text
  , notes :: ![NoteDto]
  , draftTitle :: !Text
  , draftSummary :: !(PatchDraft Text)
  , draftBody :: !Text
  , fieldErrors :: !FieldErrors
  , statusBanner :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

data Action
  = SetTitle !MisoString
  | SetSummary !MisoString
  | ClearSummary
  | SetBody !MisoString
  | SubmitCreate
  | ClearNoteSummary !NoteId
  | NoteCreated !(Either ApiClientError NoteDto)
  | NotePatched !(Either ApiClientError NoteDto)
  deriving stock (Eq, Show)

initialModelFromProps :: NotesPageProps -> Model
initialModelFromProps props =
  Model
    { csrfToken = props.csrfToken
    , notes = props.notes
    , draftTitle = ""
    , draftSummary = mkPatchDraft Nothing
    , draftBody = ""
    , fieldErrors = emptyFieldErrors
    , statusBanner = Nothing
    }

updateModel :: Action -> Effect () () Model Action
updateModel action = do
  m <- get
  case action of
    SetTitle raw ->
      put m {draftTitle = fromMisoString raw}
    SetSummary raw ->
      let txt = fromMisoString raw
          nextSummary =
            if T.null (T.strip txt)
              then clearPatchDraft m.draftSummary
              else editPatchDraft txt m.draftSummary
       in put m {draftSummary = nextSummary}
    ClearSummary ->
      put m {draftSummary = clearPatchDraft m.draftSummary}
    SetBody raw ->
      put m {draftBody = fromMisoString raw}
    SubmitCreate ->
      let summaryVal = case toPatchValue m.draftSummary of
            Set s -> Just s
            _ -> Nothing
          req =
            CreateNoteRequest
              { title = m.draftTitle
              , summary = summaryVal
              , body = m.draftBody
              }
       in case validateCreateNote req of
            VFailure errs ->
              put m {fieldErrors = errs, statusBanner = Just "Please fix the highlighted fields."}
            VSuccess _ -> do
              put m {fieldErrors = emptyFieldErrors, statusBanner = Just "Saving note..."}
              postContract "/api/notes" m.csrfToken req NoteCreated
    ClearNoteSummary nid ->
      let patchReq = PatchNoteRequest {title = Keep, summary = Clear, body = Keep}
          url = "/api/notes/" <> T.pack (show nid.unNoteId)
       in patchContract url m.csrfToken patchReq NotePatched
    NoteCreated (Left err) ->
      handleApiError m err
    NoteCreated (Right saved) ->
      let replaced = replaceOrAppend saved m.notes
       in put
            m
              { notes = replaced
              , draftTitle = ""
              , draftSummary = mkPatchDraft Nothing
              , draftBody = ""
              , fieldErrors = emptyFieldErrors
              , statusBanner = Just ("Created note #" <> T.pack (show saved.id.unNoteId))
              }
    NotePatched (Left err) ->
      handleApiError m err
    NotePatched (Right saved) ->
      let replaced = replaceOrAppend saved m.notes
       in put
            m
              { notes = replaced
              , statusBanner = Just ("Updated note #" <> T.pack (show saved.id.unNoteId))
              }
  where
    handleApiError :: Model -> ApiClientError -> Effect () () Model Action
    handleApiError m = \case
      ApiValidationError errs ->
        put m {fieldErrors = errs, statusBanner = Just "Validation failed."}
      ApiHttpError code msg ->
        put m {statusBanner = Just ("Request failed (" <> T.pack (show code) <> "): " <> msg)}
      ApiDecodeError msg ->
        put m {statusBanner = Just ("Decode error: " <> msg)}

replaceOrAppend :: NoteDto -> [NoteDto] -> [NoteDto]
replaceOrAppend saved [] = [saved]
replaceOrAppend saved (x : xs)
  | x.id == saved.id = saved : xs
  | otherwise = x : replaceOrAppend saved xs

viewModel :: Model -> View () () Model Action
viewModel m =
  let errs = firstFieldErrors m.fieldErrors
      renderErr k =
        case Map.lookup k errs of
          Nothing -> span_ [] []
          Just msg -> span_ [] [text (ms msg)]
   in div_
        []
        [ h1_ [] [text "Haskavel Miso Notes"]
        , maybe (div_ [] []) (\msg -> p_ [] [text (ms msg)]) m.statusBanner
        , form_
            [onSubmit SubmitCreate]
            [ div_
                []
                [ input_
                    [ type_ "text"
                    , placeholder_ "Note title"
                    , value_ (ms m.draftTitle)
                    , onInput SetTitle
                    ]
                , renderErr "title"
                ]
            , div_
                []
                [ input_
                    [ type_ "text"
                    , placeholder_ "Optional summary"
                    , value_ (maybe "" ms (case toPatchValue m.draftSummary of Set s -> Just s; _ -> Nothing))
                    , onInput SetSummary
                    ]
                , button_ [type_ "button", onClick ClearSummary] [text "Clear summary"]
                , renderErr "summary"
                ]
            , div_
                []
                [ textarea_
                    [ placeholder_ "Note body"
                    , value_ (ms m.draftBody)
                    , onInput SetBody
                    ]
                , renderErr "body"
                ]
            , button_ [type_ "submit"] [text "Create Note"]
            ]
        , h2_ [] [text "Notes"]
        , ul_ [] (map renderNote m.notes)
        ]
  where
    renderNote n =
      li_
        []
        [ p_ [] [text (ms n.title)]
        , maybe (span_ [] []) (\s -> p_ [] [text (ms s)]) n.summary
        , p_ [] [text (ms n.body)]
        , button_
            [type_ "button", onClick (ClearNoteSummary n.id)]
            [text "Clear summary via PATCH"]
        ]

notesApp :: NotesPageProps -> App Model Action
notesApp props = component (initialModelFromProps props) updateModel viewModel

foreign export javascript "hs_start" main :: IO ()

main :: IO ()
main = do
  eProps <- hydratePropsFromScript @NotesPageProps "app"
  let initialProps =
        either
          (const (NotesPageProps {csrfToken = "", notes = []}))
          id
          eProps
  startApp defaultEvents (notesApp initialProps)
