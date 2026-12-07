module Main (main) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, stateTVar)
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Domain.Notes (
  CreateNoteRequest,
  NoteDto (..),
  NoteId (..),
  NotesPageProps (..),
  PatchNoteRequest,
  ValidatedCreateNote (..),
  applyNotePatch,
  validateCreateNote,
  validatePatchNote,
 )
import Haskavel.Contract (decodeContract, encodeContract, escapeJsonForScriptTag)
import Haskavel.Contract.Validation (Validation (..), firstFieldErrors)
import Network.HTTP.Types (
  hContentType,
  methodGet,
  methodPatch,
  methodPost,
  status200,
  status201,
  status400,
  status403,
  status404,
  status422,
 )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Text.Read (readMaybe)

data NotesStore = NotesStore
  { nextId :: !Int64
  , items :: ![NoteDto]
  }

demoCsrfToken :: Text
demoCsrfToken = "miso-notes-demo-csrf-token"

renderHydratedHtml :: NotesPageProps -> LazyByteString
renderHydratedHtml props =
  let safeJson = escapeJsonForScriptTag (encodeContract props)
   in LBS.concat
        [ "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
        , "<meta name=\"csrf-token\" content=\""
        , LBS.fromStrict (TE.encodeUtf8 props.csrfToken)
        , "\"><title>Haskavel Miso Notes</title></head><body>"
        , "<div id=\"app\"></div>"
        , "<script type=\"application/json\" data-miso-props=\"app\">"
        , safeJson
        , "</script>"
        , "<script type=\"module\" src=\"/static/miso-notes.js\"></script>"
        , "</body></html>"
        ]

hasValidCsrf :: Wai.Request -> Bool
hasValidCsrf req =
  lookup "X-CSRF-Token" (Wai.requestHeaders req) == Just (TE.encodeUtf8 demoCsrfToken)

jsonResponse :: Int -> LazyByteString -> Wai.Response
jsonResponse code body =
  let st = case code of
        201 -> status201
        400 -> status400
        403 -> status403
        404 -> status404
        422 -> status422
        _ -> status200
   in Wai.responseLBS st [(hContentType, "application/json; charset=utf-8")] body

mkApp :: TVar NotesStore -> Wai.Application
mkApp storeVar req respond =
  case (Wai.requestMethod req, Wai.pathInfo req) of
    (m, [])
      | m == methodGet -> do
          st <- readTVarIO storeVar
          let props = NotesPageProps {csrfToken = demoCsrfToken, notes = st.items}
          respond
            (Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")] (renderHydratedHtml props))
    (m, ["api", "notes"])
      | m == methodGet -> do
          st <- readTVarIO storeVar
          respond (jsonResponse 200 (encode st.items))
    (m, ["api", "notes"])
      | m == methodPost ->
          if not (hasValidCsrf req)
            then respond (jsonResponse 403 (encode (object ["error" .= ("Invalid X-CSRF-Token" :: Text)])))
            else do
              body <- Wai.strictRequestBody req
              case decodeContract @CreateNoteRequest body of
                Left err ->
                  respond (jsonResponse 400 (encode (object ["error" .= T.pack err])))
                Right rawReq ->
                  case validateCreateNote rawReq of
                    VFailure errs ->
                      respond (jsonResponse 422 (encode (object ["errors" .= firstFieldErrors errs])))
                    VSuccess valid -> do
                      created <- atomically $ stateTVar storeVar $ \st ->
                        let note =
                              NoteDto
                                { id = NoteId st.nextId
                                , title = valid.title
                                , summary = valid.summary
                                , body = valid.body
                                }
                         in (note, st {nextId = st.nextId + 1, items = st.items <> [note]})
                      respond (jsonResponse 201 (encodeContract created))
    (m, ["api", "notes", rawId])
      | m == methodPatch ->
          if not (hasValidCsrf req)
            then respond (jsonResponse 403 (encode (object ["error" .= ("Invalid X-CSRF-Token" :: Text)])))
            else case readMaybe @Int64 (T.unpack rawId) of
              Nothing ->
                respond (jsonResponse 404 (encode (object ["error" .= ("Note not found" :: Text)])))
              Just nid -> do
                body <- Wai.strictRequestBody req
                case decodeContract @PatchNoteRequest body of
                  Left err ->
                    respond (jsonResponse 400 (encode (object ["error" .= T.pack err])))
                  Right rawPatch ->
                    case validatePatchNote rawPatch of
                      VFailure errs ->
                        respond (jsonResponse 422 (encode (object ["errors" .= firstFieldErrors errs])))
                      VSuccess validPatch -> do
                        mUpdated <- atomically $ stateTVar storeVar $ \st ->
                          let targetId = NoteId nid
                              go [] = (Nothing, [])
                              go (x : xs)
                                | x.id == targetId =
                                    let nextNote = applyNotePatch validPatch x
                                     in (Just nextNote, nextNote : xs)
                                | otherwise =
                                    let (foundRest, rest) = go xs
                                     in (foundRest, x : rest)
                              (found, nextItems) = go st.items
                           in (found, st {items = nextItems})
                        case mUpdated of
                          Nothing ->
                            respond (jsonResponse 404 (encode (object ["error" .= ("Note not found" :: Text)])))
                          Just updated ->
                            respond (jsonResponse 200 (encodeContract updated))
    _ ->
      respond (jsonResponse 404 (encode (object ["error" .= ("Not found" :: Text)])))

main :: IO ()
main = do
  storeVar <-
    newTVarIO
      NotesStore
        { nextId = 2
        , items =
            [ NoteDto
                { id = NoteId 1
                , title = "Welcome to Haskavel + Miso"
                , summary = Just "Shared contracts compiled on native GHC and WebAssembly"
                , body = "Edit or patch this note using zero-codegen ViaContract DTOs."
                }
            ]
        }
  putStrLn "miso-notes-server listening on http://127.0.0.1:8081"
  Warp.run 8081 (mkApp storeVar)
