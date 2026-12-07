module Main (main) where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, stateTVar)
import Control.Exception (IOException, try)
import Data.Aeson (encode, object, (.=))
import Data.Bits (xor, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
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
  status413,
  status422,
 )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.IO (IOMode (ReadMode), withBinaryFile)
import Text.Read (readMaybe)

data NotesStore = NotesStore
  { nextId :: !Int64
  , items :: ![NoteDto]
  }

maxRequestBodyBytes :: Int
maxRequestBodyBytes = 65536

generateCsrfToken :: IO Text
generateCsrfToken = do
  raw <- withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 32)
  pure (T.pack (concatMap toHex2 (BS.unpack raw)))
  where
    toHex2 :: Word8 -> String
    toHex2 b =
      let s = showHex b ""
       in if length s == 1 then '0' : s else s

constantTimeEq :: ByteString -> ByteString -> Bool
constantTimeEq a b
  | BS.length a /= BS.length b = False
  | otherwise =
      BS.foldl' (.|.) 0 (BS.pack (BS.zipWith xor a b)) == 0

escapeHtmlAttr :: Text -> Text
escapeHtmlAttr =
  T.concatMap $ \case
    '&' -> "&amp;"
    '"' -> "&quot;"
    '\'' -> "&#39;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    c -> T.singleton c

readBoundedBody :: Int -> Wai.Request -> IO (Either () LazyByteString)
readBoundedBody limit req = go 0 []
  where
    go :: Int -> [ByteString] -> IO (Either () LazyByteString)
    go acc chunks = do
      chunk <- Wai.getRequestBodyChunk req
      if BS.null chunk
        then pure (Right (LBS.fromChunks (reverse chunks)))
        else
          let nextAcc = acc + BS.length chunk
           in if nextAcc > limit
                then pure (Left ())
                else go nextAcc (chunk : chunks)

renderHydratedHtml :: NotesPageProps -> LazyByteString
renderHydratedHtml props =
  let safeJson = escapeJsonForScriptTag (encodeContract props)
   in LBS.concat
        [ "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">"
        , "<meta name=\"csrf-token\" content=\""
        , LBS.fromStrict (TE.encodeUtf8 (escapeHtmlAttr props.csrfToken))
        , "\"><title>Haskavel Miso Notes</title></head><body>"
        , "<div id=\"app\"></div>"
        , "<script type=\"application/json\" data-miso-props=\"app\">"
        , safeJson
        , "</script>"
        , "<script type=\"module\" src=\"/static/miso-notes.js\"></script>"
        , "</body></html>"
        ]

hasValidCsrf :: ByteString -> Wai.Request -> Bool
hasValidCsrf expectedToken req =
  case lookup "X-CSRF-Token" (Wai.requestHeaders req) of
    Just supplied -> constantTimeEq expectedToken supplied
    Nothing -> False

jsonResponse :: Int -> LazyByteString -> Wai.Response
jsonResponse code body =
  let st = case code of
        201 -> status201
        400 -> status400
        403 -> status403
        404 -> status404
        413 -> status413
        422 -> status422
        _ -> status200
   in Wai.responseLBS st [(hContentType, "application/json; charset=utf-8")] body

serveStaticAsset :: Maybe FilePath -> Text -> IO (Maybe (ByteString, LazyByteString))
serveStaticAsset Nothing _ = pure Nothing
serveStaticAsset (Just staticDir) assetName =
  case assetName of
    "miso-notes.js" -> loadFile "application/javascript; charset=utf-8" "miso-notes.js"
    "ghc_wasm_jsffi.js" -> loadFile "application/javascript; charset=utf-8" "ghc_wasm_jsffi.js"
    "miso-notes-client.wasm" -> loadFile "application/wasm" "miso-notes-client.wasm"
    _ -> pure Nothing
  where
    loadFile :: ByteString -> FilePath -> IO (Maybe (ByteString, LazyByteString))
    loadFile ctype fname = do
      eBytes <- try @IOException (LBS.readFile (staticDir <> "/" <> fname))
      pure (either (const Nothing) (Just . (ctype,)) eBytes)

mkApp :: Text -> Maybe FilePath -> TVar NotesStore -> Wai.Application
mkApp csrfToken mStaticDir storeVar req respond =
  let expectedCsrfBytes = TE.encodeUtf8 csrfToken
   in case (Wai.requestMethod req, Wai.pathInfo req) of
        (m, [])
          | m == methodGet -> do
              st <- readTVarIO storeVar
              let props = NotesPageProps {csrfToken = csrfToken, notes = st.items}
              respond
                (Wai.responseLBS status200 [(hContentType, "text/html; charset=utf-8")] (renderHydratedHtml props))
        (m, ["static", assetName])
          | m == methodGet -> do
              mAsset <- serveStaticAsset mStaticDir assetName
              case mAsset of
                Just (ctype, bytes) ->
                  respond (Wai.responseLBS status200 [(hContentType, ctype)] bytes)
                Nothing ->
                  respond
                    ( jsonResponse
                        404
                        ( encode
                            ( object
                                [ "error"
                                    .= ( "Static WASM bundle asset not found. Build miso-notes-client with cabal.project.wasm, run post-link.mjs, and set MISO_NOTES_STATIC_DIR." ::
                                           Text
                                       )
                                ]
                            )
                        )
                    )
        (m, ["api", "notes"])
          | m == methodGet -> do
              st <- readTVarIO storeVar
              respond (jsonResponse 200 (encode st.items))
        (m, ["api", "notes"])
          | m == methodPost ->
              if not (hasValidCsrf expectedCsrfBytes req)
                then respond (jsonResponse 403 (encode (object ["error" .= ("Invalid X-CSRF-Token" :: Text)])))
                else do
                  eBody <- readBoundedBody maxRequestBodyBytes req
                  case eBody of
                    Left () ->
                      respond
                        (jsonResponse 413 (encode (object ["error" .= ("Request body exceeds 64 KiB limit" :: Text)])))
                    Right body ->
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
              if not (hasValidCsrf expectedCsrfBytes req)
                then respond (jsonResponse 403 (encode (object ["error" .= ("Invalid X-CSRF-Token" :: Text)])))
                else case readMaybe @Int64 (T.unpack rawId) of
                  Nothing ->
                    respond (jsonResponse 404 (encode (object ["error" .= ("Note not found" :: Text)])))
                  Just nid -> do
                    eBody <- readBoundedBody maxRequestBodyBytes req
                    case eBody of
                      Left () ->
                        respond
                          (jsonResponse 413 (encode (object ["error" .= ("Request body exceeds 64 KiB limit" :: Text)])))
                      Right body ->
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
  csrfToken <- generateCsrfToken
  mStaticDir <- lookupEnv "MISO_NOTES_STATIC_DIR"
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
  let settings = Warp.setHost "127.0.0.1" (Warp.setPort 8081 Warp.defaultSettings)
  putStrLn "miso-notes-server listening on http://127.0.0.1:8081"
  Warp.runSettings settings (mkApp csrfToken mStaticDir storeVar)
