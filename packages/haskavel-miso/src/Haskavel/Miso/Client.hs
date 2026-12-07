{- |
Module      : Haskavel.Miso.Client
Description : CSRF-aware typed fetch helpers over ViaContract JSON for Haskavel Miso/WASM clients.
License     : MIT

Sends typed 'HasContract' payloads with @X-CSRF-Token@, @Content-Type: application/json@,
and @Accept: application/json@, decoding successful responses via 'decodeContract'
and mapping HTTP 422 JSON envelopes into 'Haskavel.Contract.Validation.FieldErrors'.
-}
module Haskavel.Miso.Client (
  ApiClientError (..),
  requestContract,
  getContract,
  postContract,
  patchContract,
) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (HasContract, decodeContract, encodeContract)
import Haskavel.Contract.Validation (FieldErrors (..))
import Miso.DSL (ToJSVal (..))
import Miso.Effect (Effect, withSink)
import Miso.Fetch (CONTENT_TYPE (..), Response (..), fetch)
import Miso.String (MisoString, fromMisoString, ms)

data ApiClientError
  = ApiValidationError !FieldErrors
  | ApiHttpError !Int !Text
  | ApiDecodeError !Text
  deriving stock (Eq, Show)

-- | Sends an HTTP request with optional CSRF token and typed JSON body/response contracts.
requestContract ::
  (HasContract req, HasContract res) =>
  Text ->
  Text ->
  Maybe Text ->
  Maybe req ->
  (Either ApiClientError res -> action) ->
  Effect context props model action
requestContract method url mCsrf mBody onResult =
  withSink $ \sink -> do
    mBodyVal <-
      case mBody of
        Nothing -> pure Nothing
        Just payload -> do
          let jsonText = TE.decodeUtf8Lenient (LBS.toStrict (encodeContract payload))
          Just <$> toJSVal (ms jsonText :: MisoString)
    let baseHeaders =
          [ ("Accept", "application/json")
          , ("Content-Type", "application/json")
          ]
        csrfHeader =
          case mCsrf of
            Nothing -> []
            Just tok -> [("X-CSRF-Token", ms tok)]
    fetch
      (ms url)
      (ms method)
      mBodyVal
      (baseHeaders <> csrfHeader)
      (\resp -> sink (onResult (decodeSuccessResponse resp)))
      (\resp -> sink (onResult (Left (classifyErrorResponse resp))))
      TEXT

getContract ::
  HasContract res =>
  Text ->
  (Either ApiClientError res -> action) ->
  Effect context props model action
getContract url onResult =
  withSink $ \sink ->
    fetch
      (ms url)
      "GET"
      Nothing
      [("Accept", "application/json")]
      (\resp -> sink (onResult (decodeSuccessResponse resp)))
      (\resp -> sink (onResult (Left (classifyErrorResponse resp))))
      TEXT

postContract ::
  (HasContract req, HasContract res) =>
  Text ->
  Text ->
  req ->
  (Either ApiClientError res -> action) ->
  Effect context props model action
postContract url csrfToken payload =
  requestContract "POST" url (Just csrfToken) (Just payload)

patchContract ::
  (HasContract req, HasContract res) =>
  Text ->
  Text ->
  req ->
  (Either ApiClientError res -> action) ->
  Effect context props model action
patchContract url csrfToken payload =
  requestContract "PATCH" url (Just csrfToken) (Just payload)

decodeSuccessResponse :: HasContract res => Response MisoString -> Either ApiClientError res
decodeSuccessResponse resp =
  let rawBytes = LBS.fromStrict (TE.encodeUtf8 (fromMisoString resp.body))
   in case decodeContract rawBytes of
        Left err -> Left (ApiDecodeError (T.pack err))
        Right val -> Right val

classifyErrorResponse :: Response MisoString -> ApiClientError
classifyErrorResponse resp =
  let code = maybe 0 id resp.status
      rawTxt = fromMisoString resp.body
      rawBytes = LBS.fromStrict (TE.encodeUtf8 rawTxt)
   in if code == 422
        then case parseValidationErrors rawBytes of
          Just errs -> ApiValidationError errs
          Nothing -> ApiHttpError code rawTxt
        else
          ApiHttpError
            code
            (maybe rawTxt fromMisoString resp.errorMessage)

parseValidationErrors :: LBS.ByteString -> Maybe FieldErrors
parseValidationErrors raw =
  case eitherDecode @Value raw of
    Right (Object top)
      | Just (Object errMap) <- KM.lookup "errors" top ->
          let pairs =
                [ (Key.toText k, [msg])
                | (k, String msg) <- KM.toList errMap
                ]
           in Just (FieldErrors (Map.fromList pairs))
    _ -> Nothing
