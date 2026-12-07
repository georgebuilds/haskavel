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

import Control.Exception (
  SomeAsyncException,
  SomeException,
  catch,
  displayException,
  fromException,
  onException,
  throwIO,
 )
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_, toList)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (HasContract, decodeContract, encodeContract)
import Haskavel.Contract.Validation (FieldErrors (..))
import Miso.DSL (
  FromJSVal (..),
  Function (..),
  JSVal,
  asyncCallback1,
  create,
  freeFunction,
  isNull,
  isUndefined,
  jsg2,
  setField,
  (!),
  (#),
 )
import Miso.Effect (Effect, withSink)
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
    let mJsonBody =
          fmap (TE.decodeUtf8Lenient . LBS.toStrict . encodeContract) mBody
    sendBrowserFetch method url mCsrf mJsonBody $ \case
      Left netErr ->
        sink (onResult (Left (ApiHttpError 0 netErr)))
      Right (code, bodyTxt)
        | code >= 200 && code < 300 ->
            sink (onResult (decodeSuccessBody bodyTxt))
        | otherwise ->
            sink (onResult (Left (classifyHttpError code bodyTxt)))

getContract ::
  HasContract res =>
  Text ->
  (Either ApiClientError res -> action) ->
  Effect context props model action
getContract url onResult =
  withSink $ \sink ->
    sendBrowserFetch "GET" url Nothing Nothing $ \case
      Left netErr ->
        sink (onResult (Left (ApiHttpError 0 netErr)))
      Right (code, bodyTxt)
        | code >= 200 && code < 300 ->
            sink (onResult (decodeSuccessBody bodyTxt))
        | otherwise ->
            sink (onResult (Left (classifyHttpError code bodyTxt)))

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

isNullish :: JSVal -> IO Bool
isNullish v = (||) <$> isNull v <*> isUndefined v

extractJsErrorMessage :: JSVal -> IO Text
extractJsErrorMessage errVal = do
  nullish <- isNullish errVal
  if nullish
    then pure "Network request failed"
    else do
      msgVal <- errVal ! ("message" :: MisoString)
      missingMsg <- isNullish msgVal
      mMsg <- if missingMsg then pure Nothing else fromJSVal @MisoString msgVal
      case mMsg of
        Just m | not (T.null (fromMisoString m)) -> pure (fromMisoString m)
        _ -> do
          mStr <- fromJSVal @MisoString errVal
          pure (maybe "Network request failed" fromMisoString mStr)

{- | Invokes browser @fetch(url, init)@ directly and always reads @response.text()@
regardless of HTTP status so HTTP 422 validation envelopes survive into Haskell.
-}
sendBrowserFetch ::
  Text ->
  Text ->
  Maybe Text ->
  Maybe Text ->
  (Either Text (Int, Text) -> IO ()) ->
  IO ()
sendBrowserFetch method url mCsrf mJsonBody onDone =
  runFetch `catch` \(ex :: SomeException) ->
    onDone (Left (T.pack (displayException ex)))
  where
    runFetch :: IO ()
    runFetch = do
      headersObj <- create
      setField headersObj ("Accept" :: MisoString) ("application/json" :: MisoString)
      for_ mJsonBody $ \_ ->
        setField headersObj ("Content-Type" :: MisoString) ("application/json" :: MisoString)
      for_ mCsrf $ \tok ->
        setField headersObj ("X-CSRF-Token" :: MisoString) (ms tok :: MisoString)

      initObj <- create
      setField initObj ("method" :: MisoString) (ms method :: MisoString)
      setField initObj ("credentials" :: MisoString) ("same-origin" :: MisoString)
      setField initObj ("headers" :: MisoString) headersObj
      for_ mJsonBody $ \jsonTxt ->
        setField initObj ("body" :: MisoString) (ms jsonTxt :: MisoString)

      promise <- jsg2 ("fetch" :: MisoString) (ms url :: MisoString) initObj
      attachPromiseHandlers
        promise
        ( \respVal -> do
            statusVal <- respVal ! ("status" :: MisoString)
            statusNull <- isNullish statusVal
            code <-
              if statusNull
                then pure 0
                else fromMaybe 0 <$> fromJSVal @Int statusVal
            textPromise <- respVal # ("text" :: MisoString) $ ([] :: [JSVal])
            attachPromiseHandlers
              textPromise
              ( \bodyVal -> do
                  bodyNull <- isNullish bodyVal
                  mBodyTxt <- if bodyNull then pure Nothing else fromJSVal @MisoString bodyVal
                  onDone (Right (code, maybe "" fromMisoString mBodyTxt))
              )
              ( \bodyErr -> do
                  msg <- extractJsErrorMessage bodyErr
                  onDone (Left msg)
              )
        )
        ( \fetchErr -> do
            msg <- extractJsErrorMessage fetchErr
            onDone (Left msg)
        )

    attachPromiseHandlers :: JSVal -> (JSVal -> IO ()) -> (JSVal -> IO ()) -> IO ()
    attachPromiseHandlers promise onFulfill onReject = do
      cbsRef <- newIORef ([] :: [Function])
      let releaseBoth = do
            cbs <- readIORef cbsRef
            writeIORef cbsRef []
            for_ cbs freeFunction
          guardCallback act =
            act `catch` \(ex :: SomeException) ->
              case fromException @SomeAsyncException ex of
                Just _ -> throwIO ex
                Nothing -> onDone (Left (T.pack (displayException ex)))
      fulfillCb <- asyncCallback1 $ \val -> do
        releaseBoth
        guardCallback (onFulfill val)
      rejectCb <- asyncCallback1 $ \err -> do
        releaseBoth
        guardCallback (onReject err)
      writeIORef cbsRef [Function fulfillCb, Function rejectCb]
      _ <- (promise # ("then" :: MisoString) $ [fulfillCb, rejectCb]) `onException` releaseBoth
      pure ()

decodeSuccessBody :: HasContract res => Text -> Either ApiClientError res
decodeSuccessBody bodyTxt =
  let rawBytes = LBS.fromStrict (TE.encodeUtf8 bodyTxt)
   in case decodeContract rawBytes of
        Left err -> Left (ApiDecodeError (T.pack err))
        Right val -> Right val

classifyHttpError :: Int -> Text -> ApiClientError
classifyHttpError code rawTxt =
  let rawBytes = LBS.fromStrict (TE.encodeUtf8 rawTxt)
   in if code == 422
        then case parseValidationErrors rawBytes of
          Just errs -> ApiValidationError errs
          Nothing -> ApiHttpError code rawTxt
        else ApiHttpError code rawTxt

parseValidationErrors :: LBS.ByteString -> Maybe FieldErrors
parseValidationErrors raw =
  case eitherDecode @Value raw of
    Right (Object top)
      | Just (Object errMap) <- KM.lookup "errors" top ->
          let extractMsgs :: Value -> [Text]
              extractMsgs (String msg) = [msg]
              extractMsgs (Array vec) = [msg | String msg <- toList vec]
              extractMsgs _ = []
              pairs =
                [ (Key.toText k, msgs)
                | (k, v) <- KM.toList errMap
                , let msgs = extractMsgs v
                , not (null msgs)
                ]
           in if null pairs
                then Nothing
                else Just (FieldErrors (Map.fromList pairs))
    _ -> Nothing
