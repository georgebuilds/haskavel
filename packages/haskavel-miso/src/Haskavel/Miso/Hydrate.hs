{- |
Module      : Haskavel.Miso.Hydrate
Description : Browser-side XSS-safe hydration decoder for Haskavel Miso/WASM clients.
License     : MIT

Reads initial page props serialized by the server into
@\<script type="application/json" data-miso-props="KEY"\>@ using
'Haskavel.Contract.escapeJsonForScriptTag' and decodes them with
'Haskavel.Contract.decodeContract'.
-}
module Haskavel.Miso.Hydrate (
  decodeHydrationJson,
  renderHydrationScriptTag,
  hydratePropsFromScript,
  readCsrfMetaToken,
) where

import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Contract (HasContract, decodeContract, encodeContract, escapeJsonForScriptTag)
import Miso.DSL (FromJSVal (..), JSVal, isNull, isUndefined, jsg, (!), (#))
import Miso.String (MisoString, fromMisoString, ms)

escapeHtmlAttr :: Text -> Text
escapeHtmlAttr =
  T.concatMap $ \case
    '&' -> "&amp;"
    '"' -> "&quot;"
    '\'' -> "&#39;"
    '<' -> "&lt;"
    '>' -> "&gt;"
    c -> T.singleton c

escapeCssAttrValue :: Text -> Text
escapeCssAttrValue =
  T.concatMap $ \case
    '\\' -> "\\\\"
    '"' -> "\\\""
    '\n' -> "\\a "
    '\r' -> "\\d "
    '\0' -> "\\fffd "
    c -> T.singleton c

isNullish :: JSVal -> IO Bool
isNullish v = (||) <$> isNull v <*> isUndefined v

-- | Decodes raw JSON bytes from a hydration script element using 'HasContract'.
decodeHydrationJson :: HasContract a => LazyByteString -> Either Text a
decodeHydrationJson raw =
  case decodeContract raw of
    Left err -> Left (T.pack err)
    Right val -> Right val

{- | Renders an XSS-safe @\<script type="application/json" data-miso-props="KEY"\>@
hydration element using 'escapeJsonForScriptTag'.
-}
renderHydrationScriptTag :: HasContract a => Text -> a -> LazyByteString
renderHydrationScriptTag propsKey payload =
  LBS.concat
    [ "<script type=\"application/json\" data-miso-props=\""
    , LBS.fromStrict (TE.encodeUtf8 (escapeHtmlAttr propsKey))
    , "\">"
    , escapeJsonForScriptTag (encodeContract payload)
    , "</script>"
    ]

{- | Reads and decodes initial props from
@script[type="application/json"][data-miso-props="KEY"]@ in the live browser DOM.
-}
hydratePropsFromScript :: HasContract a => Text -> IO (Either Text a)
hydratePropsFromScript propsKey = do
  let selector :: MisoString
      selector =
        ms ("script[type=\"application/json\"][data-miso-props=\"" <> escapeCssAttrValue propsKey <> "\"]")
  doc <- jsg ("document" :: MisoString)
  el <- doc # ("querySelector" :: MisoString) $ [selector]
  missingEl <- isNullish el
  if missingEl
    then pure (Left ("Missing hydration script element for data-miso-props=\"" <> propsKey <> "\"."))
    else do
      rawVal <- el ! ("textContent" :: MisoString)
      missingText <- isNullish rawVal
      if missingText
        then pure (Left ("Missing hydration script element for data-miso-props=\"" <> propsKey <> "\"."))
        else do
          mRaw <- fromJSVal @MisoString rawVal
          case mRaw of
            Nothing ->
              pure (Left ("Missing hydration script element for data-miso-props=\"" <> propsKey <> "\"."))
            Just misoTxt ->
              let utf8Bytes = LBS.fromStrict (TE.encodeUtf8 (fromMisoString misoTxt))
               in pure (decodeHydrationJson utf8Bytes)

-- | Reads the server-issued CSRF token from @meta[name="csrf-token"]@ if present.
readCsrfMetaToken :: IO (Maybe Text)
readCsrfMetaToken = do
  doc <- jsg ("document" :: MisoString)
  el <- doc # ("querySelector" :: MisoString) $ ["meta[name=\"csrf-token\"]" :: MisoString]
  missingEl <- isNullish el
  if missingEl
    then pure Nothing
    else do
      rawVal <- el ! ("content" :: MisoString)
      missingVal <- isNullish rawVal
      if missingVal
        then pure Nothing
        else do
          mVal <- fromJSVal @MisoString rawVal
          pure $ case mVal of
            Nothing -> Nothing
            Just s ->
              let txt = T.strip (fromMisoString s)
               in if T.null txt then Nothing else Just txt
