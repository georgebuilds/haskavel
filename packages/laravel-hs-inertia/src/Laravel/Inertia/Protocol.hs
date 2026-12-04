module Laravel.Inertia.Protocol (
  inertiaHeader,
  inertiaVersionHeader,
  inertiaPartialDataHeader,
  inertiaPartialExceptHeader,
  inertiaPartialComponentHeader,
  inertiaLocationHeader,
  inertiaErrorBagHeader,
  isInertiaRequest,
  isAssetVersionMismatch,
  checkAssetVersionConflict,
  filterPartialProps,
  escapeJsonForScriptTag,
  buildPageEnvelope,
  renderInertiaDocument,
) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Network.HTTP.Types (Header, HeaderName, RequestHeaders, status409)
import Network.Wai qualified as Wai

inertiaHeader :: HeaderName
inertiaHeader = "X-Inertia"

inertiaVersionHeader :: HeaderName
inertiaVersionHeader = "X-Inertia-Version"

inertiaPartialDataHeader :: HeaderName
inertiaPartialDataHeader = "X-Inertia-Partial-Data"

inertiaPartialExceptHeader :: HeaderName
inertiaPartialExceptHeader = "X-Inertia-Partial-Except"

inertiaPartialComponentHeader :: HeaderName
inertiaPartialComponentHeader = "X-Inertia-Partial-Component"

inertiaLocationHeader :: HeaderName
inertiaLocationHeader = "X-Inertia-Location"

inertiaErrorBagHeader :: HeaderName
inertiaErrorBagHeader = "X-Inertia-Error-Bag"

isInertiaRequest :: RequestHeaders -> Bool
isInertiaRequest headers =
  lookup inertiaHeader headers == Just ("true" :: ByteString)

isAssetVersionMismatch :: Text -> RequestHeaders -> Bool
isAssetVersionMismatch serverVersion headers =
  case lookup inertiaVersionHeader headers of
    Nothing -> False
    Just clientVersion -> clientVersion /= TE.encodeUtf8 serverVersion

{- | On an Inertia visit with a mismatched X-Inertia-Version header, short-circuits
with HTTP 409 Conflict, X-Inertia-Location pointing at the requested URL, and an empty body.
-}
checkAssetVersionConflict :: Text -> Wai.Request -> [Header] -> Maybe Wai.Response
checkAssetVersionConflict serverVersion req cookieHdrs =
  let hdrs = Wai.requestHeaders req
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
   in if isInertiaRequest hdrs && isAssetVersionMismatch serverVersion hdrs
        then Just (Wai.responseLBS status409 ((inertiaLocationHeader, rawUrlBytes) : cookieHdrs) "")
        else Nothing

preservedSharedPropKeys :: Set Text
preservedSharedPropKeys = Set.fromList ["errors", "flash", "csrfToken"]

{- | Filters page props on X-Inertia-Partial-Data or X-Inertia-Partial-Except
only when X-Inertia-Partial-Component matches the target page component.
Always preserves errors, flash, and csrfToken.
-}
filterPartialProps :: Bool -> Text -> RequestHeaders -> Aeson.Object -> Aeson.Object
filterPartialProps isInertia compName hdrs baseObj
  | not isInertia = baseObj
  | lookup inertiaPartialComponentHeader hdrs /= Just (TE.encodeUtf8 compName) = baseObj
  | Just onlyRaw <- lookup inertiaPartialDataHeader hdrs =
      let wanted = Set.union preservedSharedPropKeys (parseCsvKeys onlyRaw)
       in KM.filterWithKey (\k _ -> Set.member (Key.toText k) wanted) baseObj
  | Just exceptRaw <- lookup inertiaPartialExceptHeader hdrs =
      let excluded = Set.difference (parseCsvKeys exceptRaw) preservedSharedPropKeys
       in KM.filterWithKey (\k _ -> not (Set.member (Key.toText k) excluded)) baseObj
  | otherwise = baseObj
  where
    parseCsvKeys :: ByteString -> Set Text
    parseCsvKeys =
      Set.fromList . filter (not . T.null) . map T.strip . T.splitOn "," . TE.decodeUtf8Lenient

-- | Escapes <, >, and & inside embedded JSON payloads so </script> injection cannot break out.
escapeJsonForScriptTag :: LazyByteString -> LazyByteString
escapeJsonForScriptTag = Builder.toLazyByteString . LBS.foldr step mempty
  where
    step :: Word8 -> Builder.Builder -> Builder.Builder
    step 0x3C acc = Builder.byteString "\\u003c" <> acc
    step 0x3E acc = Builder.byteString "\\u003e" <> acc
    step 0x26 acc = Builder.byteString "\\u0026" <> acc
    step byte acc = Builder.word8 byte <> acc

buildPageEnvelope :: Text -> Value -> Text -> Text -> Value
buildPageEnvelope compName mergedProps urlTxt versionTxt =
  object
    [ "component" .= compName
    , "props" .= mergedProps
    , "url" .= urlTxt
    , "version" .= versionTxt
    , "clearHistory" .= False
    , "encryptHistory" .= False
    ]

{- | Minimal framework-agnostic HTML5 root document rendered directly with bytestring
without any template engine or frontend framework dependency.
-}
renderInertiaDocument :: Value -> Maybe LazyByteString -> LazyByteString
renderInertiaDocument pageObj mCompanion =
  let escapedJson = escapeJsonForScriptTag (Aeson.encode pageObj)
      companionBlock = maybe "" id mCompanion
   in "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Laravel Haskell</title></head><body><div id=\"app\"></div>"
        <> companionBlock
        <> "<script type=\"application/json\" data-page=\"app\">"
        <> escapedJson
        <> "</script></body></html>"
