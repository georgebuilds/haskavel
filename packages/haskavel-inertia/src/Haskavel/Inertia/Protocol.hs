module Haskavel.Inertia.Protocol (
  -- * Protocol header constants
  hXInertia,
  hXInertiaVersion,
  hXInertiaLocation,
  hXInertiaPartialComponent,
  hXInertiaPartialData,
  hXInertiaPartialExcept,
  hXInertiaErrorBag,
  hVary,
  varyInertiaAcceptValue,

  -- * Backwards-compatible protocol header aliases
  inertiaHeader,
  inertiaVersionHeader,
  inertiaPartialDataHeader,
  inertiaPartialExceptHeader,
  inertiaPartialComponentHeader,
  inertiaLocationHeader,
  inertiaErrorBagHeader,

  -- * Shared props wire types (secret-free projection)
  SharedUser (..),
  SharedAuth (..),
  SharedFlash (..),
  SharedProps (..),
  sharedAuthFromPrincipal,
  sharedPropsToObject,

  -- * Inertia 3.11 liveProps wire builders
  LiveListenerSpec (..),
  LivePropSpec (..),
  liveProp,
  livePropWithThrottle,
  withLivePropsEnvelope,

  -- * Protocol helpers
  isInertiaRequest,
  isAssetVersionMismatch,
  checkAssetVersionConflict,
  filterPartialProps,
  mergeSharedProps,
  buildPageEnvelope,
  escapeJsonForScriptTag,
  renderInertiaDocument,
) where

import Data.Aeson (Object, ToJSON (..), Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Auth (Principal (..), isAuthenticated)
import Haskavel.Broadcast (Channel (..))
import Network.HTTP.Types (
  Header,
  HeaderName,
  RequestHeaders,
  methodGet,
  methodHead,
  status409,
 )
import Network.Wai qualified as Wai

hXInertia, hXInertiaVersion, hXInertiaLocation :: HeaderName
hXInertiaPartialComponent, hXInertiaPartialData, hXInertiaPartialExcept :: HeaderName
hXInertiaErrorBag, hVary :: HeaderName
hXInertia = "X-Inertia"
hXInertiaVersion = "X-Inertia-Version"
hXInertiaLocation = "X-Inertia-Location"
hXInertiaPartialComponent = "X-Inertia-Partial-Component"
hXInertiaPartialData = "X-Inertia-Partial-Data"
hXInertiaPartialExcept = "X-Inertia-Partial-Except"
hXInertiaErrorBag = "X-Inertia-Error-Bag"
hVary = "Vary"

varyInertiaAcceptValue :: ByteString
varyInertiaAcceptValue = "X-Inertia, Accept"

inertiaHeader :: HeaderName
inertiaHeader = hXInertia

inertiaVersionHeader :: HeaderName
inertiaVersionHeader = hXInertiaVersion

inertiaPartialDataHeader :: HeaderName
inertiaPartialDataHeader = hXInertiaPartialData

inertiaPartialExceptHeader :: HeaderName
inertiaPartialExceptHeader = hXInertiaPartialExcept

inertiaPartialComponentHeader :: HeaderName
inertiaPartialComponentHeader = hXInertiaPartialComponent

inertiaLocationHeader :: HeaderName
inertiaLocationHeader = hXInertiaLocation

inertiaErrorBagHeader :: HeaderName
inertiaErrorBagHeader = hXInertiaErrorBag

data SharedUser = SharedUser
  { id :: !Text
  , email :: !(Maybe Text)
  , displayName :: !(Maybe Text)
  , roles :: ![Text]
  , emailVerified :: !Bool
  }
  deriving stock (Eq, Show)

instance ToJSON SharedUser where
  toJSON u =
    object
      [ "id" .= u.id
      , "email" .= u.email
      , "displayName" .= u.displayName
      , "roles" .= u.roles
      , "emailVerified" .= u.emailVerified
      ]

newtype SharedAuth = SharedAuth
  { user :: Maybe SharedUser
  }
  deriving stock (Eq, Show)

instance ToJSON SharedAuth where
  toJSON a =
    object
      [ "user" .= a.user
      ]

data SharedFlash = SharedFlash
  { success :: !(Maybe Text)
  , notice :: !(Maybe Text)
  , error :: !(Maybe Text)
  , oldInput :: !(Map Text Text)
  }
  deriving stock (Eq, Show)

instance ToJSON SharedFlash where
  toJSON fl =
    object
      [ "success" .= fl.success
      , "notice" .= fl.notice
      , "error" .= fl.error
      , "oldInput" .= fl.oldInput
      ]

data SharedProps = SharedProps
  { auth :: !SharedAuth
  , flash :: !SharedFlash
  , errors :: !Object
  , csrfToken :: !Text
  , extra :: !Object
  }
  deriving stock (Eq, Show)

sharedAuthFromPrincipal :: Maybe Principal -> SharedAuth
sharedAuthFromPrincipal mPrincipal =
  SharedAuth $ do
    p <- mPrincipal
    if isAuthenticated p
      then
        Just
          SharedUser
            { id = p.principalId
            , email = p.principalEmail
            , displayName = p.principalDisplayName
            , roles = p.principalRoles
            , emailVerified = p.principalEmailVerified
            }
      else Nothing

sharedPropsToObject :: SharedProps -> Object
sharedPropsToObject shared =
  KM.fromList
    [ ("auth", toJSON shared.auth)
    , ("flash", toJSON shared.flash)
    , ("errors", Object shared.errors)
    , ("csrfToken", String shared.csrfToken)
    ]

{- | Merges filtered page props with shared props.
Reserved shared keys ("auth", "flash", "errors", "csrfToken") always take precedence over
accidental page-level collisions and survive partial-reload filtering.
-}
mergeSharedProps :: Object -> SharedProps -> Value
mergeSharedProps pageObj shared =
  Object $
    KM.union
      (sharedPropsToObject shared)
      (KM.union pageObj shared.extra)

isInertiaRequest :: RequestHeaders -> Bool
isInertiaRequest headers =
  lookup hXInertia headers == Just ("true" :: ByteString)

isAssetVersionMismatch :: Text -> RequestHeaders -> Bool
isAssetVersionMismatch serverVersion headers =
  case lookup hXInertiaVersion headers of
    Nothing -> False
    Just clientVersion -> clientVersion /= TE.encodeUtf8 serverVersion

{- | On an Inertia GET or HEAD visit with a mismatched X-Inertia-Version header,
short-circuits with HTTP 409 Conflict, X-Inertia-Location pointing at the requested URL,
Vary: X-Inertia, Accept, and an empty body without consuming pending session flash state.
-}
checkAssetVersionConflict :: Text -> Wai.Request -> [Header] -> Maybe Wai.Response
checkAssetVersionConflict serverVersion req cookieHdrs =
  let method = Wai.requestMethod req
      isReadMethod = method == methodGet || method == methodHead
      hdrs = Wai.requestHeaders req
      safePathBytes = "/" <> BS8.dropWhile (== '/') (Wai.rawPathInfo req)
      rawUrlBytes = safePathBytes <> Wai.rawQueryString req
   in if isReadMethod && isInertiaRequest hdrs && isAssetVersionMismatch serverVersion hdrs
        then
          Just $
            Wai.responseLBS
              status409
              ( (hXInertiaLocation, rawUrlBytes)
                  : (hVary, varyInertiaAcceptValue)
                  : cookieHdrs
              )
              ""
        else Nothing

preservedSharedPropKeys :: Set Text
preservedSharedPropKeys = Set.fromList ["auth", "errors", "flash", "csrfToken"]

{- | Filters page props on X-Inertia-Partial-Data and/or X-Inertia-Partial-Except
only when X-Inertia-Partial-Component matches the target page component.
When both Partial-Data and Partial-Except are supplied, Partial-Data is applied
first and Partial-Except removes keys from that subset. Reserved shared keys
("auth", "errors", "flash", "csrfToken") are always preserved.
-}
filterPartialProps :: Bool -> Text -> RequestHeaders -> Aeson.Object -> Aeson.Object
filterPartialProps isInertia compName hdrs baseObj
  | not isInertia = baseObj
  | lookup hXInertiaPartialComponent hdrs /= Just (TE.encodeUtf8 compName) = baseObj
  | otherwise =
      let afterOnly =
            case lookup hXInertiaPartialData hdrs of
              Nothing -> baseObj
              Just onlyRaw ->
                let wanted = Set.union preservedSharedPropKeys (parseCsvKeys onlyRaw)
                 in KM.filterWithKey (\k _ -> Set.member (Key.toText k) wanted) baseObj
       in case lookup hXInertiaPartialExcept hdrs of
            Nothing -> afterOnly
            Just exceptRaw ->
              let excluded = Set.difference (parseCsvKeys exceptRaw) preservedSharedPropKeys
               in KM.filterWithKey (\k _ -> not (Set.member (Key.toText k) excluded)) afterOnly
  where
    parseCsvKeys :: ByteString -> Set Text
    parseCsvKeys =
      Set.fromList . filter (not . T.null) . map T.strip . T.splitOn "," . TE.decodeUtf8Lenient

{- | Escapes '<', '>', '&', U+2028, and U+2029 inside JSON bytes embedded in
@\<script type="application/json" data-page="app"\>@ so HTML parsers cannot break
out of the script element and JSON round-trips verbatim.
-}
escapeJsonForScriptTag :: LazyByteString -> LazyByteString
escapeJsonForScriptTag = Builder.toLazyByteString . go . LBS.toStrict
  where
    go :: ByteString -> Builder.Builder
    go bs
      | BS.null bs = mempty
      | otherwise =
          case BS.index bs 0 of
            0x3C -> Builder.byteString "\\u003c" <> go (BS.drop 1 bs)
            0x3E -> Builder.byteString "\\u003e" <> go (BS.drop 1 bs)
            0x26 -> Builder.byteString "\\u0026" <> go (BS.drop 1 bs)
            0xE2
              | BS.length bs >= 3 && BS.index bs 1 == 0x80 && BS.index bs 2 == 0xA8 ->
                  Builder.byteString "\\u2028" <> go (BS.drop 3 bs)
              | BS.length bs >= 3 && BS.index bs 1 == 0x80 && BS.index bs 2 == 0xA9 ->
                  Builder.byteString "\\u2029" <> go (BS.drop 3 bs)
            byte -> Builder.word8 byte <> go (BS.drop 1 bs)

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

-- | One channel + event-name subscription pair inside an Inertia 3.11 @liveProps@ entry.
data LiveListenerSpec = LiveListenerSpec
  { liveChannel :: !Channel
  , liveEvents :: ![Text]
  }
  deriving stock (Eq, Show)

instance ToJSON LiveListenerSpec where
  toJSON spec =
    object
      [ "channel" .= spec.liveChannel
      , "events" .= spec.liveEvents
      ]

-- | Wire specification for a single prop key inside Inertia 3.11 @liveProps@.
data LivePropSpec = LivePropSpec
  { liveListeners :: ![LiveListenerSpec]
  , liveThrottleMs :: !(Maybe Int)
  }
  deriving stock (Eq, Show)

instance ToJSON LivePropSpec where
  toJSON spec =
    object $
      ("listeners" .= spec.liveListeners)
        : ["throttle" .= ms | Just ms <- [spec.liveThrottleMs]]

-- | Convenience builder for a live prop subscribed to one channel and list of events.
liveProp :: Channel -> [Text] -> LivePropSpec
liveProp ch events =
  LivePropSpec
    { liveListeners = [LiveListenerSpec {liveChannel = ch, liveEvents = events}]
    , liveThrottleMs = Nothing
    }

-- | Builder for a live prop with an explicit client refresh throttle in milliseconds.
livePropWithThrottle :: Int -> [LiveListenerSpec] -> LivePropSpec
livePropWithThrottle ms listeners =
  LivePropSpec
    { liveListeners = listeners
    , liveThrottleMs = Just (max 0 ms)
    }

{- | Attaches @\@inertiajs/core 3.11.0@ @liveProps@ metadata onto a page envelope
when the map is non-empty, leaving envelopes without live props unchanged.
-}
withLivePropsEnvelope :: Map Text LivePropSpec -> Value -> Value
withLivePropsEnvelope liveMap envelope
  | Map.null liveMap = envelope
  | otherwise =
      case envelope of
        Object obj ->
          let liveObj =
                KM.fromList [(Key.fromText k, toJSON v) | (k, v) <- Map.toList liveMap]
           in Object (KM.insert "liveProps" (Object liveObj) obj)
        other -> other

{- | Minimal framework-agnostic HTML5 root document rendered directly with bytestring
without any template engine or frontend framework dependency.
-}
renderInertiaDocument :: Value -> Maybe LazyByteString -> LazyByteString
renderInertiaDocument pageObj mCompanion =
  let escapedJson = escapeJsonForScriptTag (Aeson.encode pageObj)
      companionBlock = maybe "" id mCompanion
   in "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Haskavel</title></head><body><div id=\"app\"></div>"
        <> companionBlock
        <> "<script type=\"application/json\" data-page=\"app\">"
        <> escapedJson
        <> "</script></body></html>"
