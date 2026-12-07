module Haskavel.Inertia.Protocol (
  -- * Protocol header constants
  hXInertia,
  hXInertiaVersion,
  hXInertiaLocation,
  hXInertiaPartialComponent,
  hXInertiaPartialData,
  hXInertiaPartialExcept,
  hXInertiaErrorBag,
  hXInertiaReset,
  hXInertiaExceptOnceProps,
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

  -- * Inertia 3.11 liveProps, merge, deferred, and once metadata
  LiveListenerSpec (..),
  LivePropSpec (..),
  liveProp,
  livePropWithThrottle,
  withLivePropsEnvelope,
  OncePropMeta (..),
  PageMetadata (..),
  emptyPageMetadata,
  mergeProp,
  prependProp,
  deepMergeProp,
  matchPropsOn,
  deferredPropGroup,
  oncePropMeta,
  livePropsMeta,

  -- * Typed HTML root-shell metadata and safe rendering
  HeadNode (..),
  headTitle,
  headMeta,
  headMetaProperty,
  headMetaHttpEquiv,
  headDescription,
  headCanonical,
  headLink,
  headLinkWithAttrs,
  headAlternateLang,
  headJsonLd,
  RootShellContext (..),
  defaultRootShellContext,
  RootShellOverrides (..),
  emptyRootShellOverrides,
  mergeRootShellOverrides,
  resolveRootShellContext,
  escapeHtmlText,
  normalizeHtmlLang,
  normalizeBodyClass,
  deduplicateHeadNodes,
  extractHeadTitle,
  renderHeadNodeText,
  renderHeadNodesText,
  renderHeadNode,
  renderHeadNodes,

  -- * Protocol helpers
  isInertiaRequest,
  isMatchingPartialReload,
  parseCsvHeaderKeys,
  isAssetVersionMismatch,
  checkAssetVersionConflict,
  filterPartialProps,
  mergeSharedProps,
  buildPageEnvelope,
  buildPageEnvelopeWith,
  escapeJsonForScriptTag,
  renderInertiaDocument,
  renderInertiaDocumentWithSsr,
  renderInertiaDocumentWithContext,
  renderInertiaDocumentWithContextAndSsr,
) where

import Control.Applicative ((<|>))
import Data.Aeson (Object, ToJSON (..), Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAsciiLower, isControl, isDigit, isSpace)
import Data.Int (Int64)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Auth (Principal (..), isAuthenticated)
import Haskavel.Broadcast (Channel (..))
import Haskavel.Contract (escapeJsonForScriptTag)
import Haskavel.Inertia.Ssr (SsrPage, injectSsrIntoHtml)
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
hXInertiaErrorBag, hXInertiaReset, hXInertiaExceptOnceProps, hVary :: HeaderName
hXInertia = "X-Inertia"
hXInertiaVersion = "X-Inertia-Version"
hXInertiaLocation = "X-Inertia-Location"
hXInertiaPartialComponent = "X-Inertia-Partial-Component"
hXInertiaPartialData = "X-Inertia-Partial-Data"
hXInertiaPartialExcept = "X-Inertia-Partial-Except"
hXInertiaErrorBag = "X-Inertia-Error-Bag"
hXInertiaReset = "X-Inertia-Reset"
hXInertiaExceptOnceProps = "X-Inertia-Except-Once-Props"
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

-- | Returns 'True' when the request is a matching Inertia partial reload for @compName@.
isMatchingPartialReload :: Bool -> Text -> RequestHeaders -> Bool
isMatchingPartialReload isInertia compName hdrs =
  isInertia && lookup hXInertiaPartialComponent hdrs == Just (TE.encodeUtf8 compName)

-- | Parses a comma-separated Inertia header into a set of trimmed non-empty keys.
parseCsvHeaderKeys :: HeaderName -> RequestHeaders -> Set Text
parseCsvHeaderKeys hdrName hdrs =
  case lookup hdrName hdrs of
    Nothing -> Set.empty
    Just raw ->
      Set.fromList
        . filter (not . T.null)
        . map T.strip
        . T.splitOn ","
        . TE.decodeUtf8Lenient
        $ raw

{- | Filters page props on X-Inertia-Partial-Data and/or X-Inertia-Partial-Except
only when X-Inertia-Partial-Component matches the target page component.
When both Partial-Data and Partial-Except are supplied, Partial-Data is applied
first and Partial-Except removes keys from that subset. Reserved shared keys
("auth", "errors", "flash", "csrfToken") are always preserved.
-}
filterPartialProps :: Bool -> Text -> RequestHeaders -> Aeson.Object -> Aeson.Object
filterPartialProps isInertia compName hdrs baseObj
  | not (isMatchingPartialReload isInertia compName hdrs) = baseObj
  | otherwise =
      let afterOnly =
            case lookup hXInertiaPartialData hdrs of
              Nothing -> baseObj
              Just _ ->
                let wanted = Set.union preservedSharedPropKeys (parseCsvHeaderKeys hXInertiaPartialData hdrs)
                 in KM.filterWithKey (\k _ -> Set.member (Key.toText k) wanted) baseObj
       in case lookup hXInertiaPartialExcept hdrs of
            Nothing -> afterOnly
            Just _ ->
              let excluded = Set.difference (parseCsvHeaderKeys hXInertiaPartialExcept hdrs) preservedSharedPropKeys
               in KM.filterWithKey (\k _ -> not (Set.member (Key.toText k) excluded)) afterOnly

-- | Wire metadata entry for an Inertia 3.11 @onceProps@ key (@{ prop, expiresAt }@).
data OncePropMeta = OncePropMeta
  { onceProp :: !Text
  , onceExpiresAt :: !(Maybe Int64)
  }
  deriving stock (Eq, Show)

instance ToJSON OncePropMeta where
  toJSON m =
    object
      [ "prop" .= m.onceProp
      , "expiresAt" .= m.onceExpiresAt
      ]

-- | Stage 5 subset Inertia v3 page envelope metadata (all optional keys omitted when empty).
data PageMetadata = PageMetadata
  { metaDeferredProps :: !(Map Text [Text])
  , metaMergeProps :: ![Text]
  , metaPrependProps :: ![Text]
  , metaDeepMergeProps :: ![Text]
  , metaMatchPropsOn :: ![Text]
  , metaOnceProps :: !(Map Text OncePropMeta)
  , metaLiveProps :: !(Map Text LivePropSpec)
  , metaEncryptHistory :: !Bool
  , metaClearHistory :: !Bool
  }
  deriving stock (Eq, Show)

emptyPageMetadata :: PageMetadata
emptyPageMetadata =
  PageMetadata
    { metaDeferredProps = Map.empty
    , metaMergeProps = []
    , metaPrependProps = []
    , metaDeepMergeProps = []
    , metaMatchPropsOn = []
    , metaOnceProps = Map.empty
    , metaLiveProps = Map.empty
    , metaEncryptHistory = False
    , metaClearHistory = False
    }

mergeProp :: Text -> PageMetadata -> PageMetadata
mergeProp k m = m {metaMergeProps = nub (m.metaMergeProps <> [k])}

prependProp :: Text -> PageMetadata -> PageMetadata
prependProp k m = m {metaPrependProps = nub (m.metaPrependProps <> [k])}

deepMergeProp :: Text -> PageMetadata -> PageMetadata
deepMergeProp k m = m {metaDeepMergeProps = nub (m.metaDeepMergeProps <> [k])}

matchPropsOn :: Text -> PageMetadata -> PageMetadata
matchPropsOn k m = m {metaMatchPropsOn = nub (m.metaMatchPropsOn <> [k])}

deferredPropGroup :: Text -> Text -> PageMetadata -> PageMetadata
deferredPropGroup grp propKey m =
  m
    { metaDeferredProps =
        Map.insertWith (\new old -> nub (old <> new)) grp [propKey] m.metaDeferredProps
    }

oncePropMeta :: Text -> Text -> Maybe Int64 -> PageMetadata -> PageMetadata
oncePropMeta onceKey propKey mExp m =
  m {metaOnceProps = Map.insert onceKey (OncePropMeta propKey mExp) m.metaOnceProps}

livePropsMeta :: Map Text LivePropSpec -> PageMetadata -> PageMetadata
livePropsMeta liveMap m = m {metaLiveProps = Map.union liveMap m.metaLiveProps}

buildPageEnvelope :: Text -> Value -> Text -> Text -> Value
buildPageEnvelope compName mergedProps urlTxt versionTxt =
  buildPageEnvelopeWith compName mergedProps urlTxt versionTxt [] emptyPageMetadata

{- | Builds an Inertia v3 page envelope with optional Stage 5 metadata
(@deferredProps@, @mergeProps@, @prependProps@, @deepMergeProps@,
@matchPropsOn@, @onceProps@, @liveProps@, @encryptHistory@, @clearHistory@).
Keys listed in @X-Inertia-Reset@ are omitted from merge metadata arrays so the
client replaces them while the props themselves stay present.
-}
buildPageEnvelopeWith ::
  Text ->
  Value ->
  Text ->
  Text ->
  RequestHeaders ->
  PageMetadata ->
  Value
buildPageEnvelopeWith compName mergedProps urlTxt versionTxt hdrs meta =
  let resetKeys = parseCsvHeaderKeys hXInertiaReset hdrs
      isResetKey k =
        Set.member k resetKeys
          || any (\rk -> (rk <> ".") `T.isPrefixOf` k) (Set.toList resetKeys)
      effMerge = filter (not . isResetKey) meta.metaMergeProps
      effPrepend = filter (not . isResetKey) meta.metaPrependProps
      effDeepMerge = filter (not . isResetKey) meta.metaDeepMergeProps
      effMatchOn = filter (not . isResetKey) meta.metaMatchPropsOn
      baseFields =
        [ "component" .= compName
        , "props" .= mergedProps
        , "url" .= urlTxt
        , "version" .= versionTxt
        , "clearHistory" .= meta.metaClearHistory
        , "encryptHistory" .= meta.metaEncryptHistory
        ]
      optFields =
        concat
          [ ["deferredProps" .= meta.metaDeferredProps | not (Map.null meta.metaDeferredProps)]
          , ["mergeProps" .= effMerge | not (null effMerge)]
          , ["prependProps" .= effPrepend | not (null effPrepend)]
          , ["deepMergeProps" .= effDeepMerge | not (null effDeepMerge)]
          , ["matchPropsOn" .= effMatchOn | not (null effMatchOn)]
          , ["onceProps" .= meta.metaOnceProps | not (Map.null meta.metaOnceProps)]
          , ["liveProps" .= meta.metaLiveProps | not (Map.null meta.metaLiveProps)]
          ]
   in object (baseFields <> optFields)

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

{- | Typed, XSS-safe @\<head\>@ entry rendered into the initial Inertia HTML
root shell. Raw unescaped HTML is intentionally not representable; every
attribute name, attribute value, text node, and JSON-LD payload is validated
or escaped before emission.
-}
data HeadNode
  = -- | Document @\<title data-inertia\>...@ element.
    HeadTitle !Text
  | -- | @\<meta name="..." content="..."\>@ element.
    HeadMeta !Text !Text
  | -- | @\<meta property="..." content="..."\>@ element (OpenGraph, social cards, etc.).
    HeadMetaProperty !Text !Text
  | -- | @\<meta http-equiv="..." content="..."\>@ element.
    HeadMetaHttpEquiv !Text !Text
  | {- | @\<link rel="..." href="..."\>@ element with optional safe extra attributes
    (for example @hreflang@, @type@, @sizes@, @media@, @as@, or @crossorigin@).
    -}
    HeadLink !Text !Text ![(Text, Text)]
  | {- | @\<script type="application/ld+json"\>...@ structured data element escaped
    with 'escapeJsonForScriptTag'.
    -}
    HeadJsonLd !Value
  deriving stock (Eq, Show)

headTitle :: Text -> HeadNode
headTitle = HeadTitle

headMeta :: Text -> Text -> HeadNode
headMeta = HeadMeta

headMetaProperty :: Text -> Text -> HeadNode
headMetaProperty = HeadMetaProperty

headMetaHttpEquiv :: Text -> Text -> HeadNode
headMetaHttpEquiv = HeadMetaHttpEquiv

headDescription :: Text -> HeadNode
headDescription = HeadMeta "description"

headCanonical :: Text -> HeadNode
headCanonical url = HeadLink "canonical" url []

headLink :: Text -> Text -> HeadNode
headLink rel href = HeadLink rel href []

headLinkWithAttrs :: Text -> Text -> [(Text, Text)] -> HeadNode
headLinkWithAttrs = HeadLink

headAlternateLang :: Text -> Text -> HeadNode
headAlternateLang lang href = HeadLink "alternate" href [("hreflang", lang)]

headJsonLd :: ToJSON a => a -> HeadNode
headJsonLd = HeadJsonLd . toJSON

{- | Resolved per-request HTML root-shell metadata passed to context-aware root
shell renderers. Affects only initial HTML document responses and does not
mutate Inertia XHR JSON envelopes.
-}
data RootShellContext = RootShellContext
  { shellLang :: !Text
  , shellHead :: ![HeadNode]
  , shellBodyClass :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | Clean default root shell context (@lang="en"@, empty head list, no body class).
defaultRootShellContext :: RootShellContext
defaultRootShellContext =
  RootShellContext
    { shellLang = "en"
    , shellHead = []
    , shellBodyClass = Nothing
    }

-- | Per-request overrides applied on top of runtime defaults when resolving 'RootShellContext'.
data RootShellOverrides = RootShellOverrides
  { overrideLang :: !(Maybe Text)
  , overrideHead :: ![HeadNode]
  , overrideBodyClass :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

emptyRootShellOverrides :: RootShellOverrides
emptyRootShellOverrides =
  RootShellOverrides
    { overrideLang = Nothing
    , overrideHead = []
    , overrideBodyClass = Nothing
    }

-- | Combines two 'RootShellOverrides' values with right-biased precedence.
mergeRootShellOverrides :: RootShellOverrides -> RootShellOverrides -> RootShellOverrides
mergeRootShellOverrides left right =
  RootShellOverrides
    { overrideLang = right.overrideLang <|> left.overrideLang
    , overrideHead = left.overrideHead <> right.overrideHead
    , overrideBodyClass = right.overrideBodyClass <|> left.overrideBodyClass
    }

instance Semigroup RootShellOverrides where
  (<>) = mergeRootShellOverrides

instance Monoid RootShellOverrides where
  mempty = emptyRootShellOverrides

{- | Resolves runtime defaults plus per-request 'RootShellOverrides' into a
normalized, deduplicated 'RootShellContext'.
-}
resolveRootShellContext ::
  Text ->
  [HeadNode] ->
  Maybe Text ->
  RootShellOverrides ->
  RootShellContext
resolveRootShellContext defLang defHead defBodyClass overrides =
  let rawLang = maybe defLang id overrides.overrideLang
      rawBodyClass =
        case overrides.overrideBodyClass of
          Just cls -> Just cls
          Nothing -> defBodyClass
   in RootShellContext
        { shellLang = normalizeHtmlLang rawLang
        , shellHead = deduplicateHeadNodes (defHead <> overrides.overrideHead)
        , shellBodyClass = normalizeBodyClass rawBodyClass
        }

-- | Escapes HTML text and attribute special characters (@&@, @<@, @>@, @"@, @'@).
escapeHtmlText :: Text -> Text
escapeHtmlText = T.concatMap escapeChar
  where
    escapeChar '&' = "&amp;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '"' = "&quot;"
    escapeChar '\'' = "&#39;"
    escapeChar c = T.singleton c

{- | Strips control characters and surrounding whitespace from an HTML @lang@
value, falling back to @"en"@ when empty.
-}
normalizeHtmlLang :: Text -> Text
normalizeHtmlLang raw =
  let cleaned = T.strip (T.filter (not . isControl) raw)
   in if T.null cleaned then "en" else cleaned

{- | Normalizes an optional HTML @body@ class attribute, converting control
characters into spaces and dropping empty or whitespace-only values.
-}
normalizeBodyClass :: Maybe Text -> Maybe Text
normalizeBodyClass Nothing = Nothing
normalizeBodyClass (Just raw) =
  let cleaned =
        T.unwords
          . T.words
          . T.map (\c -> if isControl c then ' ' else c)
          $ raw
   in if T.null cleaned then Nothing else Just cleaned

headNodeDedupKey :: HeadNode -> Maybe (Text, Text)
headNodeDedupKey (HeadTitle _) = Just ("title", "")
headNodeDedupKey (HeadMeta name _) = Just ("meta:name", T.toLower (T.strip name))
headNodeDedupKey (HeadMetaProperty prop _) = Just ("meta:property", T.toLower (T.strip prop))
headNodeDedupKey (HeadMetaHttpEquiv eq _) = Just ("meta:http-equiv", T.toLower (T.strip eq))
headNodeDedupKey (HeadLink rel _ _)
  | T.toLower (T.strip rel) == "canonical" = Just ("link:canonical", "")
  | otherwise = Nothing
headNodeDedupKey (HeadJsonLd _) = Nothing

{- | Deduplicates keyed 'HeadNode' entries (@HeadTitle@, @HeadMeta@ by
case-insensitive name, @HeadMetaProperty@ by property, @HeadMetaHttpEquiv@ by
http-equiv, and canonical @HeadLink@) so later overrides replace earlier
defaults while preserving non-keyed links and JSON-LD blocks in order.
-}
deduplicateHeadNodes :: [HeadNode] -> [HeadNode]
deduplicateHeadNodes nodes =
  go Set.empty [] (reverse nodes)
  where
    go _ acc [] = acc
    go seen acc (n : rest) =
      case headNodeDedupKey n of
        Nothing -> go seen (n : acc) rest
        Just k
          | Set.member k seen -> go seen acc rest
          | otherwise -> go (Set.insert k seen) (n : acc) rest

{- | Extracts the effective (last) 'HeadTitle' from a list of 'HeadNode' entries
along with all remaining non-title head nodes in order.
-}
extractHeadTitle :: [HeadNode] -> (Maybe Text, [HeadNode])
extractHeadTitle = fmap reverse . foldl step (Nothing, [])
  where
    step (_, acc) (HeadTitle t) = (Just t, acc)
    step (mTitle, acc) other = (mTitle, other : acc)

isSafeExtraLinkAttrName :: Text -> Bool
isSafeExtraLinkAttrName raw =
  let k = T.toLower (T.strip raw)
   in case T.uncons k of
        Nothing -> False
        Just (firstChar, _) ->
          isAsciiLower firstChar
            && T.all (\c -> isAsciiLower c || isDigit c || c == '-') k
            && not ("on" `T.isPrefixOf` k)
            && k /= "rel"
            && k /= "href"

isUnsafeHref :: Text -> Bool
isUnsafeHref raw =
  let normalized = T.toLower (T.filter (\c -> not (isControl c || isSpace c)) raw)
   in "javascript:" `T.isPrefixOf` normalized || "vbscript:" `T.isPrefixOf` normalized

-- | Renders a single typed 'HeadNode' as escaped HTML5 'Text'.
renderHeadNodeText :: HeadNode -> Text
renderHeadNodeText (HeadTitle t) =
  "<title data-inertia>" <> escapeHtmlText t <> "</title>"
renderHeadNodeText (HeadMeta name content) =
  "<meta name=\"" <> escapeHtmlText name <> "\" content=\"" <> escapeHtmlText content <> "\">"
renderHeadNodeText (HeadMetaProperty prop content) =
  "<meta property=\"" <> escapeHtmlText prop <> "\" content=\"" <> escapeHtmlText content <> "\">"
renderHeadNodeText (HeadMetaHttpEquiv equiv content) =
  "<meta http-equiv=\"" <> escapeHtmlText equiv <> "\" content=\"" <> escapeHtmlText content <> "\">"
renderHeadNodeText (HeadLink rel href extraAttrs)
  | isUnsafeHref href = ""
  | otherwise =
      let safeExtra =
            T.concat
              [ " " <> T.toLower (T.strip k) <> "=\"" <> escapeHtmlText v <> "\""
              | (k, v) <- extraAttrs
              , isSafeExtraLinkAttrName k
              ]
       in "<link rel=\""
            <> escapeHtmlText rel
            <> "\" href=\""
            <> escapeHtmlText href
            <> "\""
            <> safeExtra
            <> ">"
renderHeadNodeText (HeadJsonLd val) =
  "<script type=\"application/ld+json\">"
    <> TE.decodeUtf8Lenient (LBS.toStrict (escapeJsonForScriptTag (Aeson.encode val)))
    <> "</script>"

-- | Renders a deduplicated sequence of typed 'HeadNode' entries as escaped HTML5 'Text'.
renderHeadNodesText :: [HeadNode] -> Text
renderHeadNodesText = T.concat . map renderHeadNodeText . deduplicateHeadNodes

-- | Renders a single typed 'HeadNode' as UTF-8 escaped HTML5 'LazyByteString'.
renderHeadNode :: HeadNode -> LazyByteString
renderHeadNode = LBS.fromStrict . TE.encodeUtf8 . renderHeadNodeText

-- | Renders a deduplicated sequence of typed 'HeadNode' entries as UTF-8 escaped HTML5 'LazyByteString'.
renderHeadNodes :: [HeadNode] -> LazyByteString
renderHeadNodes = LBS.fromStrict . TE.encodeUtf8 . renderHeadNodesText

{- | Minimal framework-agnostic HTML5 root document rendered directly with bytestring
without any template engine or frontend framework dependency.
-}
renderInertiaDocument :: Value -> Maybe LazyByteString -> LazyByteString
renderInertiaDocument = renderInertiaDocumentWithContext defaultRootShellContext

-- | Renders the minimal HTML5 root document and injects validated SSR markup when present.
renderInertiaDocumentWithSsr :: Value -> Maybe LazyByteString -> Maybe SsrPage -> LazyByteString
renderInertiaDocumentWithSsr pageObj mCompanion mSsr =
  let baseHtml = renderInertiaDocument pageObj mCompanion
   in maybe baseHtml (`injectSsrIntoHtml` baseHtml) mSsr

{- | Minimal framework-agnostic HTML5 root document rendered with dynamic
'RootShellContext' (@lang@, escaped 'HeadNode' entries, and optional @body@
class) without any template engine or frontend framework dependency.
-}
renderInertiaDocumentWithContext ::
  RootShellContext ->
  Value ->
  Maybe LazyByteString ->
  LazyByteString
renderInertiaDocumentWithContext shellCtx pageObj mCompanion =
  let escapedJson = escapeJsonForScriptTag (Aeson.encode pageObj)
      companionBlock = maybe "" id mCompanion
      safeLang = escapeHtmlText (normalizeHtmlLang shellCtx.shellLang)
      (mTitle, otherHeadNodes) = extractHeadTitle (deduplicateHeadNodes shellCtx.shellHead)
      titleTxt = maybe "Haskavel" id mTitle
      titleHtml = "<title data-inertia>" <> escapeHtmlText titleTxt <> "</title>"
      extraHeadHtml = renderHeadNodesText otherHeadNodes
      bodyOpenTag =
        case normalizeBodyClass shellCtx.shellBodyClass of
          Nothing -> "<body>"
          Just cls -> "<body class=\"" <> escapeHtmlText cls <> "\">"
   in LBS.fromStrict
        ( TE.encodeUtf8
            ( "<!DOCTYPE html><html lang=\""
                <> safeLang
                <> "\"><head><meta charset=\"utf-8\">"
                <> titleHtml
                <> extraHeadHtml
                <> "</head>"
                <> bodyOpenTag
                <> "<div id=\"app\"></div>"
            )
        )
        <> companionBlock
        <> "<script type=\"application/json\" data-page=\"app\">"
        <> escapedJson
        <> "</script></body></html>"

-- | Renders the context-aware HTML5 root document and injects validated SSR markup when present.
renderInertiaDocumentWithContextAndSsr ::
  RootShellContext ->
  Value ->
  Maybe LazyByteString ->
  Maybe SsrPage ->
  LazyByteString
renderInertiaDocumentWithContextAndSsr shellCtx pageObj mCompanion mSsr =
  let baseHtml = renderInertiaDocumentWithContext shellCtx pageObj mCompanion
   in maybe baseHtml (`injectSsrIntoHtml` baseHtml) mSsr
