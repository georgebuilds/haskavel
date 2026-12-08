{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Haskavel.Inertia
Description : Framework-agnostic Inertia v3 server adapter and Servant route combinators.
License     : MIT

Provides type-checked Inertia v3 'Page' and 'PageWith' responses, 'InertiaGet',
'InertiaGetLazy', and 'BrowserForm' route combinators, compile-time
'PageRegistry' discovery, opt-in transport-free SSR hooks, and 'InertiaRuntime'
protocol negotiation without frontend runtime dependencies.
-}
module Haskavel.Inertia (
  Page (..),
  page,
  DeferredPropEntry (..),
  OncePropEntry (..),
  ShellOverrideEntry (..),
  PageWith (..),
  pageWith,
  withDeferredProp,
  withDeferredPropDefault,
  withOnceProp,
  withOncePropAs,
  withMergeProp,
  withPrependProp,
  withDeepMergeProp,
  withMatchPropsOn,
  withLiveProp,
  withEncryptHistory,
  withClearHistory,
  withHead,
  withHeadFromProps,
  withHeadM,
  withTitle,
  withTitleFromProps,
  withLang,
  withLangFromProps,
  withLangM,
  withBodyClass,
  withBodyClassFromProps,
  withBodyClassM,
  withRootShell,
  withRootShellFromProps,
  withRootShellM,
  hoistPageWith,
  InertiaGet,
  InertiaGetLazy,
  BrowserForm,
  BrowserPost,
  BrowserMultipartPost,
  BrowserPut,
  BrowserPatch,
  BrowserDelete,
  BrowserGetRedirect,
  BrowserAction (..),
  redirectSeeOther,
  InertiaRuntime (..),
  InertiaShellRuntime (..),
  defaultInertiaShellRuntime,
  HasOptionalContextEntry (..),
  renderInertiaError,
  renderInertiaErrorWithShell,
  PageEntry (..),
  PageRegistry (..),
  PageRegistryError (..),
  CollectPages (..),
  GCollectPages (..),
  emptyPageRegistry,
  registerPage,
  pageRegistryFromApi,
  lookupPageContract,
  pageRegistryDecls,
  pageRegistryComponentNames,
  pageRegistryPropsNames,
  module Haskavel.Inertia.Protocol,
  module Haskavel.Inertia.Ssr,
) where

import Control.Exception (SomeAsyncException, SomeException, fromException, throwIO, try)
import Control.Monad (foldM)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Object, ToJSON (..), Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Char (isSpace)
import Data.Int (Int64)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (C, D, Generic (..), K1 (..), M1 (..), S, (:*:) (..))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Haskavel.Auth (Principal)
import Haskavel.Auth.Policy (Access)
import Haskavel.Config (AppEnvMode (..))
import Haskavel.Contract (
  HasContract,
  TsDecl,
  contractDeclsOf,
  contractNameOf,
  contractToValue,
  decodeContract,
 )
import Haskavel.Inertia.Protocol
import Haskavel.Inertia.Ssr
import Haskavel.Routing (HasRouteInventory (..), RouteMeta (..), StreamDownload)
import Haskavel.Services (LogLevel (..), Logger, logWithLevel)
import Haskavel.Web.Security (
  SecretAuditConfig,
  SecretLeakFinding (..),
  assertNoSecretLeak,
  extractRequestCsrfTokenWithReplay,
 )
import Haskavel.Web.Session (
  ActiveSessionState (..),
  FlashBag (..),
  SessionHandle (..),
  checkRequestCsrf,
  checkRequestOrFormCsrf,
  currentSessionState,
  peekFlashBag,
  popFlashBag,
  readEncryptHistoryHandle,
  sessionSetCookieHeadersFromHandle,
  sessionSetCookieHeadersIfMaterialized,
 )
import Network.HTTP.Types (
  Header,
  Status,
  StdMethod (..),
  hContentType,
  hLocation,
  methodDelete,
  methodGet,
  methodHead,
  methodPost,
  mkStatus,
  status200,
  status303,
  status409,
  status422,
  status500,
  statusCode,
 )
import Network.Wai qualified as Wai
import Servant.API (
  Capture,
  HasLink (..),
  NamedRoutes,
  NoContentVerb,
  QueryFlag,
  QueryParam',
  QueryParams,
  Raw,
  ReflectMethod (..),
  ReqBody,
  Verb,
  (:<|>),
  (:>),
 )
import Servant.API.Generic (AsApi)
import Servant.Server (
  Context (..),
  Handler,
  HasContextEntry,
  HasServer (..),
  ServerError (..),
  getContextEntry,
 )
import Servant.Server.Internal.Delayed (addMethodCheck, runAction)
import Servant.Server.Internal.DelayedIO (DelayedIO, delayedFail)
import Servant.Server.Internal.RouteResult (RouteResult (..))
import Servant.Server.Internal.Router (leafRouter)
import Servant.Server.Internal.ServerError (err405)

newtype Page (pageId :: Symbol) props = Page {unPage :: props}
  deriving stock (Eq, Show)

page :: props -> Page pageId props
page = Page

-- | Deferred prop thunk that only executes when explicitly requested in a partial reload.
data DeferredPropEntry m = DeferredPropEntry
  { deferredKey :: !Text
  , deferredGroup :: !Text
  , deferredEval :: !(m Value)
  }

-- | Once prop thunk that skips execution when @X-Inertia-Except-Once-Props@ excludes its key.
data OncePropEntry m = OncePropEntry
  { onceKey :: !Text
  , oncePropKey :: !Text
  , onceExpiresAt :: !(Maybe Int64)
  , onceEval :: !(m Value)
  }

-- | Per-request HTML root-shell override entry evaluated only on initial HTML GET responses.
data ShellOverrideEntry props m
  = ShellOverridePure !(props -> RootShellOverrides)
  | ShellOverrideAction !(props -> m RootShellOverrides)

{- | Inertia v3 page builder with lazy deferred/once prop thunks, Stage 5
merge, liveProps, history metadata, and optional per-request root-shell
overrides (@\<head\>@, @\<html lang\>@, and @\<body class\>@).
-}
data PageWith (pageId :: Symbol) props m = PageWith
  { pageBaseAction :: !(m props)
  , pageDeferred :: ![DeferredPropEntry m]
  , pageOnce :: ![OncePropEntry m]
  , pageMeta :: !PageMetadata
  , pageShell :: ![ShellOverrideEntry props m]
  }

-- | Wraps a base page prop action into a 'PageWith' builder.
pageWith :: m props -> PageWith pageId props m
pageWith baseAct =
  PageWith
    { pageBaseAction = baseAct
    , pageDeferred = []
    , pageOnce = []
    , pageMeta = emptyPageMetadata
    , pageShell = []
    }

-- | Registers a deferred prop thunk under an explicit deferred group name.
withDeferredProp ::
  (Functor m, ToJSON a) =>
  Text ->
  Text ->
  m a ->
  PageWith pageId props m ->
  PageWith pageId props m
withDeferredProp propKey grp act pw =
  pw
    { pageDeferred =
        pw.pageDeferred
          <> [ DeferredPropEntry
                 { deferredKey = propKey
                 , deferredGroup = grp
                 , deferredEval = fmap toJSON act
                 }
             ]
    }

-- | Registers a deferred prop thunk under the @"default"@ deferred group.
withDeferredPropDefault ::
  (Functor m, ToJSON a) =>
  Text ->
  m a ->
  PageWith pageId props m ->
  PageWith pageId props m
withDeferredPropDefault propKey = withDeferredProp propKey "default"

-- | Registers a once prop thunk keyed by its prop name with optional epoch-ms expiry.
withOnceProp ::
  (Functor m, ToJSON a) =>
  Text ->
  Maybe Int64 ->
  m a ->
  PageWith pageId props m ->
  PageWith pageId props m
withOnceProp propKey = withOncePropAs propKey propKey

-- | Registers a once prop thunk with an explicit cache alias key, prop key, and optional expiry.
withOncePropAs ::
  (Functor m, ToJSON a) =>
  Text ->
  Text ->
  Maybe Int64 ->
  m a ->
  PageWith pageId props m ->
  PageWith pageId props m
withOncePropAs onceAlias propKey mExp act pw =
  pw
    { pageOnce =
        pw.pageOnce
          <> [ OncePropEntry
                 { onceKey = onceAlias
                 , oncePropKey = propKey
                 , onceExpiresAt = mExp
                 , onceEval = fmap toJSON act
                 }
             ]
    }

withMergeProp :: Text -> PageWith pageId props m -> PageWith pageId props m
withMergeProp k pw = pw {pageMeta = mergeProp k pw.pageMeta}

withPrependProp :: Text -> PageWith pageId props m -> PageWith pageId props m
withPrependProp k pw = pw {pageMeta = prependProp k pw.pageMeta}

withDeepMergeProp :: Text -> PageWith pageId props m -> PageWith pageId props m
withDeepMergeProp k pw = pw {pageMeta = deepMergeProp k pw.pageMeta}

withMatchPropsOn :: Text -> PageWith pageId props m -> PageWith pageId props m
withMatchPropsOn k pw = pw {pageMeta = matchPropsOn k pw.pageMeta}

withLiveProp :: Text -> LivePropSpec -> PageWith pageId props m -> PageWith pageId props m
withLiveProp k spec pw = pw {pageMeta = livePropsMeta (Map.singleton k spec) pw.pageMeta}

withEncryptHistory :: PageWith pageId props m -> PageWith pageId props m
withEncryptHistory pw = pw {pageMeta = pw.pageMeta {metaEncryptHistory = True}}

withClearHistory :: PageWith pageId props m -> PageWith pageId props m
withClearHistory pw = pw {pageMeta = pw.pageMeta {metaClearHistory = True}}

-- | Appends typed 'HeadNode' entries for the initial HTML root shell of this page.
withHead :: [HeadNode] -> PageWith pageId props m -> PageWith pageId props m
withHead nodes =
  withRootShell emptyRootShellOverrides {overrideHead = nodes}

-- | Derives typed 'HeadNode' entries from the resolved page props on initial HTML GET responses.
withHeadFromProps :: (props -> [HeadNode]) -> PageWith pageId props m -> PageWith pageId props m
withHeadFromProps f =
  withRootShellFromProps (\p -> emptyRootShellOverrides {overrideHead = f p})

-- | Computes typed 'HeadNode' entries effectfully on initial HTML GET responses.
withHeadM :: Functor m => m [HeadNode] -> PageWith pageId props m -> PageWith pageId props m
withHeadM act =
  withRootShellM (\_ -> (\nodes -> emptyRootShellOverrides {overrideHead = nodes}) <$> act)

-- | Sets the document @\<title data-inertia\>@ for the initial HTML root shell of this page.
withTitle :: Text -> PageWith pageId props m -> PageWith pageId props m
withTitle titleTxt = withHead [HeadTitle titleTxt]

-- | Derives the document @\<title data-inertia\>@ from the resolved page props on initial HTML GET responses.
withTitleFromProps :: (props -> Text) -> PageWith pageId props m -> PageWith pageId props m
withTitleFromProps f = withHeadFromProps (\p -> [HeadTitle (f p)])

-- | Overrides the @\<html lang="..."\>@ attribute on initial HTML GET responses.
withLang :: Text -> PageWith pageId props m -> PageWith pageId props m
withLang langTxt =
  withRootShell emptyRootShellOverrides {overrideLang = Just langTxt}

-- | Derives the @\<html lang="..."\>@ attribute from the resolved page props on initial HTML GET responses.
withLangFromProps :: (props -> Text) -> PageWith pageId props m -> PageWith pageId props m
withLangFromProps f =
  withRootShellFromProps (\p -> emptyRootShellOverrides {overrideLang = Just (f p)})

-- | Computes the @\<html lang="..."\>@ attribute effectfully on initial HTML GET responses.
withLangM :: Functor m => m Text -> PageWith pageId props m -> PageWith pageId props m
withLangM act =
  withRootShellM (\_ -> (\langTxt -> emptyRootShellOverrides {overrideLang = Just langTxt}) <$> act)

-- | Sets the @\<body class="..."\>@ attribute on initial HTML GET responses (empty clears any default).
withBodyClass :: Text -> PageWith pageId props m -> PageWith pageId props m
withBodyClass cls =
  withRootShell emptyRootShellOverrides {overrideBodyClass = Just cls}

-- | Derives an optional @\<body class="..."\>@ override from the resolved page props.
withBodyClassFromProps ::
  (props -> Maybe Text) -> PageWith pageId props m -> PageWith pageId props m
withBodyClassFromProps f =
  withRootShellFromProps (\p -> emptyRootShellOverrides {overrideBodyClass = f p})

-- | Computes an optional @\<body class="..."\>@ override effectfully on initial HTML GET responses.
withBodyClassM :: Functor m => m (Maybe Text) -> PageWith pageId props m -> PageWith pageId props m
withBodyClassM act =
  withRootShellM (\_ -> (\mCls -> emptyRootShellOverrides {overrideBodyClass = mCls}) <$> act)

-- | Applies a full pure 'RootShellOverrides' record on initial HTML GET responses.
withRootShell :: RootShellOverrides -> PageWith pageId props m -> PageWith pageId props m
withRootShell ov = withRootShellFromProps (const ov)

-- | Derives 'RootShellOverrides' from the resolved page props on initial HTML GET responses.
withRootShellFromProps ::
  (props -> RootShellOverrides) -> PageWith pageId props m -> PageWith pageId props m
withRootShellFromProps f pw =
  pw {pageShell = pw.pageShell <> [ShellOverridePure f]}

-- | Computes 'RootShellOverrides' effectfully from the resolved page props on initial HTML GET responses.
withRootShellM ::
  (props -> m RootShellOverrides) -> PageWith pageId props m -> PageWith pageId props m
withRootShellM act pw =
  pw {pageShell = pw.pageShell <> [ShellOverrideAction act]}

-- | Hoists all base, deferred, once, and root-shell thunks inside a 'PageWith' via a natural transformation.
hoistPageWith ::
  (forall x. m x -> n x) ->
  PageWith pageId props m ->
  PageWith pageId props n
hoistPageWith nt pw =
  PageWith
    { pageBaseAction = nt pw.pageBaseAction
    , pageDeferred =
        [ d {deferredEval = nt d.deferredEval}
        | d <- pw.pageDeferred
        ]
    , pageOnce =
        [ o {onceEval = nt o.onceEval}
        | o <- pw.pageOnce
        ]
    , pageMeta = pw.pageMeta
    , pageShell =
        [ case s of
            ShellOverridePure f -> ShellOverridePure f
            ShellOverrideAction act -> ShellOverrideAction (nt . act)
        | s <- pw.pageShell
        ]
    }

data InertiaGet (pageId :: Symbol) props
data InertiaGetLazy (pageId :: Symbol) props
data BrowserForm (method :: StdMethod) req
data BrowserMultipartPost
data BrowserDelete
data BrowserGetRedirect

type BrowserPost req = BrowserForm 'POST req
type BrowserPut req = BrowserForm 'PUT req
type BrowserPatch req = BrowserForm 'PATCH req

newtype BrowserAction = RedirectSeeOther {redirectLocation :: Text}
  deriving stock (Eq, Show)

redirectSeeOther :: Applicative m => Text -> m BrowserAction
redirectSeeOther = pure . RedirectSeeOther

data InertiaRuntime = InertiaRuntime
  { appEnvMode :: !AppEnvMode
  , assetVersion :: !Text
  , sessionHandle :: !SessionHandle
  , csrfToken :: !Text
  , principal :: !(Maybe Principal)
  , extraSharedProps :: !(Wai.Request -> IO Object)
  , secureCookies :: !Bool
  , secretAudit :: !(Maybe (SecretAuditConfig, Logger))
  , htmlCompanionShell :: !(Wai.Request -> IO (Maybe LazyByteString))
  , renderRootShell :: !(Value -> Maybe LazyByteString -> LazyByteString)
  , ssrRender :: !(Maybe SsrRenderer)
  }

{- | Optional Servant 'Context' entry supplying per-request HTML root-shell
defaults (@defaultHead@, @defaultLang@, @defaultBodyClass@) and a context-aware
root shell renderer.

Omitting 'InertiaShellRuntime' from Servant's 'Context' preserves exact
backward compatibility: routes fall back to 'InertiaRuntime'\'s
@renderRootShell@ with clean defaults (@lang="en"@, empty head, no body class).
-}
data InertiaShellRuntime = InertiaShellRuntime
  { defaultHead :: !(Wai.Request -> IO [HeadNode])
  , defaultLang :: !(Wai.Request -> IO Text)
  , defaultBodyClass :: !(Wai.Request -> IO (Maybe Text))
  , renderRootShellWithContext :: !(RootShellContext -> Value -> Maybe LazyByteString -> LazyByteString)
  }

{- | Clean default 'InertiaShellRuntime' (@lang="en"@, empty head, no body
class, and 'renderInertiaDocumentWithContext').
-}
defaultInertiaShellRuntime :: InertiaShellRuntime
defaultInertiaShellRuntime =
  InertiaShellRuntime
    { defaultHead = const (pure [])
    , defaultLang = const (pure "en")
    , defaultBodyClass = const (pure Nothing)
    , renderRootShellWithContext = renderInertiaDocumentWithContext
    }

{- | Optional Servant 'Context' lookup allowing Inertia route combinators to
pick up 'InertiaShellRuntime' when present without breaking contexts that only
supply 'InertiaRuntime'.
-}
class HasOptionalContextEntry (ctx :: [Type]) a where
  getOptionalContextEntry :: Context ctx -> Maybe a

instance HasOptionalContextEntry '[] a where
  getOptionalContextEntry _ = Nothing

instance {-# OVERLAPPING #-} HasOptionalContextEntry (a ': rest) a where
  getOptionalContextEntry (x :. _) = Just x

instance
  {-# OVERLAPPABLE #-}
  HasOptionalContextEntry rest a =>
  HasOptionalContextEntry (b ': rest) a
  where
  getOptionalContextEntry (_ :. rest) = getOptionalContextEntry rest

-- | Non-orphan HasLink instances live alongside InertiaGet, InertiaGetLazy, BrowserForm, and BrowserDelete.
instance HasLink (InertiaGet pageId props) where
  type MkLink (InertiaGet pageId props) a = a
  toLink toA _ = toA

instance HasLink (InertiaGetLazy pageId props) where
  type MkLink (InertiaGetLazy pageId props) a = a
  toLink toA _ = toA

instance HasLink (BrowserForm method req) where
  type MkLink (BrowserForm method req) a = a
  toLink toA _ = toA

instance HasLink BrowserMultipartPost where
  type MkLink BrowserMultipartPost a = a
  toLink toA _ = toA

instance HasLink BrowserDelete where
  type MkLink BrowserDelete a = a
  toLink toA _ = toA

instance HasLink BrowserGetRedirect where
  type MkLink BrowserGetRedirect a = a
  toLink toA _ = toA

-- | Non-orphan HasRouteInventory instances for Inertia browser combinators.
instance (KnownSymbol pageId, HasContract props) => HasRouteInventory (InertiaGet pageId props) where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "GET"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "inertia:page"
        , routeAccess = "undeclared"
        , inertiaComponent = Just (T.pack (symbolVal (Proxy @pageId)))
        , requestContract = Nothing
        , responseContract = Just (contractNameOf (Proxy @props))
        }
    ]

instance (KnownSymbol pageId, HasContract props) => HasRouteInventory (InertiaGetLazy pageId props) where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "GET"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "inertia:page"
        , routeAccess = "undeclared"
        , inertiaComponent = Just (T.pack (symbolVal (Proxy @pageId)))
        , requestContract = Nothing
        , responseContract = Just (contractNameOf (Proxy @props))
        }
    ]

instance (ReflectMethod method, HasContract req) => HasRouteInventory (BrowserForm method req) where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = TE.decodeUtf8Lenient (reflectMethod (Proxy @method))
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "web:redirect"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Just (contractNameOf (Proxy @req))
        , responseContract = Just "303"
        }
    ]

instance HasRouteInventory BrowserDelete where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "DELETE"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "web:redirect"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just "303"
        }
    ]

instance HasRouteInventory BrowserMultipartPost where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "POST"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "web:upload"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Just "multipart/form-data"
        , responseContract = Just "303"
        }
    ]

instance HasRouteInventory BrowserGetRedirect where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "GET"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "web:redirect"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just "303"
        }
    ]

methodGate :: [ByteString] -> Wai.Request -> DelayedIO ()
methodGate allowed req =
  if Wai.requestMethod req `elem` allowed then pure () else delayedFail err405

rtCookiesIO :: InertiaRuntime -> IO [Header]
rtCookiesIO rt =
  sessionSetCookieHeadersFromHandle rt.secureCookies rt.sessionHandle

{- | Renders a structured Inertia error page ("Errors/Status") with the exact HTTP status code
(404, 403, 419, 500) as either HTML root document or X-Inertia JSON, preserving Vary: X-Inertia, Accept.
-}
auditEnvelopeOrRespond ::
  InertiaRuntime ->
  Bool ->
  Value ->
  IO Wai.Response ->
  IO Wai.Response
auditEnvelopeOrRespond rt isInertia pageEnvelope mkOkResp =
  case rt.secretAudit of
    Nothing -> mkOkResp
    Just (auditCfg, logger) ->
      case assertNoSecretLeak auditCfg pageEnvelope of
        Right () -> mkOkResp
        Left findings -> do
          let findingPaths = map findingPath findings
          logWithLevel
            logger
            LogError
            Nothing
            "http.security.secret_leak_blocked"
            (Map.singleton "paths" (Aeson.toJSON findingPaths))
          if isInertia
            then
              pure $
                Wai.responseLBS
                  status500
                  [ (hContentType, "application/json; charset=utf-8")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                  (Aeson.encode (object ["error" .= ("Secret leakage guard triggered." :: Text)]))
            else
              pure $
                Wai.responseLBS
                  status500
                  [ (hContentType, "text/plain; charset=utf-8")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                  "Internal Server Error: secret leakage guard triggered."
  where
    findingPath (ForbiddenKeyLeak p _) = p
    findingPath (SecretValueLeak p _) = p

renderInertiaError ::
  InertiaRuntime ->
  Wai.Request ->
  Status ->
  Text ->
  IO Wai.Response
renderInertiaError rt = renderInertiaErrorWithShell rt Nothing

{- | Variant of 'renderInertiaError' that resolves default root-shell metadata
and renders error HTML through an optional 'InertiaShellRuntime'.
-}
renderInertiaErrorWithShell ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Status ->
  Text ->
  IO Wai.Response
renderInertiaErrorWithShell rt mShellRt req st headline = do
  extraObj <- rt.extraSharedProps req
  activeState <- currentSessionState rt.sessionHandle
  cookieHdrs <- sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle
  let hdrs = Wai.requestHeaders req
      isInertia = isInertiaRequest hdrs
      isHead = Wai.requestMethod req == methodHead
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
      shared =
        SharedProps
          { auth = sharedAuthFromPrincipal rt.principal
          , flash = SharedFlash {success = Nothing, notice = Nothing, error = Nothing, oldInput = Map.empty}
          , errors = KM.empty
          , csrfToken = activeState.activeCsrfToken
          , extra = extraObj
          }
      errProps =
        KM.fromList
          [ ("status", Aeson.toJSON (statusCode st))
          , ("message", String headline)
          ]
      mergedProps = mergeSharedProps errProps shared
      pageEnvelope =
        buildPageEnvelope
          "Errors/Status"
          mergedProps
          (TE.decodeUtf8Lenient rawUrlBytes)
          rt.assetVersion
  auditEnvelopeOrRespond rt isInertia pageEnvelope $
    if isInertia
      then
        pure $
          Wai.responseLBS
            st
            ( [ (hContentType, "application/json; charset=utf-8")
              , (hXInertia, "true")
              , (hVary, varyInertiaAcceptValue)
              ]
                <> cookieHdrs
            )
            (if isHead then LBS.empty else Aeson.encode pageEnvelope)
      else do
        htmlBody <-
          if isHead
            then pure LBS.empty
            else case mShellRt of
              Nothing -> pure (rt.renderRootShell pageEnvelope Nothing)
              Just shellRt -> do
                defLang <- shellRt.defaultLang req
                defHead <- shellRt.defaultHead req
                defBodyClass <- shellRt.defaultBodyClass req
                let shellCtx = resolveRootShellContext defLang defHead defBodyClass emptyRootShellOverrides
                pure (shellRt.renderRootShellWithContext shellCtx pageEnvelope Nothing)
        pure $
          Wai.responseLBS
            st
            ( [ (hContentType, "text/html; charset=utf-8")
              , (hVary, varyInertiaAcceptValue)
              ]
                <> cookieHdrs
            )
            htmlBody

extractServerErrorMessage :: ServerError -> Text
extractServerErrorMessage se =
  case Aeson.eitherDecode @Value se.errBody of
    Right (Object obj)
      | Just (String msg) <- KM.lookup "error" obj -> msg
    _ -> T.pack se.errReasonPhrase

catchInertiaServerError ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler Wai.Response ->
  Handler Wai.Response
catchInertiaServerError rt mShellRt req action =
  action `catchError` \se ->
    if se.errHTTPCode == 303
      then case lookup hLocation se.errHeaders of
        Just loc -> do
          cookieHdrs <- liftIO (rtCookiesIO rt)
          pure (Wai.responseLBS status303 ((hLocation, loc) : cookieHdrs) "")
        Nothing -> throwError se
      else
        if se.errHTTPCode `elem` [401, 403, 404, 409, 419, 422, 429]
          then
            let st = mkStatus se.errHTTPCode (BS8.pack se.errReasonPhrase)
                msg = extractServerErrorMessage se
                retryHdrs = [(k, v) | (k, v) <- se.errHeaders, k == "Retry-After"]
             in liftIO $ do
                  resp <- renderInertiaErrorWithShell rt mShellRt req st msg
                  pure (Wai.mapResponseHeaders (retryHdrs <>) resp)
          else throwError se

-- | Non-orphan HasServer instances for InertiaGet, BrowserForm, and BrowserDelete.
instance
  ( KnownSymbol pageId
  , HasContract props
  , HasContextEntry ctx InertiaRuntime
  , HasOptionalContextEntry ctx InertiaShellRuntime
  ) =>
  HasServer (InertiaGet pageId props) ctx
  where
  type ServerT (InertiaGet pageId props) m = m (Page pageId props)
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet, methodHead] req)
     in runAction
          (fmap (serveInertiaGet (T.pack (symbolVal (Proxy @pageId))) rt mShellRt req) checked)
          env
          req
          respond
          Route

ssrErrorTag :: SsrError -> Text
ssrErrorTag SsrDisabled = "disabled"
ssrErrorTag SsrCircuitOpen = "circuit_open"
ssrErrorTag (SsrTimeout _) = "timeout"
ssrErrorTag (SsrRemoteRejected _) = "remote_rejected"
ssrErrorTag (SsrPayloadTooLarge _ _) = "payload_too_large"
ssrErrorTag (SsrInvalidResponse _) = "invalid_response"
ssrErrorTag (SsrTransportError _) = "transport_error"

logSsrFallback :: InertiaRuntime -> Text -> IO ()
logSsrFallback rt reasonTag =
  case rt.secretAudit of
    Nothing -> pure ()
    Just (_, logger) ->
      logWithLevel
        logger
        LogWarn
        Nothing
        "inertia.ssr.fallback"
        (Map.singleton "reason" (Aeson.toJSON reasonTag))

renderHtmlWithOptionalSsr ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  RootShellOverrides ->
  Wai.Request ->
  Bool ->
  Value ->
  IO LazyByteString
renderHtmlWithOptionalSsr rt mShellRt overrides req isHead pageEnvelope
  | isHead = pure LBS.empty
  | otherwise = do
      mCompanion <- rt.htmlCompanionShell req
      baseHtml <-
        case mShellRt of
          Nothing -> pure (rt.renderRootShell pageEnvelope mCompanion)
          Just shellRt -> do
            defLang <- shellRt.defaultLang req
            defHead <- shellRt.defaultHead req
            defBodyClass <- shellRt.defaultBodyClass req
            let shellCtx = resolveRootShellContext defLang defHead defBodyClass overrides
            pure (shellRt.renderRootShellWithContext shellCtx pageEnvelope mCompanion)
      case rt.ssrRender of
        Nothing -> pure baseHtml
        Just runSsr -> do
          outcome <- try @SomeException (runSsr pageEnvelope)
          case outcome of
            Left ex
              | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
              | otherwise -> do
                  logSsrFallback rt "unexpected_exception"
                  pure baseHtml
            Right (Left err) -> do
              logSsrFallback rt (ssrErrorTag err)
              pure baseHtml
            Right (Right ssrPage) ->
              pure (injectSsrIntoHtml ssrPage baseHtml)

evaluateShellOverrides ::
  Monad m =>
  props ->
  [ShellOverrideEntry props m] ->
  m RootShellOverrides
evaluateShellOverrides propsVal =
  foldM
    ( \acc entry ->
        case entry of
          ShellOverridePure f -> pure (mergeRootShellOverrides acc (f propsVal))
          ShellOverrideAction act -> mergeRootShellOverrides acc <$> act propsVal
    )
    emptyRootShellOverrides

serveInertiaGet ::
  HasContract props =>
  Text ->
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler (Page pageId props) ->
  Handler Wai.Response
serveInertiaGet compName rt mShellRt req handlerAction = do
  let hdrs = Wai.requestHeaders req
      isInertia = isInertiaRequest hdrs
      isHead = Wai.requestMethod req == methodHead
      isReadMethod = Wai.requestMethod req == methodGet || isHead
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
  if isReadMethod && isInertia && isAssetVersionMismatch rt.assetVersion hdrs
    then do
      conflictCookies <- liftIO (sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle)
      case checkAssetVersionConflict rt.assetVersion req conflictCookies of
        Just conflictResp -> pure conflictResp
        Nothing -> pure (Wai.responseLBS status409 conflictCookies LBS.empty)
    else catchInertiaServerError rt mShellRt req $ do
      Page propsVal <- handlerAction
      (bag, csrf) <-
        liftIO $
          if isHead
            then peekFlashBag rt.sessionHandle
            else popFlashBag rt.sessionHandle
      sessionEncrypt <- liftIO (readEncryptHistoryHandle rt.sessionHandle)
      extraObj <- liftIO (rt.extraSharedProps req)
      cookieHdrs <-
        liftIO $
          if isHead
            then sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle
            else rtCookiesIO rt
      let baseObj =
            case contractToValue propsVal of
              Object o -> o
              other -> KM.singleton "data" other
          filteredObj = filterPartialProps isInertia compName hdrs (KM.union baseObj extraObj)
          shared =
            SharedProps
              { auth = sharedAuthFromPrincipal rt.principal
              , flash =
                  SharedFlash
                    { success = bag.flashSuccess
                    , notice = bag.flashNotice
                    , error = bag.flashError
                    , oldInput = bag.oldInput
                    }
              , errors = bag.pendingErrors
              , csrfToken = csrf
              , extra = KM.empty
              }
          mergedProps = mergeSharedProps filteredObj shared
          meta =
            emptyPageMetadata
              { metaEncryptHistory = sessionEncrypt
              , metaClearHistory = bag.pendingClearHistory
              }
          pageEnvelope =
            buildPageEnvelopeWith
              compName
              mergedProps
              (TE.decodeUtf8Lenient rawUrlBytes)
              rt.assetVersion
              hdrs
              meta
      liftIO . auditEnvelopeOrRespond rt isInertia pageEnvelope $
        if isInertia
          then
            pure $
              Wai.responseLBS
                status200
                ( [ (hContentType, "application/json; charset=utf-8")
                  , (hXInertia, "true")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                    <> cookieHdrs
                )
                (if isHead then LBS.empty else Aeson.encode pageEnvelope)
          else do
            htmlBody <- renderHtmlWithOptionalSsr rt mShellRt emptyRootShellOverrides req isHead pageEnvelope
            pure $
              Wai.responseLBS
                status200
                ( [ (hContentType, "text/html; charset=utf-8")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                    <> cookieHdrs
                )
                htmlBody

instance
  ( KnownSymbol pageId
  , HasContract props
  , HasContextEntry ctx InertiaRuntime
  , HasOptionalContextEntry ctx InertiaShellRuntime
  ) =>
  HasServer (InertiaGetLazy pageId props) ctx
  where
  type ServerT (InertiaGetLazy pageId props) m = PageWith pageId props m
  hoistServerWithContext _ _ nt pw = hoistPageWith nt pw
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet, methodHead] req)
     in runAction
          (fmap (serveInertiaGetLazy (T.pack (symbolVal (Proxy @pageId))) rt mShellRt req) checked)
          env
          req
          respond
          Route

serveInertiaGetLazy ::
  HasContract props =>
  Text ->
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  PageWith pageId props Handler ->
  Handler Wai.Response
serveInertiaGetLazy compName rt mShellRt req pw = do
  let hdrs = Wai.requestHeaders req
      isInertia = isInertiaRequest hdrs
      isHead = Wai.requestMethod req == methodHead
      isReadMethod = Wai.requestMethod req == methodGet || isHead
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
  if isReadMethod && isInertia && isAssetVersionMismatch rt.assetVersion hdrs
    then do
      conflictCookies <- liftIO (sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle)
      case checkAssetVersionConflict rt.assetVersion req conflictCookies of
        Just conflictResp -> pure conflictResp
        Nothing -> pure (Wai.responseLBS status409 conflictCookies LBS.empty)
    else catchInertiaServerError rt mShellRt req $ do
      propsVal <- pw.pageBaseAction
      let matchingPartial = isMatchingPartialReload isInertia compName hdrs
          hasOnly = matchingPartial && isJust (lookup hXInertiaPartialData hdrs)
          onlyKeys = if hasOnly then parseCsvHeaderKeys hXInertiaPartialData hdrs else Set.empty
          exceptKeys = if matchingPartial then parseCsvHeaderKeys hXInertiaPartialExcept hdrs else Set.empty
          exceptOnceKeys = parseCsvHeaderKeys hXInertiaExceptOnceProps hdrs
          shouldEvalDeferred key =
            matchingPartial
              && hasOnly
              && Set.member key onlyKeys
              && not (Set.member key exceptKeys)
      evaluatedDeferred <-
        fmap concat $
          mapM
            ( \entry ->
                if shouldEvalDeferred entry.deferredKey
                  then do
                    val <- entry.deferredEval
                    pure [(Key.fromText entry.deferredKey, val)]
                  else pure []
            )
            pw.pageDeferred
      onceResults <-
        mapM
          ( \entry ->
              let explicitlyRequested =
                    matchingPartial
                      && hasOnly
                      && Set.member entry.oncePropKey onlyKeys
                      && not (Set.member entry.oncePropKey exceptKeys)
                  excludedByPartial =
                    matchingPartial
                      && ( (hasOnly && not (Set.member entry.oncePropKey onlyKeys))
                             || Set.member entry.oncePropKey exceptKeys
                         )
                  excludedByOnceHeader =
                    Set.member entry.onceKey exceptOnceKeys && not explicitlyRequested
                  metaEntry = (entry.onceKey, OncePropMeta entry.oncePropKey entry.onceExpiresAt)
               in if excludedByPartial
                    then pure (Nothing, Nothing)
                    else
                      if excludedByOnceHeader
                        then pure (Nothing, Just metaEntry)
                        else do
                          val <- entry.onceEval
                          pure (Just (Key.fromText entry.oncePropKey, val), Just metaEntry)
          )
          pw.pageOnce
      let evaluatedOnce = [kv | (Just kv, _) <- onceResults]
          emittedOnceMeta = Map.fromList [me | (_, Just me) <- onceResults]
          skippedLazyKeys =
            Set.fromList $
              [ entry.deferredKey
              | entry <- pw.pageDeferred
              , not (shouldEvalDeferred entry.deferredKey)
              ]
                <> [ entry.oncePropKey
                   | (entry, (mVal, _)) <- zip pw.pageOnce onceResults
                   , case mVal of
                       Nothing -> True
                       Just _ -> False
                   ]
      (bag, csrf) <-
        liftIO $
          if isHead
            then peekFlashBag rt.sessionHandle
            else popFlashBag rt.sessionHandle
      sessionEncrypt <- liftIO (readEncryptHistoryHandle rt.sessionHandle)
      extraObj <- liftIO (rt.extraSharedProps req)
      cookieHdrs <-
        liftIO $
          if isHead
            then sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle
            else rtCookiesIO rt
      let baseObj =
            case contractToValue propsVal of
              Object o -> o
              other -> KM.singleton "data" other
          filteredBaseObj =
            KM.filterWithKey
              (\k _ -> not (Set.member (Key.toText k) skippedLazyKeys))
              (filterPartialProps isInertia compName hdrs (KM.union baseObj extraObj))
          lazyObj = KM.fromList (evaluatedDeferred <> evaluatedOnce)
          combinedObj = KM.union lazyObj filteredBaseObj
          shared =
            SharedProps
              { auth = sharedAuthFromPrincipal rt.principal
              , flash =
                  SharedFlash
                    { success = bag.flashSuccess
                    , notice = bag.flashNotice
                    , error = bag.flashError
                    , oldInput = bag.oldInput
                    }
              , errors = bag.pendingErrors
              , csrfToken = csrf
              , extra = KM.empty
              }
          mergedProps = mergeSharedProps combinedObj shared
          deferredMeta =
            if matchingPartial
              then Map.empty
              else
                Map.unionWith
                  (<>)
                  ( ( foldl
                        (\acc entry -> deferredPropGroup entry.deferredGroup entry.deferredKey acc)
                        emptyPageMetadata
                        pw.pageDeferred
                    ).metaDeferredProps
                  )
                  pw.pageMeta.metaDeferredProps
          propRootPresent k =
            let rootKey = fst (T.breakOn "." k)
             in KM.member (Key.fromText rootKey) combinedObj
          filterMergeKeys ks =
            if matchingPartial then filter propRootPresent ks else ks
          finalMeta =
            pw.pageMeta
              { metaDeferredProps = deferredMeta
              , metaMergeProps = filterMergeKeys pw.pageMeta.metaMergeProps
              , metaPrependProps = filterMergeKeys pw.pageMeta.metaPrependProps
              , metaDeepMergeProps = filterMergeKeys pw.pageMeta.metaDeepMergeProps
              , metaMatchPropsOn = filterMergeKeys pw.pageMeta.metaMatchPropsOn
              , metaOnceProps = Map.union emittedOnceMeta pw.pageMeta.metaOnceProps
              , metaEncryptHistory = pw.pageMeta.metaEncryptHistory || sessionEncrypt
              , metaClearHistory = pw.pageMeta.metaClearHistory || bag.pendingClearHistory
              }
          pageEnvelope =
            buildPageEnvelopeWith
              compName
              mergedProps
              (TE.decodeUtf8Lenient rawUrlBytes)
              rt.assetVersion
              hdrs
              finalMeta
      shellOverrides <-
        if isInertia || isHead || isNothing mShellRt
          then pure emptyRootShellOverrides
          else evaluateShellOverrides propsVal pw.pageShell
      liftIO . auditEnvelopeOrRespond rt isInertia pageEnvelope $
        if isInertia
          then
            pure $
              Wai.responseLBS
                status200
                ( [ (hContentType, "application/json; charset=utf-8")
                  , (hXInertia, "true")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                    <> cookieHdrs
                )
                (if isHead then LBS.empty else Aeson.encode pageEnvelope)
          else do
            htmlBody <- renderHtmlWithOptionalSsr rt mShellRt shellOverrides req isHead pageEnvelope
            pure $
              Wai.responseLBS
                status200
                ( [ (hContentType, "text/html; charset=utf-8")
                  , (hVary, varyInertiaAcceptValue)
                  ]
                    <> cookieHdrs
                )
                htmlBody

instance
  ( ReflectMethod method
  , HasContract req
  , HasContextEntry ctx InertiaRuntime
  , HasOptionalContextEntry ctx InertiaShellRuntime
  ) =>
  HasServer (BrowserForm method req) ctx
  where
  type ServerT (BrowserForm method req) m = req -> m BrowserAction
  hoistServerWithContext _ _ nt f = nt . f
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [reflectMethod (Proxy @method)] req)
     in runAction (fmap (serveBrowserForm @req rt mShellRt req) checked) env req respond Route

serveBrowserForm ::
  forall req.
  HasContract req =>
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  (req -> Handler BrowserAction) ->
  Handler Wai.Response
serveBrowserForm rt mShellRt req handlerFn =
  serveBrowserMutationWithReplay rt mShellRt req $ \replayReq ->
    catchInertiaServerError rt mShellRt replayReq $ do
      rawBody <- liftIO (Wai.strictRequestBody replayReq)
      let effectiveBody =
            if LBS8.null (LBS8.dropWhile isSpace rawBody)
              then "{}"
              else rawBody
      case decodeContract @req effectiveBody of
        Left err ->
          let errMsg =
                if rt.appEnvMode == Production
                  then "Invalid request payload."
                  else T.pack err
           in if isInertiaRequest (Wai.requestHeaders replayReq)
                then liftIO (renderInertiaErrorWithShell rt mShellRt replayReq status422 errMsg)
                else
                  pure $
                    Wai.responseLBS
                      status422
                      [(hContentType, "application/json; charset=utf-8")]
                      (Aeson.encode (object ["error" .= errMsg]))
        Right decoded -> do
          RedirectSeeOther loc <- handlerFn decoded
          cookieHdrs <- liftIO (rtCookiesIO rt)
          pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

instance
  (HasContextEntry ctx InertiaRuntime, HasOptionalContextEntry ctx InertiaShellRuntime) =>
  HasServer BrowserMultipartPost ctx
  where
  type ServerT BrowserMultipartPost m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodPost] req)
     in runAction (fmap (serveBrowserMultipartPost rt mShellRt req) checked) env req respond Route

serveBrowserMultipartPost ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserMultipartPost rt mShellRt req handlerAction =
  serveBrowserMutation rt mShellRt req $
    catchInertiaServerError rt mShellRt req $ do
      RedirectSeeOther loc <- handlerAction
      cookieHdrs <- liftIO (rtCookiesIO rt)
      pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

instance
  (HasContextEntry ctx InertiaRuntime, HasOptionalContextEntry ctx InertiaShellRuntime) =>
  HasServer BrowserDelete ctx
  where
  type ServerT BrowserDelete m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodDelete] req)
     in runAction (fmap (serveBrowserDelete rt mShellRt req) checked) env req respond Route

serveBrowserDelete ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserDelete rt mShellRt req handlerAction =
  serveBrowserMutationWithReplay rt mShellRt req $ \replayReq ->
    catchInertiaServerError rt mShellRt replayReq $ do
      RedirectSeeOther loc <- handlerAction
      cookieHdrs <- liftIO (rtCookiesIO rt)
      pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

instance
  (HasContextEntry ctx InertiaRuntime, HasOptionalContextEntry ctx InertiaShellRuntime) =>
  HasServer BrowserGetRedirect ctx
  where
  type ServerT BrowserGetRedirect m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        mShellRt = getOptionalContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet] req)
     in runAction (fmap (serveBrowserGetRedirect rt mShellRt req) checked) env req respond Route

serveBrowserGetRedirect ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserGetRedirect rt mShellRt req handlerAction =
  catchInertiaServerError rt mShellRt req $ do
    RedirectSeeOther loc <- handlerAction
    cookieHdrs <- liftIO (rtCookiesIO rt)
    pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

serveBrowserMutation ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  Handler Wai.Response ->
  Handler Wai.Response
serveBrowserMutation rt mShellRt req onVerified = do
  csrfOk <- liftIO (checkRequestCsrf rt.sessionHandle req)
  if csrfOk
    then onVerified
    else
      liftIO $
        renderInertiaErrorWithShell
          rt
          mShellRt
          req
          (mkStatus 419 "Page Expired")
          "CSRF token mismatch (419 Page Expired)."

serveBrowserMutationWithReplay ::
  InertiaRuntime ->
  Maybe InertiaShellRuntime ->
  Wai.Request ->
  (Wai.Request -> Handler Wai.Response) ->
  Handler Wai.Response
serveBrowserMutationWithReplay rt mShellRt req onVerified = do
  (mProvided, replayReq) <- liftIO (extractRequestCsrfTokenWithReplay req)
  csrfOk <- liftIO (checkRequestOrFormCsrf rt.sessionHandle replayReq mProvided)
  if csrfOk
    then onVerified replayReq
    else
      liftIO $
        renderInertiaErrorWithShell
          rt
          mShellRt
          replayReq
          (mkStatus 419 "Page Expired")
          "CSRF token mismatch (419 Page Expired)."

-- | Explicit PageRegistry mapping each Inertia component name to its prop contract and TS declarations.
data PageEntry = PageEntry
  { pageComponent :: !Text
  , pagePropsContractName :: !Text
  , pageDecls :: ![TsDecl]
  }
  deriving stock (Eq, Show)

newtype PageRegistry = PageRegistry {unPageRegistry :: Map Text PageEntry}
  deriving stock (Eq, Show)

data PageRegistryError
  = EmptyPageComponentName
  | DuplicatePageComponent !Text !Text !Text
  deriving stock (Eq, Show)

emptyPageRegistry :: PageRegistry
emptyPageRegistry = PageRegistry Map.empty

registerPage ::
  forall pageId props.
  (KnownSymbol pageId, HasContract props) =>
  Proxy (Page pageId props) ->
  PageRegistry ->
  Either PageRegistryError PageRegistry
registerPage _ (PageRegistry reg) =
  let compName = T.pack (symbolVal (Proxy @pageId))
      propsName = contractNameOf (Proxy @props)
      entry = PageEntry compName propsName (contractDeclsOf (Proxy @props))
   in if T.null (T.strip compName)
        then Left EmptyPageComponentName
        else case Map.lookup compName reg of
          Just existing -> Left (DuplicatePageComponent compName existing.pagePropsContractName propsName)
          Nothing -> Right (PageRegistry (Map.insert compName entry reg))

{- | Automatically populates a PageRegistry from any NamedRoutes API tree so the
contract generator does not depend on an opaque Value or hand-maintained list.
-}
class CollectPages api where
  collectPages :: Proxy api -> [PageEntry]

instance (CollectPages a, CollectPages b) => CollectPages (a :<|> b) where
  collectPages _ = collectPages (Proxy @a) <> collectPages (Proxy @b)

instance CollectPages sub => CollectPages ((seg :: Symbol) :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (Capture name a :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (QueryParam' mods name a :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (QueryParams name a :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (QueryFlag name :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (ReqBody ct a :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance CollectPages sub => CollectPages (Access level :> sub) where
  collectPages _ = collectPages (Proxy @sub)

instance (KnownSymbol pageId, HasContract props) => CollectPages (InertiaGet pageId props) where
  collectPages _ =
    [ PageEntry
        { pageComponent = T.pack (symbolVal (Proxy @pageId))
        , pagePropsContractName = contractNameOf (Proxy @props)
        , pageDecls = contractDeclsOf (Proxy @props)
        }
    ]

instance (KnownSymbol pageId, HasContract props) => CollectPages (InertiaGetLazy pageId props) where
  collectPages _ =
    [ PageEntry
        { pageComponent = T.pack (symbolVal (Proxy @pageId))
        , pagePropsContractName = contractNameOf (Proxy @props)
        , pageDecls = contractDeclsOf (Proxy @props)
        }
    ]

instance CollectPages (BrowserForm method req) where
  collectPages _ = []

instance CollectPages BrowserMultipartPost where
  collectPages _ = []

instance CollectPages StreamDownload where
  collectPages _ = []

instance CollectPages BrowserDelete where
  collectPages _ = []

instance CollectPages BrowserGetRedirect where
  collectPages _ = []

instance CollectPages (Verb method status ct a) where
  collectPages _ = []

instance CollectPages (NoContentVerb method) where
  collectPages _ = []

instance CollectPages Raw where
  collectPages _ = []

instance GCollectPages (Rep (routes AsApi)) => CollectPages (NamedRoutes routes) where
  collectPages _ = gCollectPages (Proxy @(Rep (routes AsApi)))

class GCollectPages f where
  gCollectPages :: Proxy f -> [PageEntry]

instance GCollectPages f => GCollectPages (M1 D c f) where
  gCollectPages _ = gCollectPages (Proxy @f)

instance GCollectPages f => GCollectPages (M1 C c f) where
  gCollectPages _ = gCollectPages (Proxy @f)

instance (GCollectPages a, GCollectPages b) => GCollectPages (a :*: b) where
  gCollectPages _ = gCollectPages (Proxy @a) <> gCollectPages (Proxy @b)

instance CollectPages sub => GCollectPages (M1 S s (K1 i sub)) where
  gCollectPages _ = collectPages (Proxy @sub)

pageRegistryFromApi ::
  forall api.
  CollectPages api =>
  Proxy api ->
  Either PageRegistryError PageRegistry
pageRegistryFromApi p = foldl insertOne (Right emptyPageRegistry) (collectPages p)
  where
    insertOne acc entry = do
      PageRegistry reg <- acc
      if T.null (T.strip entry.pageComponent)
        then Left EmptyPageComponentName
        else case Map.lookup entry.pageComponent reg of
          Just existing
            | existing == entry -> Right (PageRegistry reg)
            | otherwise ->
                Left
                  ( DuplicatePageComponent
                      entry.pageComponent
                      existing.pagePropsContractName
                      entry.pagePropsContractName
                  )
          Nothing -> Right (PageRegistry (Map.insert entry.pageComponent entry reg))

lookupPageContract :: Text -> PageRegistry -> Maybe PageEntry
lookupPageContract comp (PageRegistry reg) = Map.lookup comp reg

pageRegistryDecls :: PageRegistry -> [TsDecl]
pageRegistryDecls (PageRegistry reg) = concatMap (.pageDecls) (Map.elems reg)

pageRegistryComponentNames :: PageRegistry -> Set Text
pageRegistryComponentNames (PageRegistry reg) = Map.keysSet reg

pageRegistryPropsNames :: PageRegistry -> Set Text
pageRegistryPropsNames (PageRegistry reg) =
  Set.fromList [e.pagePropsContractName | e <- Map.elems reg]
