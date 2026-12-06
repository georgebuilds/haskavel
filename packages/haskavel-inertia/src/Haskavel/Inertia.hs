{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Haskavel.Inertia
Description : Framework-agnostic Inertia v3 server adapter and Servant route combinators.
License     : MIT

Provides type-checked Inertia v3 'Page' responses, 'InertiaGet' and
'BrowserForm' route combinators, compile-time 'PageRegistry' discovery, and
'InertiaRuntime' protocol negotiation without frontend runtime dependencies.
-}
module Haskavel.Inertia (
  Page (..),
  page,
  InertiaGet,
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
  renderInertiaError,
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
) where

import Control.Monad.Except (catchError, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Object, Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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

data InertiaGet (pageId :: Symbol) props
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
  }

-- | Non-orphan HasLink instances live alongside InertiaGet, BrowserForm, and BrowserDelete.
instance HasLink (InertiaGet pageId props) where
  type MkLink (InertiaGet pageId props) a = a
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
renderInertiaError rt req st headline = do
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
      else
        pure $
          Wai.responseLBS
            st
            ( [ (hContentType, "text/html; charset=utf-8")
              , (hVary, varyInertiaAcceptValue)
              ]
                <> cookieHdrs
            )
            (if isHead then LBS.empty else rt.renderRootShell pageEnvelope Nothing)

extractServerErrorMessage :: ServerError -> Text
extractServerErrorMessage se =
  case Aeson.eitherDecode @Value se.errBody of
    Right (Object obj)
      | Just (String msg) <- KM.lookup "error" obj -> msg
    _ -> T.pack se.errReasonPhrase

catchInertiaServerError ::
  InertiaRuntime ->
  Wai.Request ->
  Handler Wai.Response ->
  Handler Wai.Response
catchInertiaServerError rt req action =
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
                  resp <- renderInertiaError rt req st msg
                  pure (Wai.mapResponseHeaders (retryHdrs <>) resp)
          else throwError se

-- | Non-orphan HasServer instances for InertiaGet, BrowserForm, and BrowserDelete.
instance
  (KnownSymbol pageId, HasContract props, HasContextEntry ctx InertiaRuntime) =>
  HasServer (InertiaGet pageId props) ctx
  where
  type ServerT (InertiaGet pageId props) m = m (Page pageId props)
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet, methodHead] req)
     in runAction
          (fmap (serveInertiaGet (T.pack (symbolVal (Proxy @pageId))) rt req) checked)
          env
          req
          respond
          Route

serveInertiaGet ::
  HasContract props =>
  Text ->
  InertiaRuntime ->
  Wai.Request ->
  Handler (Page pageId props) ->
  Handler Wai.Response
serveInertiaGet compName rt req handlerAction = do
  let hdrs = Wai.requestHeaders req
      isInertia = isInertiaRequest hdrs
      isHead = Wai.requestMethod req == methodHead
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
  initialCookies <-
    liftIO $
      if isHead
        then sessionSetCookieHeadersIfMaterialized rt.secureCookies rt.sessionHandle
        else rtCookiesIO rt
  case checkAssetVersionConflict rt.assetVersion req initialCookies of
    Just conflictResp -> pure conflictResp
    Nothing ->
      catchInertiaServerError rt req $ do
        Page propsVal <- handlerAction
        (bag, csrf) <-
          liftIO $
            if isHead
              then peekFlashBag rt.sessionHandle
              else popFlashBag rt.sessionHandle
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
            filteredObj = filterPartialProps isInertia compName hdrs baseObj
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
                , extra = extraObj
                }
            mergedProps = mergeSharedProps filteredObj shared
            pageEnvelope =
              buildPageEnvelope compName mergedProps (TE.decodeUtf8Lenient rawUrlBytes) rt.assetVersion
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
              mCompanion <- if isHead then pure Nothing else rt.htmlCompanionShell req
              pure $
                Wai.responseLBS
                  status200
                  ( [ (hContentType, "text/html; charset=utf-8")
                    , (hVary, varyInertiaAcceptValue)
                    ]
                      <> cookieHdrs
                  )
                  (if isHead then LBS.empty else rt.renderRootShell pageEnvelope mCompanion)

instance
  (ReflectMethod method, HasContract req, HasContextEntry ctx InertiaRuntime) =>
  HasServer (BrowserForm method req) ctx
  where
  type ServerT (BrowserForm method req) m = req -> m BrowserAction
  hoistServerWithContext _ _ nt f = nt . f
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [reflectMethod (Proxy @method)] req)
     in runAction (fmap (serveBrowserForm @req rt req) checked) env req respond Route

serveBrowserForm ::
  forall req.
  HasContract req =>
  InertiaRuntime ->
  Wai.Request ->
  (req -> Handler BrowserAction) ->
  Handler Wai.Response
serveBrowserForm rt req handlerFn =
  serveBrowserMutationWithReplay rt req $ \replayReq ->
    catchInertiaServerError rt replayReq $ do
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
                then liftIO (renderInertiaError rt replayReq status422 errMsg)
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

instance HasContextEntry ctx InertiaRuntime => HasServer BrowserMultipartPost ctx where
  type ServerT BrowserMultipartPost m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodPost] req)
     in runAction (fmap (serveBrowserMultipartPost rt req) checked) env req respond Route

serveBrowserMultipartPost ::
  InertiaRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserMultipartPost rt req handlerAction =
  serveBrowserMutation rt req $
    catchInertiaServerError rt req $ do
      RedirectSeeOther loc <- handlerAction
      cookieHdrs <- liftIO (rtCookiesIO rt)
      pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

instance HasContextEntry ctx InertiaRuntime => HasServer BrowserDelete ctx where
  type ServerT BrowserDelete m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodDelete] req)
     in runAction (fmap (serveBrowserDelete rt req) checked) env req respond Route

serveBrowserDelete ::
  InertiaRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserDelete rt req handlerAction =
  serveBrowserMutationWithReplay rt req $ \replayReq ->
    catchInertiaServerError rt replayReq $ do
      RedirectSeeOther loc <- handlerAction
      cookieHdrs <- liftIO (rtCookiesIO rt)
      pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

instance HasContextEntry ctx InertiaRuntime => HasServer BrowserGetRedirect ctx where
  type ServerT BrowserGetRedirect m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet, methodHead] req)
     in runAction (fmap (serveBrowserGetRedirect rt req) checked) env req respond Route

serveBrowserGetRedirect ::
  InertiaRuntime ->
  Wai.Request ->
  Handler BrowserAction ->
  Handler Wai.Response
serveBrowserGetRedirect rt req handlerAction =
  catchInertiaServerError rt req $ do
    RedirectSeeOther loc <- handlerAction
    cookieHdrs <- liftIO (rtCookiesIO rt)
    pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : cookieHdrs) ""

serveBrowserMutation ::
  InertiaRuntime ->
  Wai.Request ->
  Handler Wai.Response ->
  Handler Wai.Response
serveBrowserMutation rt req onVerified = do
  csrfOk <- liftIO (checkRequestCsrf rt.sessionHandle req)
  if csrfOk
    then onVerified
    else
      liftIO $
        renderInertiaError
          rt
          req
          (mkStatus 419 "Page Expired")
          "CSRF token mismatch (419 Page Expired)."

serveBrowserMutationWithReplay ::
  InertiaRuntime ->
  Wai.Request ->
  (Wai.Request -> Handler Wai.Response) ->
  Handler Wai.Response
serveBrowserMutationWithReplay rt req onVerified = do
  (mProvided, replayReq) <- liftIO (extractRequestCsrfTokenWithReplay req)
  csrfOk <- liftIO (checkRequestOrFormCsrf rt.sessionHandle replayReq mProvided)
  if csrfOk
    then onVerified replayReq
    else
      liftIO $
        renderInertiaError
          rt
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
