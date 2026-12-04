{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Framework.Web.Inertia
  ( Page (..), page
  , InertiaGet, BrowserForm, BrowserPost, BrowserPut, BrowserPatch, BrowserDelete
  , BrowserAction (..), redirectSeeOther, InertiaRuntime (..)
  , escapeJsonForScriptTag, renderInertiaDocument
  ) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Framework.Contract (HasContract, contractToValue, decodeContract)
import Framework.Web.Session (SessionHandle (..), checkRequestCsrf, popFlashAndErrors, sessionSetCookieHeaders)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Network.HTTP.Types (Header, StdMethod (..), hContentType, hLocation, methodDelete, methodGet, methodHead, mkStatus, status200, status303, status409, status422)
import Network.Wai qualified as Wai
import Servant.API (HasLink (..), ReflectMethod (..))
import Servant.Server (Handler, HasContextEntry, HasServer (..), getContextEntry)
import Servant.Server.Internal.Delayed (addMethodCheck, runAction)
import Servant.Server.Internal.DelayedIO (DelayedIO, delayedFail)
import Servant.Server.Internal.RouteResult (RouteResult (..))
import Servant.Server.Internal.Router (leafRouter)
import Servant.Server.Internal.ServerError (err405)

newtype Page (pageId :: Symbol) props = Page { unPage :: props }
  deriving stock (Eq, Show)

page :: props -> Page pageId props
page = Page

data InertiaGet (pageId :: Symbol) props
data BrowserForm (method :: StdMethod) req
data BrowserDelete

type BrowserPost req  = BrowserForm 'POST req
type BrowserPut req   = BrowserForm 'PUT req
type BrowserPatch req = BrowserForm 'PATCH req

newtype BrowserAction = RedirectSeeOther { redirectLocation :: Text }
  deriving stock (Eq, Show)

redirectSeeOther :: Applicative m => Text -> m BrowserAction
redirectSeeOther = pure . RedirectSeeOther

data InertiaRuntime = InertiaRuntime
  { assetVersion       :: Text
  , sessionHandle      :: SessionHandle
  , csrfToken          :: Text
  , secureCookies      :: Bool
  , htmlCompanionShell :: Wai.Request -> IO (Maybe LazyByteString)
  , renderRootShell    :: Value -> Maybe LazyByteString -> LazyByteString
  }

instance HasLink (InertiaGet pageId props) where
  type MkLink (InertiaGet pageId props) a = a
  toLink toA _ = toA

instance HasLink (BrowserForm method req) where
  type MkLink (BrowserForm method req) a = a
  toLink toA _ = toA

instance HasLink BrowserDelete where
  type MkLink BrowserDelete a = a
  toLink toA _ = toA

escapeJsonForScriptTag :: LazyByteString -> LazyByteString
escapeJsonForScriptTag = Builder.toLazyByteString . LBS.foldr step mempty
  where
    step :: Word8 -> Builder.Builder -> Builder.Builder
    step 0x3C acc = Builder.byteString "\\u003c" <> acc
    step 0x3E acc = Builder.byteString "\\u003e" <> acc
    step 0x26 acc = Builder.byteString "\\u0026" <> acc
    step byte acc = Builder.word8 byte <> acc

renderInertiaDocument :: Value -> Maybe LazyByteString -> LazyByteString
renderInertiaDocument pageObj mCompanion =
  let escapedJson = escapeJsonForScriptTag (Aeson.encode pageObj)
      companionBlock = maybe "" (\c -> "<template id=\"stage0-hamlet-preview\">" <> c <> "</template>") mCompanion
   in "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>Laravel Haskell</title></head><body><div id=\"app\"></div>"
        <> companionBlock <> "<script type=\"application/json\" data-page=\"app\">" <> escapedJson <> "</script></body></html>"

filterPartialProps :: Bool -> Text -> [Header] -> Aeson.Object -> Aeson.Object
filterPartialProps isInertia compName hdrs baseObj
  | not isInertia = baseObj
  | lookup "X-Inertia-Partial-Component" hdrs /= Just (TE.encodeUtf8 compName) = baseObj
  | Just onlyRaw <- lookup "X-Inertia-Partial-Data" hdrs =
      let wanted = parseCsvKeys onlyRaw in KM.filterWithKey (\k _ -> Set.member (Key.toText k) wanted) baseObj
  | Just exceptRaw <- lookup "X-Inertia-Partial-Except" hdrs =
      let excluded = parseCsvKeys exceptRaw in KM.filterWithKey (\k _ -> not (Set.member (Key.toText k) excluded)) baseObj
  | otherwise = baseObj
  where
    parseCsvKeys = Set.fromList . filter (not . T.null) . map T.strip . T.splitOn "," . TE.decodeUtf8Lenient

methodGate :: [ByteString] -> Wai.Request -> DelayedIO ()
methodGate allowed req = if Wai.requestMethod req `elem` allowed then pure () else delayedFail err405

rtCookies :: InertiaRuntime -> [Header]
rtCookies rt = sessionSetCookieHeaders rt.secureCookies rt.sessionHandle.secret rt.sessionHandle.sessionId rt.csrfToken

instance (KnownSymbol pageId, HasContract props, HasContextEntry ctx InertiaRuntime) => HasServer (InertiaGet pageId props) ctx where
  type ServerT (InertiaGet pageId props) m = m (Page pageId props)
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodGet, methodHead] req)
     in runAction (fmap (serveInertiaGet (T.pack (symbolVal (Proxy @pageId))) rt req) checked) env req respond Route

serveInertiaGet :: HasContract props => Text -> InertiaRuntime -> Wai.Request -> Handler (Page pageId props) -> Handler Wai.Response
serveInertiaGet compName rt req handlerAction = do
  let hdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      mInertiaVer = TE.decodeUtf8Lenient <$> lookup "X-Inertia-Version" hdrs
      rawUrlBytes = Wai.rawPathInfo req <> Wai.rawQueryString req
      cookieHdrs = rtCookies rt
  if isInertia && maybe False (/= rt.assetVersion) mInertiaVer
    then pure $ Wai.responseLBS status409 (("X-Inertia-Location", rawUrlBytes) : cookieHdrs) ""
    else do
      Page propsVal <- handlerAction
      (errsVal, flashVal, csrf) <- liftIO (popFlashAndErrors rt.sessionHandle)
      let baseObj = case contractToValue propsVal of Object o -> o; other -> KM.singleton "data" other
          filteredObj = filterPartialProps isInertia compName hdrs baseObj
          mergedProps = Object (KM.insert "errors" errsVal (KM.insert "flash" flashVal (KM.insert "csrfToken" (String csrf) filteredObj)))
          pageEnvelope = object ["component" .= compName, "props" .= mergedProps, "url" .= TE.decodeUtf8Lenient rawUrlBytes, "version" .= rt.assetVersion, "clearHistory" .= False, "encryptHistory" .= False]
      if isInertia
        then pure $ Wai.responseLBS status200 ([(hContentType, "application/json; charset=utf-8"), ("X-Inertia", "true"), ("Vary", "X-Inertia")] <> cookieHdrs) (Aeson.encode pageEnvelope)
        else do
          mCompanion <- liftIO (rt.htmlCompanionShell req)
          pure $ Wai.responseLBS status200 ([(hContentType, "text/html; charset=utf-8"), ("Vary", "X-Inertia")] <> cookieHdrs) (rt.renderRootShell pageEnvelope mCompanion)

instance (ReflectMethod method, HasContract req, HasContextEntry ctx InertiaRuntime) => HasServer (BrowserForm method req) ctx where
  type ServerT (BrowserForm method req) m = req -> m BrowserAction
  hoistServerWithContext _ _ nt f = nt . f
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [reflectMethod (Proxy @method)] req)
     in runAction (fmap (serveBrowserForm @req rt req) checked) env req respond Route

serveBrowserForm :: forall req. HasContract req => InertiaRuntime -> Wai.Request -> (req -> Handler BrowserAction) -> Handler Wai.Response
serveBrowserForm rt req handlerFn = serveBrowserMutation rt req $ do
  rawBody <- liftIO (Wai.strictRequestBody req)
  case decodeContract @req rawBody of
    Left err -> pure $ Wai.responseLBS status422 [(hContentType, "application/json; charset=utf-8")] (Aeson.encode (object ["error" .= T.pack err]))
    Right decoded -> do
      RedirectSeeOther loc <- handlerFn decoded
      pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : rtCookies rt) ""

instance HasContextEntry ctx InertiaRuntime => HasServer BrowserDelete ctx where
  type ServerT BrowserDelete m = m BrowserAction
  hoistServerWithContext _ _ nt action = nt action
  route Proxy ctx delayed = leafRouter $ \env req respond ->
    let rt = getContextEntry ctx
        checked = addMethodCheck delayed (methodGate [methodDelete] req)
     in runAction (fmap (serveBrowserDelete rt req) checked) env req respond Route

serveBrowserDelete :: InertiaRuntime -> Wai.Request -> Handler BrowserAction -> Handler Wai.Response
serveBrowserDelete rt req handlerAction = serveBrowserMutation rt req $ do
  RedirectSeeOther loc <- handlerAction
  pure $ Wai.responseLBS status303 ((hLocation, TE.encodeUtf8 loc) : rtCookies rt) ""

serveBrowserMutation :: InertiaRuntime -> Wai.Request -> Handler Wai.Response -> Handler Wai.Response
serveBrowserMutation rt req onVerified = do
  csrfOk <- liftIO (checkRequestCsrf rt.sessionHandle req)
  if csrfOk
    then onVerified
    else pure $ Wai.responseLBS (mkStatus 419 "Page Expired") [(hContentType, "text/plain; charset=utf-8")] "CSRF token mismatch (419 Page Expired)."
