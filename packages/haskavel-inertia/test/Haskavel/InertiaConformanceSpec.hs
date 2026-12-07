{-# LANGUAGE TypeOperators #-}

module Haskavel.InertiaConformanceSpec (spec) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON (..), Value (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Haskavel.Auth (Principal (..))
import Haskavel.Broadcast (Channel (..), ChannelType (..))
import Haskavel.Config (AppEnvMode (..))
import Haskavel.Config.Secret (mkSecret)
import Haskavel.Contract (
  Deferred (..),
  HasContract (..),
  Merge (..),
  Once (..),
  deferredField,
  listContract,
  mergeField,
  objectContract,
  onceField,
  reqField,
  textContract,
 )
import Haskavel.Inertia (
  BrowserDelete,
  BrowserPatch,
  BrowserPost,
  BrowserPut,
  InertiaGet,
  InertiaGetLazy,
  InertiaRuntime (..),
  LiveListenerSpec (..),
  livePropWithThrottle,
  page,
  pageWith,
  redirectSeeOther,
  renderInertiaDocument,
  renderInertiaError,
  withDeepMergeProp,
  withDeferredProp,
  withDeferredPropDefault,
  withEncryptHistory,
  withLiveProp,
  withMatchPropsOn,
  withMergeProp,
  withOnceProp,
  withOncePropAs,
  withPrependProp,
 )
import Haskavel.Services (noopLogger, systemClock)
import Haskavel.Web.Security (SecretAuditConfig (..))
import Haskavel.Web.Session (
  defaultSessionConfig,
  newInMemorySessionStore,
  putFlashClearHistory,
  putFlashErrors,
  putFlashSuccess,
  resolveOrInitSession,
 )
import Network.HTTP.Types (
  Header,
  decodePathSegments,
  hCookie,
  parseQuery,
  status500,
  statusCode,
 )
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  srequest,
 )
import Servant.API (NamedRoutes, (:-), (:>))
import Servant.Server (Context (..), Handler, ServerError (..), err404, err409, serveWithContext)
import Servant.Server.Generic (AsServerT)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe, shouldSatisfy)

data DemoProps = DemoProps
  { title :: !Text
  , summary :: !Text
  , secondary :: !Text
  }
  deriving stock (Eq, Show)

instance HasContract DemoProps where
  contract =
    objectContract "DemoProps" $
      DemoProps
        <$> reqField "title" (.title) textContract
        <*> reqField "summary" (.summary) textContract
        <*> reqField "secondary" (.secondary) textContract

newtype XssProps = XssProps {payload :: Text}
  deriving stock (Eq, Show)

instance HasContract XssProps where
  contract =
    objectContract "XssProps" $
      XssProps <$> reqField "payload" (.payload) textContract

data CollisionProps = CollisionProps
  { csrfToken :: !Text
  , auth :: !Text
  , appTag :: !Text
  }
  deriving stock (Eq, Show)

instance HasContract CollisionProps where
  contract =
    objectContract "CollisionProps" $
      CollisionProps
        <$> reqField "csrfToken" (.csrfToken) textContract
        <*> reqField "auth" (.auth) textContract
        <*> reqField "appTag" (.appTag) textContract

newtype SecretLeakProps = SecretLeakProps {secretKey :: Text}
  deriving stock (Eq, Show)

instance HasContract SecretLeakProps where
  contract =
    objectContract "SecretLeakProps" $
      SecretLeakProps <$> reqField "secret_key" (.secretKey) textContract

newtype DemoForm = DemoForm {formTitle :: Text}
  deriving stock (Eq, Show)

instance HasContract DemoForm where
  contract =
    objectContract "DemoForm" $
      DemoForm <$> reqField "title" (.formTitle) textContract

data DeferredDemoProps = DeferredDemoProps
  { title :: !Text
  , metrics :: !(Deferred Text)
  , recommendations :: !(Deferred [Text])
  }
  deriving stock (Eq, Show)

instance HasContract DeferredDemoProps where
  contract =
    objectContract "DeferredDemoProps" $
      DeferredDemoProps
        <$> reqField "title" (.title) textContract
        <*> deferredField "metrics" (.metrics) textContract
        <*> deferredField "recommendations" (.recommendations) (listContract textContract)

data MergeDemoProps = MergeDemoProps
  { feed :: !(Merge [Text])
  , alerts :: !(Merge [Text])
  , filters :: !(Merge Text)
  }
  deriving stock (Eq, Show)

instance HasContract MergeDemoProps where
  contract =
    objectContract "MergeDemoProps" $
      MergeDemoProps
        <$> mergeField "feed" (.feed) (listContract textContract)
        <*> mergeField "alerts" (.alerts) (listContract textContract)
        <*> mergeField "filters" (.filters) textContract

data OnceDemoProps = OnceDemoProps
  { title :: !Text
  , plans :: !(Once [Text])
  , tier :: !(Once Text)
  }
  deriving stock (Eq, Show)

instance HasContract OnceDemoProps where
  contract =
    objectContract "OnceDemoProps" $
      OnceDemoProps
        <$> reqField "title" (.title) textContract
        <*> onceField "plans" (.plans) (listContract textContract)
        <*> onceField "tier" (.tier) textContract

newtype LiveDemoProps = LiveDemoProps {notifications :: [Text]}
  deriving stock (Eq, Show)

instance HasContract LiveDemoProps where
  contract =
    objectContract "LiveDemoProps" $
      LiveDemoProps <$> reqField "notifications" (.notifications) (listContract textContract)

data LazyCounters = LazyCounters
  { metricsExecCount :: !(IORef Int)
  , recsExecCount :: !(IORef Int)
  , plansExecCount :: !(IORef Int)
  , tierExecCount :: !(IORef Int)
  }

newLazyCounters :: IO LazyCounters
newLazyCounters =
  LazyCounters
    <$> newIORef 0
    <*> newIORef 0
    <*> newIORef 0
    <*> newIORef 0

data ConformanceRoutes mode = ConformanceRoutes
  { showDemo :: mode :- "demo" :> InertiaGet "Demo/Show" DemoProps
  , postDemo :: mode :- "demo" :> BrowserPost DemoForm
  , putDemo :: mode :- "demo" :> BrowserPut DemoForm
  , patchDemo :: mode :- "demo" :> BrowserPatch DemoForm
  , deleteDemo :: mode :- "demo" :> BrowserDelete
  , xssDemo :: mode :- "xss" :> InertiaGet "Demo/Xss" XssProps
  , collisionDemo :: mode :- "collision" :> InertiaGet "Demo/Collision" CollisionProps
  , secretLeakDemo :: mode :- "secret-leak" :> InertiaGet "Demo/SecretLeak" SecretLeakProps
  , missingDemo :: mode :- "missing" :> InertiaGet "Demo/Show" DemoProps
  , conflictDemo :: mode :- "conflict" :> InertiaGet "Demo/Show" DemoProps
  , evilPathDemo :: mode :- "evil.example" :> "path" :> InertiaGet "Demo/Show" DemoProps
  , lazyDeferredDemo :: mode :- "lazy-deferred" :> InertiaGetLazy "Demo/Deferred" DeferredDemoProps
  , lazyMergeDemo :: mode :- "lazy-merge" :> InertiaGetLazy "Demo/Merge" MergeDemoProps
  , lazyOnceDemo :: mode :- "lazy-once" :> InertiaGetLazy "Demo/Once" OnceDemoProps
  , encryptedDemo :: mode :- "encrypted-page" :> InertiaGetLazy "Demo/Encrypted" DemoProps
  , triggerClearHistoryDemo :: mode :- "trigger-clear-history" :> BrowserPost DemoForm
  , lazyLiveDemo :: mode :- "lazy-live" :> InertiaGetLazy "Demo/Live" LiveDemoProps
  }
  deriving stock (Generic)

data ExpectedEnvelope = ExpectedEnvelope
  { component :: !Text
  , url :: !Text
  , version :: !Text
  , clearHistory :: !Bool
  , encryptHistory :: !Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ExpectedEnvelope where
  parseJSON = withObject "ExpectedEnvelope" $ \o ->
    ExpectedEnvelope
      <$> o .: "component"
      <*> o .: "url"
      <*> o .: "version"
      <*> o .: "clearHistory"
      <*> o .: "encryptHistory"

data ConformanceStep = ConformanceStep
  { stepName :: !Text
  , method :: !Text
  , path :: !Text
  , principalModeOverride :: !(Maybe Text)
  , headers :: !(Map Text Text)
  , body :: !Text
  , useSessionCookies :: !Bool
  , useXsrfHeader :: !Bool
  , captureSessionCookies :: !Bool
  , expectStatus :: !Int
  , expectHeaders :: !(Map Text Text)
  , forbidHeaders :: ![Text]
  , expectBodyEmpty :: !(Maybe Bool)
  , expectHtmlSubstrings :: ![Text]
  , forbidHtmlSubstrings :: ![Text]
  , extractScriptPageJson :: !Bool
  , expectEnvelope :: !(Maybe ExpectedEnvelope)
  , expectEnvelopeKeysAbsent :: ![Text]
  , expectPropsPresent :: ![Text]
  , expectPropsAbsent :: ![Text]
  , expectJsonPaths :: !(Map Text Value)
  , forbidJsonPaths :: ![Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ConformanceStep where
  parseJSON = withObject "ConformanceStep" $ \o ->
    ConformanceStep
      <$> o .: "name"
      <*> o .: "method"
      <*> o .: "path"
      <*> o .:? "principalMode"
      <*> o .:? "headers" .!= Map.empty
      <*> o .:? "body" .!= ""
      <*> o .:? "useSessionCookies" .!= False
      <*> o .:? "useXsrfHeader" .!= False
      <*> o .:? "captureSessionCookies" .!= False
      <*> o .: "expectStatus"
      <*> o .:? "expectHeaders" .!= Map.empty
      <*> o .:? "forbidHeaders" .!= []
      <*> o .:? "expectBodyEmpty"
      <*> o .:? "expectHtmlSubstrings" .!= []
      <*> o .:? "forbidHtmlSubstrings" .!= []
      <*> o .:? "extractScriptPageJson" .!= False
      <*> o .:? "expectEnvelope"
      <*> o .:? "expectEnvelopeKeysAbsent" .!= []
      <*> o .:? "expectPropsPresent" .!= []
      <*> o .:? "expectPropsAbsent" .!= []
      <*> o .:? "expectJsonPaths" .!= Map.empty
      <*> o .:? "forbidJsonPaths" .!= []

data ConformanceFixture = ConformanceFixture
  { schemaVersion :: !Int
  , fixtureId :: !Text
  , title :: !Text
  , category :: !Text
  , appEnvMode :: !Text
  , principalMode :: !Text
  , enableSecretAudit :: !Bool
  , steps :: ![ConformanceStep]
  }
  deriving stock (Eq, Show)

instance FromJSON ConformanceFixture where
  parseJSON = withObject "ConformanceFixture" $ \o ->
    ConformanceFixture
      <$> o .: "schemaVersion"
      <*> o .: "id"
      <*> o .: "title"
      <*> o .: "category"
      <*> o .:? "appEnvMode" .!= "development"
      <*> o .:? "principalMode" .!= "authenticated"
      <*> o .:? "enableSecretAudit" .!= False
      <*> o .: "steps"

data CookieJar = CookieJar
  { cookieHeader :: !Text
  , xsrfToken :: !Text
  }
  deriving stock (Eq, Show)

emptyCookieJar :: CookieJar
emptyCookieJar = CookieJar {cookieHeader = "", xsrfToken = ""}

conformanceAssetVersion :: Text
conformanceAssetVersion = "vite-conformance-v1"

authenticatedTestPrincipal :: Principal
authenticatedTestPrincipal =
  Principal
    { principalId = "user-7"
    , principalAccountId = Just 7
    , principalEmail = Just "editor@example.test"
    , principalDisplayName = Just "Demo Editor"
    , principalRoles = ["editor"]
    , principalEmailVerified = True
    , principalSessionId = Just "secret-session-id-777"
    }

principalFromMode :: Text -> Maybe Principal
principalFromMode modeTxt =
  case T.toLower modeTxt of
    "anonymous" -> Nothing
    _ -> Just authenticatedTestPrincipal

envModeFromText :: Text -> AppEnvMode
envModeFromText modeTxt =
  case T.toLower modeTxt of
    "production" -> Production
    "test" -> Test
    _ -> Development

mkConformanceApp :: AppEnvMode -> Bool -> IORef (Maybe Principal) -> IO Wai.Application
mkConformanceApp envMode enableAudit principalRef = do
  counters <- newLazyCounters
  mkConformanceAppWithCounters envMode enableAudit principalRef counters

mkConformanceAppWithCounters ::
  AppEnvMode -> Bool -> IORef (Maybe Principal) -> LazyCounters -> IO Wai.Application
mkConformanceAppWithCounters envMode enableAudit principalRef counters = do
  store <- newInMemorySessionStore systemClock defaultSessionConfig
  let secretKey = mkSecret "inertia-conformance-spec-secret-key-at-least-32-bytes"
      auditCfg =
        SecretAuditConfig
          { forbiddenKeySubstrings = Set.fromList ["secret_key"]
          , allowedExactKeys = Set.fromList ["csrftoken", "csrf_token", "xsrf_token"]
          , canarySecretValues = ["conformance-canary-secret-value-999999"]
          }
      mSecretAudit = if enableAudit then Just (auditCfg, noopLogger) else Nothing
  pure $ \req respond -> do
    (sh, csrf) <- resolveOrInitSession store secretKey defaultSessionConfig Nothing req
    mPrincipal <- readIORef principalRef
    let rt =
          InertiaRuntime
            { appEnvMode = envMode
            , assetVersion = conformanceAssetVersion
            , sessionHandle = sh
            , csrfToken = csrf
            , principal = mPrincipal
            , extraSharedProps =
                const (pure (KM.fromList [("appTag", String "extra"), ("extraOnly", String "kept")]))
            , secureCookies = False
            , secretAudit = mSecretAudit
            , htmlCompanionShell = const (pure Nothing)
            , renderRootShell = renderInertiaDocument
            , ssrRender = Nothing
            }
        server :: ConformanceRoutes (AsServerT Handler)
        server =
          ConformanceRoutes
            { showDemo =
                pure $
                  page
                    DemoProps
                      { title = "Hello"
                      , summary = "Summary"
                      , secondary = "Secondary"
                      }
            , postDemo = \form ->
                if T.null (T.strip form.formTitle)
                  then do
                    liftIO (putFlashErrors sh (Map.singleton "title" "Title is required."))
                    redirectSeeOther "/demo"
                  else do
                    liftIO (putFlashSuccess sh "Saved!")
                    redirectSeeOther "/demo"
            , putDemo = \_ -> do
                liftIO (putFlashSuccess sh "Updated!")
                redirectSeeOther "/demo"
            , patchDemo = \_ -> do
                liftIO (putFlashSuccess sh "Patched!")
                redirectSeeOther "/demo"
            , deleteDemo = do
                liftIO (putFlashSuccess sh "Deleted!")
                redirectSeeOther "/demo"
            , xssDemo =
                pure $
                  page
                    XssProps
                      { payload = "</script><script>evil()</script><!--\x2028\x2029&"
                      }
            , collisionDemo =
                pure $
                  page
                    CollisionProps
                      { csrfToken = "spoofed-csrf"
                      , auth = "spoofed-auth"
                      , appTag = "page-wins"
                      }
            , secretLeakDemo =
                pure $
                  page
                    SecretLeakProps
                      { secretKey = "conformance-canary-secret-value-999999"
                      }
            , missingDemo =
                throwError err404 {errBody = "{\"error\":\"Item not found\"}"}
            , conflictDemo =
                throwError err409 {errBody = "{\"error\":\"Already published.\"}"}
            , evilPathDemo =
                pure $
                  page
                    DemoProps
                      { title = "Evil"
                      , summary = "Path"
                      , secondary = "Fallback"
                      }
            , lazyDeferredDemo =
                withDeferredPropDefault
                  "recommendations"
                  ( do
                      liftIO (modifyIORef' counters.recsExecCount (+ 1))
                      pure (["rec-1", "rec-2"] :: [Text])
                  )
                  $ withDeferredProp
                    "metrics"
                    "analytics"
                    ( do
                        liftIO (modifyIORef' counters.metricsExecCount (+ 1))
                        pure ("computed-metrics-v1" :: Text)
                    )
                  $ pageWith
                    ( pure
                        DeferredDemoProps
                          { title = "Dashboard"
                          , metrics = Deferred Nothing
                          , recommendations = Deferred Nothing
                          }
                    )
            , lazyMergeDemo =
                withMatchPropsOn "feed.id"
                  . withDeepMergeProp "filters"
                  . withPrependProp "alerts"
                  . withMergeProp "feed"
                  $ pageWith
                    ( pure
                        MergeDemoProps
                          { feed = Merge ["post-1", "post-2"]
                          , alerts = Merge ["alert-1"]
                          , filters = Merge "active"
                          }
                    )
            , lazyOnceDemo =
                withOncePropAs
                  "billingTier"
                  "tier"
                  (Just 1900000000000)
                  ( do
                      liftIO (modifyIORef' counters.tierExecCount (+ 1))
                      pure ("pro" :: Text)
                  )
                  $ withOnceProp
                    "plans"
                    Nothing
                    ( do
                        liftIO (modifyIORef' counters.plansExecCount (+ 1))
                        pure (["free", "pro"] :: [Text])
                    )
                  $ pageWith
                    ( pure
                        OnceDemoProps
                          { title = "Billing"
                          , plans = Once Nothing
                          , tier = Once Nothing
                          }
                    )
            , encryptedDemo =
                withEncryptHistory $
                  pageWith
                    ( pure
                        DemoProps
                          { title = "Private"
                          , summary = "Encrypted"
                          , secondary = "History"
                          }
                    )
            , triggerClearHistoryDemo = \_ -> do
                liftIO (putFlashClearHistory sh)
                redirectSeeOther "/demo"
            , lazyLiveDemo =
                withLiveProp
                  "notifications"
                  ( livePropWithThrottle
                      250
                      [ LiveListenerSpec
                          { liveChannel = Channel {channelType = PrivateChannel, channelName = "accounts.user-7"}
                          , liveEvents = ["NotificationCreated"]
                          }
                      ]
                  )
                  $ pageWith
                    ( pure
                        LiveDemoProps
                          { notifications = ["welcome"]
                          }
                    )
            }
        ctx = rt :. EmptyContext
    if Wai.rawPathInfo req == "/server-error"
      then renderInertiaError rt req status500 "Internal Server Error" >>= respond
      else serveWithContext (Proxy @(NamedRoutes ConformanceRoutes)) ctx server req respond

sendRawWai ::
  Wai.Application -> ByteString -> ByteString -> [Header] -> LazyByteString -> IO SResponse
sendRawWai app method rawPathAndQuery hdrs reqBody =
  let (rawPath, rawQuery) = BS8.break (== '?') rawPathAndQuery
      segments = filter (not . T.null) (decodePathSegments rawPath)
      waiReq =
        defaultRequest
          { Wai.requestMethod = method
          , Wai.rawPathInfo = rawPath
          , Wai.rawQueryString = rawQuery
          , Wai.pathInfo = segments
          , Wai.queryString = parseQuery rawQuery
          , Wai.requestHeaders = hdrs
          }
   in runSession
        ( srequest
            SRequest
              { simpleRequest = waiReq
              , simpleRequestBody = reqBody
              }
        )
        app

updateCookieJar :: [Header] -> CookieJar -> CookieJar
updateCookieJar respHeaders prev =
  let setCookies = [TE.decodeUtf8Lenient v | (k, v) <- respHeaders, k == CI.mk "Set-Cookie"]
      pairs = map (fst . T.breakOn ";") setCookies
      nextCookieHeader =
        if null pairs
          then prev.cookieHeader
          else T.intercalate "; " pairs
      nextXsrf =
        case [T.drop (T.length "XSRF-TOKEN=") p | p <- pairs, "XSRF-TOKEN=" `T.isPrefixOf` p] of
          (tok : _) -> tok
          [] -> prev.xsrfToken
   in CookieJar {cookieHeader = nextCookieHeader, xsrfToken = nextXsrf}

extractScriptPageJsonBytes :: LazyByteString -> Either String LazyByteString
extractScriptPageJsonBytes htmlBytes =
  let htmlTxt = TE.decodeUtf8Lenient (LBS.toStrict htmlBytes)
      openTag = "<script type=\"application/json\" data-page=\"app\">"
      (_, afterOpen) = T.breakOn openTag htmlTxt
   in if T.null afterOpen
        then
          Left "Could not find <script type=\"application/json\" data-page=\"app\"> element in HTML response"
        else
          let contentStart = T.drop (T.length openTag) afterOpen
              (jsonTxt, afterClose) = T.breakOn "</script>" contentStart
           in if T.null afterClose
                then Left "Unterminated Inertia <script> element in HTML response"
                else Right (LBS.fromStrict (TE.encodeUtf8 jsonTxt))

lookupJsonPath :: Text -> Value -> Maybe Value
lookupJsonPath dotted rootVal = go (T.splitOn "." dotted) rootVal
  where
    go [] v = Just v
    go (seg : rest) (Object km) =
      case KM.lookup (Key.fromText seg) km of
        Just nextVal -> go rest nextVal
        Nothing -> Nothing
    go _ _ = Nothing

needsJsonDecode :: ConformanceStep -> Bool
needsJsonDecode step =
  step.extractScriptPageJson
    || step.expectEnvelope /= Nothing
    || not (null step.expectEnvelopeKeysAbsent)
    || not (null step.expectPropsPresent)
    || not (null step.expectPropsAbsent)
    || not (Map.null step.expectJsonPaths)
    || not (null step.forbidJsonPaths)

runFixture :: ConformanceFixture -> IO ()
runFixture fixture = do
  fixture.schemaVersion `shouldBe` 1
  fixture.steps `shouldSatisfy` (not . null)
  principalRef <- newIORef (principalFromMode fixture.principalMode)
  app <- mkConformanceApp (envModeFromText fixture.appEnvMode) fixture.enableSecretAudit principalRef
  jarRef <- newIORef emptyCookieJar
  forM_ fixture.steps $ \step -> do
    let effectivePrincipalMode = fromMaybe fixture.principalMode step.principalModeOverride
    writeIORef principalRef (principalFromMode effectivePrincipalMode)
    jar <- readIORef jarRef
    let cookieHdr =
          [ (hCookie, TE.encodeUtf8 jar.cookieHeader) | step.useSessionCookies && not (T.null jar.cookieHeader)
          ]
        xsrfHdr =
          [ (CI.mk "X-XSRF-TOKEN", TE.encodeUtf8 jar.xsrfToken)
          | step.useXsrfHeader && not (T.null jar.xsrfToken)
          ]
        explicitHdrs =
          [(CI.mk (TE.encodeUtf8 k), TE.encodeUtf8 v) | (k, v) <- Map.toList step.headers]
        reqHdrs = cookieHdr <> xsrfHdr <> explicitHdrs
    resp <-
      sendRawWai
        app
        (TE.encodeUtf8 step.method)
        (TE.encodeUtf8 step.path)
        reqHdrs
        (LBS.fromStrict (TE.encodeUtf8 step.body))
    when step.captureSessionCookies $
      writeIORef jarRef (updateCookieJar (simpleHeaders resp) jar)
    let ctxLabel = T.unpack (fixture.fixtureId <> "/" <> step.stepName)
        actualStatus = statusCode (simpleStatus resp)
    when (actualStatus /= step.expectStatus) $
      expectationFailure
        ( ctxLabel
            <> ": expected HTTP status "
            <> show step.expectStatus
            <> ", got "
            <> show actualStatus
            <> " (body: "
            <> T.unpack (TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp)))
            <> ")"
        )
    forM_ (Map.toList step.expectHeaders) $ \(hName, expectedVal) -> do
      let ciName = CI.mk (TE.encodeUtf8 hName)
          actualVal = fmap TE.decodeUtf8Lenient (lookup ciName (simpleHeaders resp))
      when (actualVal /= Just expectedVal) $
        expectationFailure
          ( ctxLabel
              <> ": header "
              <> T.unpack hName
              <> " expected "
              <> show (Just expectedVal)
              <> ", got "
              <> show actualVal
          )
    forM_ step.forbidHeaders $ \hName -> do
      let ciName = CI.mk (TE.encodeUtf8 hName)
      case lookup ciName (simpleHeaders resp) of
        Just foundVal ->
          expectationFailure
            ( ctxLabel
                <> ": forbidden header "
                <> T.unpack hName
                <> " was present with value "
                <> show foundVal
            )
        Nothing -> pure ()
    forM_ step.expectBodyEmpty $ \shouldBeEmpty ->
      if shouldBeEmpty
        then
          when (not (LBS.null (simpleBody resp))) $
            expectationFailure (ctxLabel <> ": expected empty response body, got " <> show (simpleBody resp))
        else
          when (LBS.null (simpleBody resp)) $
            expectationFailure (ctxLabel <> ": expected non-empty response body")
    let bodyTxt = TE.decodeUtf8Lenient (LBS.toStrict (simpleBody resp))
    forM_ step.expectHtmlSubstrings $ \needle ->
      unless (needle `T.isInfixOf` bodyTxt) $
        expectationFailure (ctxLabel <> ": response body missing expected substring " <> show needle)
    forM_ step.forbidHtmlSubstrings $ \needle ->
      when (needle `T.isInfixOf` bodyTxt) $
        expectationFailure (ctxLabel <> ": response body contained forbidden substring " <> show needle)
    when (needsJsonDecode step) $ do
      rawJsonBytes <-
        if step.extractScriptPageJson
          then case extractScriptPageJsonBytes (simpleBody resp) of
            Left err -> expectationFailure (ctxLabel <> ": " <> err) >> pure LBS.empty
            Right bs -> pure bs
          else pure (simpleBody resp)
      decodedVal <-
        case eitherDecode @Value rawJsonBytes of
          Left err ->
            expectationFailure (ctxLabel <> ": failed to decode JSON payload: " <> err) >> pure Null
          Right v -> pure v
      case decodedVal of
        Object rootObj -> do
          forM_ step.expectEnvelope $ \env -> do
            KM.lookup "component" rootObj `shouldBe` Just (String env.component)
            KM.lookup "url" rootObj `shouldBe` Just (String env.url)
            KM.lookup "version" rootObj `shouldBe` Just (String env.version)
            KM.lookup "clearHistory" rootObj `shouldBe` Just (Bool env.clearHistory)
            KM.lookup "encryptHistory" rootObj `shouldBe` Just (Bool env.encryptHistory)
          forM_ step.expectEnvelopeKeysAbsent $ \k ->
            when (KM.member (Key.fromText k) rootObj) $
              expectationFailure (ctxLabel <> ": expected top-level envelope key " <> show k <> " to be absent")
          when (not (null step.expectPropsPresent) || not (null step.expectPropsAbsent)) $
            case KM.lookup "props" rootObj of
              Just (Object propsObj) -> do
                forM_ step.expectPropsPresent $ \k ->
                  unless (KM.member (Key.fromText k) propsObj) $
                    expectationFailure (ctxLabel <> ": expected props key " <> show k <> " to be present")
                forM_ step.expectPropsAbsent $ \k ->
                  when (KM.member (Key.fromText k) propsObj) $
                    expectationFailure (ctxLabel <> ": expected props key " <> show k <> " to be absent")
              other ->
                expectationFailure (ctxLabel <> ": expected props JSON object, got " <> show other)
        other ->
          expectationFailure (ctxLabel <> ": expected top-level JSON object, got " <> show other)
      forM_ (Map.toList step.expectJsonPaths) $ \(pathTxt, expectedVal) -> do
        let actual = lookupJsonPath pathTxt decodedVal
        when (actual /= Just expectedVal) $
          expectationFailure
            ( ctxLabel
                <> ": JSON path "
                <> T.unpack pathTxt
                <> " expected "
                <> show (Just expectedVal)
                <> ", got "
                <> show actual
            )
      forM_ step.forbidJsonPaths $ \pathTxt ->
        case lookupJsonPath pathTxt decodedVal of
          Just foundVal ->
            expectationFailure
              ( ctxLabel
                  <> ": forbidden JSON path "
                  <> T.unpack pathTxt
                  <> " was present with value "
                  <> show foundVal
              )
          Nothing -> pure ()

resolveFixturesDir :: IO FilePath
resolveFixturesDir = do
  let localPath = "test" </> "Fixtures" </> "Conformance"
      repoPath = "packages" </> "haskavel-inertia" </> "test" </> "Fixtures" </> "Conformance"
  localExists <- doesDirectoryExist localPath
  if localExists
    then pure localPath
    else do
      repoExists <- doesDirectoryExist repoPath
      if repoExists
        then pure repoPath
        else
          fail
            ("Could not locate Inertia conformance fixtures directory at " <> localPath <> " or " <> repoPath)

loadAllFixtures :: IO [(FilePath, ConformanceFixture)]
loadAllFixtures = do
  dir <- resolveFixturesDir
  entries <-
    sort . filter (\f -> "ic-" `isPrefixOf` f && ".json" `isSuffixOf` f) <$> listDirectory dir
  when (length entries < 21) $
    fail
      ( "Expected at least 21 Inertia conformance fixtures in "
          <> dir
          <> ", found "
          <> show (length entries)
      )
  mapM (loadOne dir) entries
  where
    loadOne :: FilePath -> FilePath -> IO (FilePath, ConformanceFixture)
    loadOne dir fname = do
      raw <- LBS.readFile (dir </> fname)
      case eitherDecode @ConformanceFixture raw of
        Left err -> fail ("Failed to decode conformance fixture " <> fname <> ": " <> err)
        Right fixture -> pure (fname, fixture)

spec :: Spec
spec = describe "Haskavel.InertiaConformanceSpec (IC-01..IC-21)" $ do
  loadedFixtures <- runIO loadAllFixtures

  it "discovers all 21 schemaVersion 1 conformance fixtures sequentially (IC-01..IC-21)" $ do
    length loadedFixtures `shouldBe` 21
    let expectedIds =
          [ T.pack ("IC-" <> (if n < 10 then "0" else "") <> show n)
          | n <- [1 :: Int .. 21]
          ]
    map (\(_, f) -> f.fixtureId) loadedFixtures `shouldBe` expectedIds
    all (\(_, f) -> f.schemaVersion == 1) loadedFixtures `shouldBe` True

  forM_ loadedFixtures $ \(fname, fixture) ->
    it (T.unpack fixture.fixtureId <> " (" <> fname <> "): " <> T.unpack fixture.title) $
      runFixture fixture

  it "IC-17/IC-19 thunk non-execution: deferred and excluded-once thunks never run when omitted" $ do
    counters <- newLazyCounters
    principalRef <- newIORef (Just authenticatedTestPrincipal)
    app <- mkConformanceAppWithCounters Development False principalRef counters
    let baseHdrs =
          [ (CI.mk "X-Inertia", "true")
          , (CI.mk "X-Inertia-Version", TE.encodeUtf8 conformanceAssetVersion)
          ]

    -- Initial load of /lazy-deferred executes zero deferred thunks
    _ <- sendRawWai app "GET" "/lazy-deferred" baseHdrs ""
    readIORef counters.metricsExecCount >>= (`shouldBe` 0)
    readIORef counters.recsExecCount >>= (`shouldBe` 0)

    -- Partial reload for metrics executes ONLY metrics thunk
    _ <-
      sendRawWai
        app
        "GET"
        "/lazy-deferred"
        ( baseHdrs
            <> [ (CI.mk "X-Inertia-Partial-Component", "Demo/Deferred")
               , (CI.mk "X-Inertia-Partial-Data", "metrics")
               ]
        )
        ""
    readIORef counters.metricsExecCount >>= (`shouldBe` 1)
    readIORef counters.recsExecCount >>= (`shouldBe` 0)

    -- Excluded once props via X-Inertia-Except-Once-Props execute zero times
    _ <-
      sendRawWai
        app
        "GET"
        "/lazy-once"
        (baseHdrs <> [(CI.mk "X-Inertia-Except-Once-Props", "plans,billingTier")])
        ""
    readIORef counters.plansExecCount >>= (`shouldBe` 0)
    readIORef counters.tierExecCount >>= (`shouldBe` 0)

    -- Initial visit without exclusion executes each once thunk once
    _ <- sendRawWai app "GET" "/lazy-once" baseHdrs ""
    readIORef counters.plansExecCount >>= (`shouldBe` 1)
    readIORef counters.tierExecCount >>= (`shouldBe` 1)
