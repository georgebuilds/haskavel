module Application
  ( module Application.Monad
  , computeSchemaFingerprint
  , acquireAppResources
  , releaseAppResources
  , withAppResources
  , withDevApp
  , runTinker
  , mkApplication
  , mkTestApplication
  , devReload
  , devShutdown
  ) where

import Application.Monad
import BootStore
  ( InnerShell (..)
  , ReloadMode (..)
  , ReloadStatus (..)
  , clearInnerShell
  , lookupInnerShell
  )
import Config
  ( AppConfig (..)
  , PoolConfig (..)
  , computeConfigFingerprint
  , defaultAppConfig
  , loadConfigFromEnv
  , s3DriverStatus
  )
import Control.Concurrent.STM (atomically, writeTVar)
import Control.Exception (bracket)
import Control.Monad.Logger (runNoLoggingT)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.Pool (destroyAllResources)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (getCurrentTime)
import Database.Persist.Postgresql (createPostgresqlPool)
import Domain.Posts (PostId (..), UserId (..))
import Framework.Contract (encodeContract)
import Framework.Web.Inertia (BrowserAction (..), Page (..), renderInertiaDocument)
import Framework.Web.Session
  ( SessionId (..)
  , newInMemorySessionStore
  , newSessionHandle
  )
import Http.Controllers.Posts qualified as PostsController
import Http.Requests.StorePost (UpdatePostInput)
import Models.Accounts (AccountRecordId)
import Models.Publishing (PostRecordId)
import Network.HTTP.Types
  ( hContentType
  , hLocation
  , methodGet
  , methodPatch
  , methodPut
  , status200
  , status303
  , status404
  , status405
  , status409
  , status422
  )
import Network.Wai qualified as Wai
import Policies.Post (Principal (..), Role (..))
import Routes.Api (apiRouteInventory)
import Routes.Web (webRouteInventory)
import System.Log.FastLogger (defaultBufSize)
import Text.Read (readMaybe)

computeSchemaFingerprint :: ByteString
computeSchemaFingerprint =
  let witness =
        TE.encodeUtf8 . T.pack $
          show
            ( length webRouteInventory
            , length apiRouteInventory
            , defaultBufSize
            , Nothing :: Maybe AccountRecordId
            , Nothing :: Maybe PostRecordId
            )
   in convertToBase Base16 (hashWith SHA256 witness)

acquireAppResources :: AppConfig -> IO AppResources
acquireAppResources cfg = do
  pool <- runNoLoggingT (createPostgresqlPool cfg.databaseUrl cfg.poolConfig.maxConnections)
  sessions <- newInMemorySessionStore
  pure
    AppResources
      { config = cfg
      , configFingerprint = computeConfigFingerprint cfg
      , schemaFingerprint = computeSchemaFingerprint
      , dbPool = pool
      , sessionStore = sessions
      , assetVersion = cfg.assetVersion
      }

releaseAppResources :: AppResources -> IO ()
releaseAppResources resources = destroyAllResources resources.dbPool

withAppResources :: AppConfig -> (AppResources -> IO a) -> IO a
withAppResources cfg = bracket (acquireAppResources cfg) releaseAppResources

mkLiveAppEnv :: AppResources -> IO AppEnv
mkLiveAppEnv resources = do
  posts <- newSeededPostStore
  pure
    AppEnv
      { config = resources.config
      , dbPool = Just resources.dbPool
      , sessionStore = resources.sessionStore
      , postStore = posts
      , assetVersion = resources.assetVersion
      , nowUtc = getCurrentTime
      }

withDevApp :: (AppEnv -> IO a) -> IO a
withDevApp action = do
  cfg <- loadConfigFromEnv
  let pc = cfg.poolConfig
      devCfg = cfg { poolConfig = pc { maxConnections = 2, idleSeconds = 5 } }
  withAppResources devCfg $ \resources -> do
    env <- mkLiveAppEnv resources
    action env

runTinker :: AppM a -> IO a
runTinker appAction = withDevApp (`runAppM` appAction)

mkApplication :: AppResources -> IO Wai.Application
mkApplication resources = do
  env <- mkLiveAppEnv resources
  pure (buildWaiApp env)

mkTestApplication :: IO Wai.Application
mkTestApplication = do
  let cfg = defaultAppConfig
  sessions <- newInMemorySessionStore
  posts <- newSeededPostStore
  let env =
        AppEnv
          { config = cfg
          , dbPool = Nothing
          , sessionStore = sessions
          , postStore = posts
          , assetVersion = cfg.assetVersion
          , nowUtc = getCurrentTime
          }
  pure (buildWaiApp env)

buildWaiApp :: AppEnv -> Wai.Application
buildWaiApp env req respond = do
  sessionHandle <- newSessionHandle env.sessionStore env.config.sessionSecret (SessionId "test-session") "csrf-token-stage0"
  let path = Wai.pathInfo req
      method = Wai.requestMethod req
      hdrs = Wai.requestHeaders req
      isInertia = lookup "X-Inertia" hdrs == Just "true"
      mInertiaVer = TE.decodeUtf8 <$> lookup "X-Inertia-Version" hdrs
      rawUrl = TE.decodeUtf8 (Wai.rawPathInfo req <> Wai.rawQueryString req)
      editorPrincipal = Principal { userId = UserId 1, role = EditorRole }
  case (method, path) of
    (m, ["healthz"]) | m == methodGet ->
      respond $
        Wai.responseLBS
          status200
          [(hContentType, "application/json; charset=utf-8")]
          ( encode $
              object
                [ "status" .= PostsController.controllerHealthMarker
                , "s3Driver" .= s3DriverStatus
                ]
          )
    (m, ["posts"]) | m == methodGet ->
      if isInertia && maybe False (/= env.assetVersion) mInertiaVer
        then respond $ Wai.responseLBS status409 [("X-Inertia-Location", TE.encodeUtf8 rawUrl)] ""
        else do
          Page props <- runWebM env sessionHandle PostsController.index
          respondInertiaOrHtml isInertia "Posts/Index" rawUrl env.assetVersion props respond
    (m, ["posts", pidTxt, "edit"]) | m == methodGet ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid ->
          if isInertia && maybe False (/= env.assetVersion) mInertiaVer
            then respond $ Wai.responseLBS status409 [("X-Inertia-Location", TE.encodeUtf8 rawUrl)] ""
            else do
              mPage <- runWebM env sessionHandle (PostsController.edit pid)
              case mPage of
                Nothing -> respondNotFound respond
                Just (Page props) ->
                  respondInertiaOrHtml isInertia "Posts/Edit" rawUrl env.assetVersion props respond
    (m, ["posts", pidTxt]) | m == methodPut ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          body <- Wai.strictRequestBody req
          case eitherDecode @UpdatePostInput body of
            Left err ->
              respond $
                Wai.responseLBS
                  status422
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["error" .= T.pack err]))
            Right input -> do
              mAct <- runWebM env sessionHandle (PostsController.update editorPrincipal pid input)
              case mAct of
                Nothing -> respondNotFound respond
                Just (RedirectSeeOther loc) ->
                  respond $ Wai.responseLBS status303 [(hLocation, TE.encodeUtf8 loc)] ""
    (m, ["api", "posts", pidTxt]) | m == methodGet ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          mDto <- runAppM env (PostsController.apiShow pid)
          case mDto of
            Nothing -> respondNotFound respond
            Just dto ->
              respond $
                Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8")]
                  (encodeContract dto)
    (m, ["api", "posts", pidTxt]) | m == methodPatch ->
      case parsePostId pidTxt of
        Nothing -> respondNotFound respond
        Just pid -> do
          body <- Wai.strictRequestBody req
          case eitherDecode @UpdatePostInput body of
            Left err ->
              respond $
                Wai.responseLBS
                  status422
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["error" .= T.pack err]))
            Right input -> do
              res <- runAppM env (PostsController.apiPatch pid input)
              case res of
                Left msg ->
                  respond $
                    Wai.responseLBS
                      status422
                      [(hContentType, "application/json; charset=utf-8")]
                      (encode (object ["error" .= msg]))
                Right Nothing -> respondNotFound respond
                Right (Just dto) ->
                  respond $
                    Wai.responseLBS
                      status200
                      [(hContentType, "application/json; charset=utf-8")]
                      (encodeContract dto)
    (_, ["posts"]) -> respondMethodNotAllowed respond
    _ -> respondNotFound respond
  where
    parsePostId :: Text -> Maybe PostId
    parsePostId raw = PostId <$> readMaybe (T.unpack raw)

    respondNotFound cb =
      cb $ Wai.responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found"

    respondMethodNotAllowed cb =
      cb $ Wai.responseLBS status405 [(hContentType, "text/plain; charset=utf-8")] "Method Not Allowed"

    respondInertiaOrHtml isInertia compName rawUrl assetVer props cb =
      if isInertia
        then
          cb $
            Wai.responseLBS
              status200
              [ (hContentType, "application/json; charset=utf-8")
              , ("X-Inertia", "true")
              , ("Vary", "X-Inertia")
              ]
              ( encode $
                  object
                    [ "component" .= compName
                    , "props" .= props
                    , "url" .= rawUrl
                    , "version" .= assetVer
                    , "clearHistory" .= False
                    , "encryptHistory" .= False
                    ]
              )
        else
          cb $
            Wai.responseLBS
              status200
              [ (hContentType, "text/html; charset=utf-8")
              , ("Vary", "X-Inertia")
              ]
              (renderInertiaDocument compName rawUrl assetVer props)

devReload :: IO ReloadStatus
devReload = do
  mShell <- lookupInnerShell
  case mShell of
    Nothing -> pure (ServingCurrent 1 InitialBoot)
    Just shell -> do
      let nextStatus = ServingCurrent 2 CompatibleSwap
      atomically (writeTVar shell.statusVar nextStatus)
      pure nextStatus

devShutdown :: IO ()
devShutdown = do
  mShell <- lookupInnerShell
  case mShell of
    Nothing -> pure ()
    Just shell -> do
      atomically (writeTVar shell.statusVar ShuttingDown)
      shell.shutdownHook
      clearInnerShell
