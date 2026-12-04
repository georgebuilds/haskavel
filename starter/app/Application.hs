{-# LANGUAGE CPP #-}

module Application (
  withS3DriverEnabled,
  starterExtensionList,
  starterRegistry,
  starterExtensions,
  acquireStarterAppEnv,
  mkStarterWaiApp,
) where

import Config (StarterConfig (..))
import Data.Aeson (encode, object, (.=))
import Data.Text (Text)
import Laravel.Config (CoreConfig (..), ServerConfig (..), renderRedactedSummary)
import Laravel.Core.App (
  AppEnv (..),
  AppResources (..),
  acquireCoreResources,
  acquireExtensions,
 )
import Laravel.Core.Lifecycle (
  ResourceScope,
  withMaxRequestBody,
  withRequestTimeout,
 )
import Laravel.Extension (
  Extension,
  ExtensionError,
  ExtensionRegistry,
  composeExtensions,
 )
import Laravel.Services (localDiskStorage, logCaptureMailer, logInfo, systemClock)
import Network.HTTP.Types (hContentType, methodGet, status200, status404)
import Network.Wai qualified as Wai

#ifdef WITH_S3_DRIVER
import Laravel.Config.Secret (mkSecret)
import Laravel.Driver.S3 (S3Config (..), s3Extension)
#endif

withS3DriverEnabled :: Bool
#ifdef WITH_S3_DRIVER
withS3DriverEnabled = True
#else
withS3DriverEnabled = False
#endif

starterExtensionList :: [Extension]
#ifdef WITH_S3_DRIVER
starterExtensionList =
  [ s3Extension
      S3Config
        { s3Endpoint = "http://127.0.0.1:9000"
        , s3Region = "us-east-1"
        , s3Bucket = "laravel-hs-dev"
        , s3AccessKey = mkSecret "minioadmin"
        , s3SecretKey = mkSecret "minioadmin"
        }
  ]
#else
starterExtensionList = []
#endif

starterRegistry :: Either [ExtensionError] ExtensionRegistry
starterRegistry = composeExtensions starterExtensionList

starterExtensions :: ExtensionRegistry
starterExtensions =
  case starterRegistry of
    Left errs -> error ("Invalid starter extension configuration: " <> show errs)
    Right reg -> reg

acquireStarterAppEnv :: ResourceScope -> StarterConfig -> IO AppEnv
acquireStarterAppEnv scope cfg = do
  resources <- acquireCoreResources scope cfg.core
  acquireExtensions starterExtensions cfg.core scope
  storage <- localDiskStorage "storage/app"
  let mailer = logCaptureMailer resources.logger
      env =
        AppEnv
          { config = resources.coreConfig
          , dbPool = resources.dbPool
          , clock = systemClock
          , logger = resources.logger
          , mailer = mailer
          , storage = storage
          , sessionStore = resources.sessionStore
          , shutdown = resources.shutdown
          , assetVersion = resources.assetVersion
          }
  logInfo env.logger Nothing (renderRedactedSummary cfg.core)
  pure env

-- Square 1.3 replaces the placeholder router below with Servant NamedRoutes + Inertia.
mkStarterWaiApp :: AppEnv -> Wai.Application
mkStarterWaiApp env =
  withMaxRequestBody env.config.server.maxRequestBodyBytes
    . withRequestTimeout env.config.server.requestTimeout env.logger
    $ \req respond ->
      case (Wai.requestMethod req, Wai.pathInfo req) of
        (m, ["healthz"])
          | m == methodGet ->
              respond $
                Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["status" .= ("ok" :: Text), "app" .= env.config.appName]))
        (m, ["api", "health"])
          | m == methodGet ->
              respond $
                Wai.responseLBS
                  status200
                  [(hContentType, "application/json; charset=utf-8")]
                  (encode (object ["status" .= ("ok" :: Text)]))
        _ ->
          respond $
            Wai.responseLBS
              status404
              [(hContentType, "application/json; charset=utf-8")]
              (encode (object ["error" .= ("Not found" :: Text)]))
