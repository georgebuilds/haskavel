{-# LANGUAGE CPP #-}

module Application (
  starterExtensions,
  starterRegistry,
  starterApp,
  withS3DriverEnabled,
) where

import Config (StarterConfig (..), defaultStarterConfig)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Laravel.Extension (
  Extension,
  ExtensionError,
  ExtensionRegistry,
  composeExtensions,
 )
import Network.HTTP.Types (hContentType, status200, status404)
import Network.Wai (Application, pathInfo, responseLBS)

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

starterExtensions :: [Extension]
#ifdef WITH_S3_DRIVER
starterExtensions =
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
starterExtensions = []
#endif

starterRegistry :: Either [ExtensionError] ExtensionRegistry
starterRegistry = composeExtensions starterExtensions

starterApp :: IO Application
starterApp =
  case starterRegistry of
    Left errs ->
      fail ("Invalid starter extension configuration: " <> show errs)
    Right _reg -> do
      let cfg = defaultStarterConfig
      pure $ \req respond ->
        case pathInfo req of
          [] ->
            respond $
              responseLBS
                status200
                [(hContentType, "text/plain; charset=utf-8")]
                (TLE.encodeUtf8 (TL.fromStrict cfg.appName))
          ["api", "health"] ->
            respond $
              responseLBS
                status200
                [(hContentType, "application/json; charset=utf-8")]
                "{\"status\":\"ok\"}"
          _ ->
            respond $
              responseLBS
                status404
                [(hContentType, "text/plain; charset=utf-8")]
                "Not Found"
