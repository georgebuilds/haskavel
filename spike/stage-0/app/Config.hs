{-# LANGUAGE CPP #-}

module Config
  ( CompileErrorMode (..)
  , PoolConfig (..)
  , AppConfig (..)
  , defaultAppConfig
  , loadConfigFromEnv
  , s3DriverEnabled
  , s3DriverStatus
  , computeConfigFingerprint
  ) where

import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Environment (lookupEnv)
import Text.Read (readMaybe)
#ifdef WITH_S3_DRIVER
import Spike.Driver.S3 qualified as S3Driver
#endif

data CompileErrorMode
  = PauseOnError
  | ServeStaleOnError
  deriving stock (Eq, Show)

data PoolConfig = PoolConfig
  { maxConnections :: Int
  , idleSeconds    :: Int
  }
  deriving stock (Eq, Show)

data AppConfig = AppConfig
  { appEnv         :: Text
  , httpPort       :: Int
  , databaseUrl    :: ByteString
  , sessionSecret  :: ByteString
  , assetVersion   :: Text
  , poolConfig     :: PoolConfig
  , onCompileError :: CompileErrorMode
  }
  deriving stock (Eq, Show)

defaultAppConfig :: AppConfig
defaultAppConfig =
  AppConfig
    { appEnv = "development"
    , httpPort = 3000
    , databaseUrl = "postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike?application_name=spike-app-dev"
    , sessionSecret = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    , assetVersion = "stage0-dev-v1"
    , poolConfig = PoolConfig { maxConnections = 4, idleSeconds = 5 }
    , onCompileError = PauseOnError
    }

loadConfigFromEnv :: IO AppConfig
loadConfigFromEnv = do
  mEnv    <- lookupEnv "APP_ENV"
  mPort   <- lookupEnv "PORT"
  mDbUrl  <- lookupEnv "DATABASE_URL"
  mSecret <- lookupEnv "SESSION_SECRET"
  mAsset  <- lookupEnv "ASSET_VERSION"
  mPoolN  <- lookupEnv "DB_POOL_MAX_CONNECTIONS"
  mIdle   <- lookupEnv "DB_POOL_IDLE_SECONDS"
  mErr    <- lookupEnv "DEV_ON_COMPILE_ERROR"
  let base = defaultAppConfig
      parseErrMode (Just "serve-stale") = ServeStaleOnError
      parseErrMode _                    = PauseOnError
  pure
    AppConfig
      { appEnv = maybe base.appEnv T.pack mEnv
      , httpPort = fromMaybe base.httpPort (mPort >>= readMaybe)
      , databaseUrl = maybe base.databaseUrl BS8.pack mDbUrl
      , sessionSecret = maybe base.sessionSecret BS8.pack mSecret
      , assetVersion = maybe base.assetVersion T.pack mAsset
      , poolConfig =
          PoolConfig
            { maxConnections = fromMaybe base.poolConfig.maxConnections (mPoolN >>= readMaybe)
            , idleSeconds = fromMaybe base.poolConfig.idleSeconds (mIdle >>= readMaybe)
            }
      , onCompileError = parseErrMode mErr
      }

s3DriverEnabled :: Bool
#ifdef WITH_S3_DRIVER
s3DriverEnabled = True
#else
s3DriverEnabled = False
#endif

s3DriverStatus :: Text
#ifdef WITH_S3_DRIVER
s3DriverStatus = S3Driver.driverLabel
#else
s3DriverStatus = "s3-driver-disabled"
#endif

computeConfigFingerprint :: AppConfig -> ByteString
computeConfigFingerprint cfg =
  let raw =
        BS8.intercalate
          "|"
          [ TE.encodeUtf8 cfg.appEnv
          , BS8.pack (show cfg.httpPort)
          , cfg.databaseUrl
          , cfg.sessionSecret
          , TE.encodeUtf8 cfg.assetVersion
          , BS8.pack (show cfg.poolConfig.maxConnections)
          , BS8.pack (show cfg.poolConfig.idleSeconds)
          , TE.encodeUtf8 s3DriverStatus
          ]
   in convertToBase Base16 (hashWith SHA256 raw)
