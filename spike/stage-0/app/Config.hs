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

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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
  { appEnv           :: Text
  , appBaseUrl       :: Text
  , httpPort         :: Int
  , databaseUrl      :: ByteString
  , sessionSecret    :: ByteString
  , assetVersion     :: Text
  , poolConfig       :: PoolConfig
  , onCompileError   :: CompileErrorMode
  , runtimeTemplates :: Bool
  }
  deriving stock (Eq, Show)

defaultAppConfig :: AppConfig
defaultAppConfig =
  AppConfig
    { appEnv = "development"
    , appBaseUrl = "http://127.0.0.1:3000"
    , httpPort = 3000
    , databaseUrl = "postgresql://postgres:postgres@127.0.0.1:5432/laravel_hs_spike?application_name=spike-app-dev"
    , sessionSecret = "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
    , assetVersion = "stage0-dev-v1"
    , poolConfig = PoolConfig { maxConnections = 4, idleSeconds = 5 }
    , onCompileError = PauseOnError
    , runtimeTemplates = False
    }

loadDotEnv :: IO (Map String String)
loadDotEnv = do
  res <- try @IOException (BS8.readFile ".env")
  case res of
    Left _    -> pure Map.empty
    Right raw -> pure (parseDotEnv (TE.decodeUtf8Lenient raw))

parseDotEnv :: Text -> Map String String
parseDotEnv =
  Map.fromList . foldr parseLine [] . T.lines
  where
    parseLine rawLine acc =
      let stripped = T.strip rawLine
       in if T.null stripped || T.isPrefixOf "#" stripped
            then acc
            else case T.breakOn "=" stripped of
              (kRaw, vWithEq)
                | not (T.null vWithEq) ->
                    let k = T.unpack (T.strip kRaw)
                        v = T.unpack (stripQuotes (T.strip (T.drop 1 vWithEq)))
                     in if null k then acc else (k, v) : acc
              _ -> acc

    stripQuotes t
      | T.length t >= 2 && T.head t == '"' && T.last t == '"'   = T.init (T.tail t)
      | T.length t >= 2 && T.head t == '\'' && T.last t == '\'' = T.init (T.tail t)
      | otherwise                                               = t

loadConfigFromEnv :: IO AppConfig
loadConfigFromEnv = do
  dotEnv <- loadDotEnv
  let getKey k = do
        mEnv <- lookupEnv k
        pure (mEnv <|> Map.lookup k dotEnv)
  mEnv    <- getKey "APP_ENV"
  mUrl1   <- getKey "APP_BASE_URL"
  mUrl2   <- getKey "APP_URL"
  mPort   <- getKey "PORT"
  mDbUrl  <- getKey "DATABASE_URL"
  mSecret <- getKey "SESSION_SECRET"
  mAsset  <- getKey "ASSET_VERSION"
  mPoolN1 <- getKey "DB_POOL_MAX_CONNECTIONS"
  mPoolN2 <- getKey "DB_POOL_MAX"
  mIdle   <- getKey "DB_POOL_IDLE_SECONDS"
  mErr    <- getKey "DEV_ON_COMPILE_ERROR"
  mRtTpl  <- getKey "DEV_RUNTIME_TEMPLATES"
  let base = defaultAppConfig
      mPoolN = mPoolN1 <|> mPoolN2
      parseErrMode (Just "serve-stale") = ServeStaleOnError
      parseErrMode _                    = PauseOnError
      parseBool (Just "1")    = True
      parseBool (Just "true") = True
      parseBool (Just "yes")  = True
      parseBool _             = False
  pure
    AppConfig
      { appEnv = maybe base.appEnv T.pack mEnv
      , appBaseUrl = maybe base.appBaseUrl T.pack (mUrl1 <|> mUrl2)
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
      , runtimeTemplates = parseBool mRtTpl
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
          , TE.encodeUtf8 cfg.appBaseUrl
          , BS8.pack (show cfg.httpPort)
          , cfg.databaseUrl
          , cfg.sessionSecret
          , TE.encodeUtf8 cfg.assetVersion
          , BS8.pack (show cfg.poolConfig.maxConnections)
          , BS8.pack (show cfg.poolConfig.idleSeconds)
          , TE.encodeUtf8 s3DriverStatus
          ]
   in convertToBase Base16 (hashWith SHA256 raw)
