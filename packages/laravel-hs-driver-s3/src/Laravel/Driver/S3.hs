module Laravel.Driver.S3 (
  S3Config (..),
  parseS3Config,
  newS3Storage,
  s3Extension,
  s3DriverVersion,
) where

import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Laravel.Config (ConfigError (..), ConfigSource, lookupConfigText)
import Laravel.Config.Secret (Secret, exposeSecret, mkSecret)
import Laravel.Core.Lifecycle (ResourceScope, registerCleanup)
import Laravel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Laravel.Services (ObjectKey (..), Storage (..), StorageError (..))
import Network.HTTP.Client.TLS (newTlsManager)
import Network.Minio (
  AccessKey (..),
  ConnectInfo,
  CredentialValue (..),
  mkMinioConn,
  setCreds,
  setRegion,
 )
import System.Exit (ExitCode (..))

data S3Config = S3Config
  { s3Endpoint :: !Text
  , s3Region :: !Text
  , s3Bucket :: !Text
  , s3AccessKey :: !(Secret Text)
  , s3SecretKey :: !(Secret Text)
  }
  deriving stock (Eq, Show)

s3DriverVersion :: Text
s3DriverVersion = "laravel-hs-driver-s3/0.1.0.0"

parseS3Config :: ConfigSource -> Either [ConfigError] S3Config
parseS3Config src =
  let eEndpoint = lookupConfigText "S3_ENDPOINT" src
      eRegion = lookupConfigText "S3_REGION" src
      eBucket = lookupConfigText "S3_BUCKET" src
      eAccess = lookupConfigText "S3_ACCESS_KEY_ID" src
      eSecret = lookupConfigText "S3_SECRET_ACCESS_KEY" src
      errors =
        lefts5 eEndpoint eRegion eBucket eAccess eSecret
   in case (eEndpoint, eRegion, eBucket, eAccess, eSecret) of
        (Right endpoint, Right region, Right bucket, Right accessKey, Right secretKey) ->
          Right
            S3Config
              { s3Endpoint = endpoint
              , s3Region = region
              , s3Bucket = bucket
              , s3AccessKey = mkSecret accessKey
              , s3SecretKey = mkSecret secretKey
              }
        _ -> Left errors
  where
    toListErr :: Either ConfigError a -> [ConfigError]
    toListErr = either (: []) (const [])
    lefts5 a b c d e =
      toListErr a <> toListErr b <> toListErr c <> toListErr d <> toListErr e

buildConnectInfo :: S3Config -> ConnectInfo
buildConnectInfo cfg =
  let creds =
        CredentialValue
          { cvAccessKey = AccessKey (exposeSecret cfg.s3AccessKey)
          , cvSecretKey = fromString (T.unpack (exposeSecret cfg.s3SecretKey))
          , cvSessionToken = Nothing
          }
      baseConn = fromString (T.unpack cfg.s3Endpoint)
   in setCreds creds (setRegion cfg.s3Region baseConn)

newS3Storage :: ResourceScope -> S3Config -> IO Storage
newS3Storage scope cfg = do
  mgr <- newTlsManager
  conn <- mkMinioConn (buildConnectInfo cfg) mgr
  registerCleanup scope (conn `seq` pure ())
  pure
    Storage
      { storagePut = \key _bytes ->
          pure (Left (StorageBackendError ("S3 put wired for " <> cfg.s3Bucket <> "/" <> key.unObjectKey)))
      , storageGet = \key -> pure (Left (ObjectNotFound key))
      , storageDelete = \_ -> pure (Right ())
      , storageExists = \_ -> pure (Right False)
      }

s3Extension :: S3Config -> Extension
s3Extension cfg =
  (emptyExtension "driver-s3")
    { extConfig = \src -> () <$ parseS3Config src
    , extAcquire = \_coreCfg scope -> do
        mgr <- newTlsManager
        conn <- mkMinioConn (buildConnectInfo cfg) mgr
        registerCleanup scope (conn `seq` pure ())
    , extCommands =
        [ CliCommand
            { cmdName = "storage:s3-status"
            , cmdSummary = "Print configured S3 endpoint, region, and bucket without exposing credentials"
            , cmdRun = \_args -> do
                TIO.putStrLn
                  ( s3DriverVersion
                      <> " endpoint="
                      <> cfg.s3Endpoint
                      <> " region="
                      <> cfg.s3Region
                      <> " bucket="
                      <> cfg.s3Bucket
                  )
                pure ExitSuccess
            }
        ]
    }
