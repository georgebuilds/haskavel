module Haskavel.Driver.S3 (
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
import Haskavel.Config (ConfigError, ConfigSource, lookupConfigText)
import Haskavel.Config.Secret (Secret, eqSecretText, exposeSecret, mkSecret)
import Haskavel.Core.Lifecycle (ResourceScope, registerCleanup)
import Haskavel.Extension (CliCommand (..), Extension (..), emptyExtension)
import Haskavel.Services (Storage (..), StorageError (..), unObjectKey)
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
  deriving stock (Show)

instance Eq S3Config where
  a == b =
    a.s3Endpoint == b.s3Endpoint
      && a.s3Region == b.s3Region
      && a.s3Bucket == b.s3Bucket
      && eqSecretText a.s3AccessKey b.s3AccessKey
      && eqSecretText a.s3SecretKey b.s3SecretKey

s3DriverVersion :: Text
s3DriverVersion = "haskavel-driver-s3/0.1.0.0"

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
  registerCleanup scope "driver-s3.storage" (conn `seq` pure ())
  pure
    Storage
      { storagePut = \key _bytes ->
          pure (Left (StorageBackendError ("S3 put wired for " <> cfg.s3Bucket <> "/" <> unObjectKey key)))
      , storagePutStream = \key _maxBytes _nextChunk ->
          pure
            ( Left
                ( StorageBackendError
                    ("S3 streaming put is not yet implemented for " <> cfg.s3Bucket <> "/" <> unObjectKey key)
                )
            )
      , storageGet = \key -> pure (Left (ObjectNotFound key))
      , storageGetStream = \key _consume ->
          pure
            ( Left
                ( StorageBackendError
                    ("S3 streaming get is not yet implemented for " <> cfg.s3Bucket <> "/" <> unObjectKey key)
                )
            )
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
        registerCleanup scope "driver-s3.extension" (conn `seq` pure ())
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
