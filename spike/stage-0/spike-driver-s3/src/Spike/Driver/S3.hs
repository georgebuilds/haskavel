module Spike.Driver.S3
  ( S3BucketProbe (..)
  , driverLabel
  , mkBucketConnectionInfo
  ) where

import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Minio (ConnectInfo, isConnectInfoSecure, setRegion)

data S3BucketProbe = S3BucketProbe
  { bucketName :: Text
  , isSecure   :: Bool
  , connInfo   :: ConnectInfo
  }

driverLabel :: Text
driverLabel = "s3-driver-ready"

mkBucketConnectionInfo :: Text -> Text -> Text -> S3BucketProbe
mkBucketConnectionInfo endpointUrl regionName rawBucket =
  let baseConn :: ConnectInfo
      baseConn = fromString (T.unpack endpointUrl)
      configured = setRegion regionName baseConn
   in S3BucketProbe
        { bucketName = rawBucket
        , isSecure = isConnectInfoSecure configured
        , connInfo = configured
        }
