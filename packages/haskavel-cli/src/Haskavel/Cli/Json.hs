module Haskavel.Cli.Json (
  schemaVersion,
  CliJsonError (..),
  encodeCanonicalValue,
  encodeCanonicalJson,
  writeCanonicalJson,
  writeCliJsonError,
) where

import Data.Aeson (Encoding, ToJSON (..), Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (toList)
import Data.Text (Text)
import System.IO (hFlush, stdout)

schemaVersion :: Int
schemaVersion = 1

data CliJsonError = CliJsonError
  { cliErrorCode :: !Text
  , cliErrorDetails :: !Value
  }
  deriving stock (Eq, Show)

instance ToJSON CliJsonError where
  toJSON err =
    Aeson.object
      [ "details" .= err.cliErrorDetails
      , "error" .= err.cliErrorCode
      , "schemaVersion" .= schemaVersion
      ]

encodeCanonicalValue :: Value -> Encoding
encodeCanonicalValue val =
  case val of
    Object obj ->
      Encoding.pairs (foldMap (\(k, v) -> Encoding.pair k (encodeCanonicalValue v)) (KM.toAscList obj))
    Array arr ->
      Encoding.list encodeCanonicalValue (toList arr)
    other ->
      toEncoding other

encodeCanonicalJson :: ToJSON a => a -> LazyByteString
encodeCanonicalJson =
  Encoding.encodingToLazyByteString . encodeCanonicalValue . toJSON

writeCanonicalJson :: ToJSON a => a -> IO ()
writeCanonicalJson val = do
  BL.hPutStr stdout (encodeCanonicalJson val <> "\n")
  hFlush stdout

writeCliJsonError :: Text -> Value -> IO ()
writeCliJsonError code details =
  writeCanonicalJson
    CliJsonError
      { cliErrorCode = code
      , cliErrorDetails = details
      }
