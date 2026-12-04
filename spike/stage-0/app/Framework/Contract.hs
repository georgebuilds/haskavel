module Framework.Contract
  ( Patch (..)
  , ViaContract (..)
  , TsType (..)
  , FieldSpec (..)
  , ContractDef (..)
  , HasContract (..)
  , encodeContract
  , decodeContract
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.ByteString.Lazy (LazyByteString)
import Data.Proxy (Proxy)
import Data.Scientific (Scientific)
import Data.Text (Text)

-- | Three-state partial update semantics leveraging aeson >= 2.2 omittedField / omitField.
data Patch a
  = Keep
  | Clear
  | Set a
  deriving stock (Eq, Show, Functor)

instance FromJSON a => FromJSON (Patch a) where
  parseJSON Null = pure Clear
  parseJSON v    = Set <$> parseJSON v
  omittedField   = Just Keep

instance ToJSON a => ToJSON (Patch a) where
  toJSON Keep    = Null
  toJSON Clear   = Null
  toJSON (Set x) = toJSON x
  omitField Keep = True
  omitField _    = False

data TsType
  = TsString
  | TsNumber
  | TsBoolean
  | TsNullable TsType
  | TsOptional TsType
  | TsArray TsType
  | TsNamed Text
  | TsLiteral Text
  | TsUnion [TsType]
  deriving stock (Eq, Show)

data FieldSpec = FieldSpec
  { fieldName :: Text
  , fieldType :: TsType
  , optional  :: Bool
  }
  deriving stock (Eq, Show)

data ContractDef = ContractDef
  { contractName   :: Text
  , contractFields :: [FieldSpec]
  , manualOverride :: Bool
  }
  deriving stock (Eq, Show)

class HasContract a where
  contractDef :: Proxy a -> ContractDef
  contractToValue :: a -> Value
  contractParseValue :: Value -> Parser a

newtype ViaContract a = ViaContract { unViaContract :: a }

instance HasContract a => ToJSON (ViaContract a) where
  toJSON (ViaContract x) = contractToValue x

instance HasContract a => FromJSON (ViaContract a) where
  parseJSON v = ViaContract <$> contractParseValue v

encodeContract :: HasContract a => a -> LazyByteString
encodeContract = Aeson.encode . ViaContract

decodeContract :: HasContract a => LazyByteString -> Either String a
decodeContract raw = (\(ViaContract x) -> x) <$> Aeson.eitherDecode raw

_scientificWitness :: Scientific -> Scientific
_scientificWitness = id
