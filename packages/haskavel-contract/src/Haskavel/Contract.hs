{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Haskavel.Contract (
  Patch (..),
  Deferred (..),
  Once (..),
  Merge (..),
  TsType (..),
  FieldSpec (..),
  VariantTs (..),
  TsDecl (..),
  ManualContractMeta (..),
  SomeManualContract (..),
  ValueContract (..),
  ObjectContract,
  VariantSpec,
  HasContract (..),
  ViaContract (..),
  RequireHasContract,
  AssertPageMatch,
  objectContract,
  reqField,
  nullableField,
  optField,
  patchField,
  deferredField,
  onceField,
  mergeField,
  taggedSumContract,
  variant,
  emptyVariant,
  idContract,
  textContract,
  boolContract,
  safeIntContract,
  int64DecimalContract,
  integerDecimalContract,
  isoDateContract,
  rfc3339UtcContract,
  listContract,
  mapTextContract,
  manualOverrideContract,
  encodeContract,
  decodeContract,
  contractToValue,
  contractParseValue,
  contractNameOf,
  contractDeclsOf,
  encodePrettySortedJson,
  escapeJsonForScriptTag,
) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), withObject, withScientific, withText)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (JSONPathElement (..), Parser, listParser, modifyFailure, (<?>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Kind (Constraint)
import Data.List (intersperse)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime, parseTimeM)
import Data.Word (Word8)
import GHC.TypeLits (ErrorMessage (..), Symbol, TypeError)
import Text.Read (readMaybe)

{- | Three-state partial update field:
  * absent JSON key  \<-\> Keep  (TypeScript property omitted)
  * explicit null    \<-\> Clear (TypeScript property set to null)
  * non-null value   \<-\> Set a (TypeScript property set to T)
-}
data Patch a
  = Keep
  | Clear
  | Set !a
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance FromJSON a => FromJSON (Patch a) where
  omittedField = Just Keep
  parseJSON Null = pure Clear
  parseJSON val = Set <$> parseJSON val

instance ToJSON a => ToJSON (Patch a) where
  omitField Keep = True
  omitField _ = False
  toJSON Keep = Null
  toJSON Clear = Null
  toJSON (Set x) = toJSON x

{- | Typed Inertia v3 deferred prop wrapper.
Omitted from initial JSON responses ('Deferred Nothing') and emitted as an
optional TypeScript field (@field?: T@) under @exactOptionalPropertyTypes@.
-}
newtype Deferred a = Deferred {unDeferred :: Maybe a}
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance FromJSON a => FromJSON (Deferred a) where
  omittedField = Just (Deferred Nothing)
  parseJSON v = Deferred . Just <$> parseJSON v

instance ToJSON a => ToJSON (Deferred a) where
  omitField (Deferred Nothing) = True
  omitField (Deferred (Just _)) = False
  toJSON (Deferred Nothing) = Null
  toJSON (Deferred (Just x)) = toJSON x

{- | Typed Inertia v3 once-prop wrapper.
May be omitted on subsequent visits when excluded via
@X-Inertia-Except-Once-Props@ and emitted as an optional TypeScript field
(@field?: T@).
-}
newtype Once a = Once {unOnce :: Maybe a}
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance FromJSON a => FromJSON (Once a) where
  omittedField = Just (Once Nothing)
  parseJSON v = Once . Just <$> parseJSON v

instance ToJSON a => ToJSON (Once a) where
  omitField (Once Nothing) = True
  omitField (Once (Just _)) = False
  toJSON (Once Nothing) = Null
  toJSON (Once (Just x)) = toJSON x

-- | Typed Inertia v3 merge/prepend/deep-merge prop wrapper (always present as @T@).
newtype Merge a = Merge {unMerge :: a}
  deriving stock (Eq, Show, Functor, Foldable, Traversable)

instance FromJSON a => FromJSON (Merge a) where
  parseJSON v = Merge <$> parseJSON v

instance ToJSON a => ToJSON (Merge a) where
  toJSON (Merge x) = toJSON x

data TsType
  = TsString
  | TsNumber
  | TsBoolean
  | TsNullable !TsType
  | TsArray !TsType
  | TsRecord !TsType
  | TsNamed !Text
  | TsLiteral !Text
  deriving stock (Eq, Ord, Show)

data FieldSpec = FieldSpec
  { fieldName :: !Text
  , fieldType :: !TsType
  , fieldOptional :: !Bool
  }
  deriving stock (Eq, Ord, Show)

data VariantTs = VariantTs
  { variantTag :: !Text
  , variantFields :: ![FieldSpec]
  }
  deriving stock (Eq, Ord, Show)

data TsDecl
  = TsBrandedId !Text
  | TsInterface !Text ![FieldSpec]
  | TsTaggedUnion !Text !Text ![VariantTs]
  | TsManualOverride !Text !Text !FilePath
  deriving stock (Eq, Ord, Show)

data ManualContractMeta a = ManualContractMeta
  { tsTypeName :: !Text
  , tsDefinition :: !Text
  , encodeManual :: a -> Value
  , decodeManual :: Value -> Parser a
  , fixtureRelPath :: !FilePath
  , goldenSamples :: ![a]
  }

{- | Existential wrapper allowing contract:generate and tests to round-trip every
registered manual override against its checked golden JSON fixture on disk.
-}
data SomeManualContract where
  SomeManualContract :: (Eq a, Show a) => ManualContractMeta a -> SomeManualContract

data ValueContract a = ValueContract
  { vcEncode :: a -> Value
  , vcDecode :: Value -> Parser a
  , vcTsType :: !TsType
  , vcDecls :: ![TsDecl]
  }

data ObjectContract r a = ObjectContract
  { ocEncode :: r -> [(Aeson.Key, Value)]
  , ocDecode :: Aeson.Object -> Parser a
  , ocFields :: ![FieldSpec]
  , ocDecls :: ![TsDecl]
  }

instance Functor (ObjectContract r) where
  fmap f oc = oc {ocDecode = fmap f . oc.ocDecode}

instance Applicative (ObjectContract r) where
  pure x = ObjectContract (const []) (const (pure x)) [] []
  f <*> x =
    ObjectContract
      { ocEncode = \r -> f.ocEncode r <> x.ocEncode r
      , ocDecode = \o -> f.ocDecode o <*> x.ocDecode o
      , ocFields = f.ocFields <> x.ocFields
      , ocDecls = f.ocDecls <> x.ocDecls
      }

class HasContract a where
  contract :: ValueContract a

instance
  {-# OVERLAPPABLE #-}
  TypeError
    ( 'Text "Cannot use `"
        ':<>: 'ShowType a
        ':<>: 'Text "` as a Haskavel contract."
        ':$$: 'Text "Define an `instance HasContract "
        ':<>: 'ShowType a
        ':<>: 'Text "` using `objectContract`"
        ':$$: 'Text "and derive `ToJSON`/`FromJSON` via `ViaContract "
        ':<>: 'ShowType a
        ':<>: 'Text "`."
    ) =>
  HasContract a
  where
  contract = error "unreachable: HasContract TypeError fallback"

-- | Constraint helper documenting contract role requirements at route boundaries.
type family RequireHasContract (roleName :: Symbol) a :: Constraint where
  RequireHasContract _ a = HasContract a

-- | Type-level guard asserting that two Inertia page component symbols match.
type family AssertPageMatch (expected :: Symbol) (actual :: Symbol) :: Constraint where
  AssertPageMatch s s = ()
  AssertPageMatch expected actual =
    TypeError
      ( 'Text "Inertia page component mismatch: expected `"
          ':<>: 'Text expected
          ':<>: 'Text "` but got `"
          ':<>: 'Text actual
          ':<>: 'Text "`."
      )

newtype ViaContract a = ViaContract {unViaContract :: a}
  deriving stock (Eq, Show)

instance HasContract a => ToJSON (ViaContract a) where
  toJSON (ViaContract x) = contract.vcEncode x

instance HasContract a => FromJSON (ViaContract a) where
  parseJSON v = ViaContract <$> contract.vcDecode v

objectContract :: Text -> ObjectContract a a -> ValueContract a
objectContract name oc =
  ValueContract
    { vcEncode = \x -> Object (KM.fromList (oc.ocEncode x))
    , vcDecode = withObject (T.unpack name) oc.ocDecode
    , vcTsType = TsNamed name
    , vcDecls = oc.ocDecls <> [TsInterface name oc.ocFields]
    }

reqField :: Text -> (r -> a) -> ValueContract a -> ObjectContract r a
reqField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r -> [(key, vc.vcEncode (getter r))]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> fail ("Missing required key: " <> T.unpack name) <?> Key key
              Just v -> vc.vcDecode v <?> Key key
        , ocFields = [FieldSpec name vc.vcTsType False]
        , ocDecls = vc.vcDecls
        }

nullableField :: Text -> (r -> Maybe a) -> ValueContract a -> ObjectContract r (Maybe a)
nullableField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r -> [(key, maybe Null vc.vcEncode (getter r))]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> fail ("Missing required nullable key: " <> T.unpack name) <?> Key key
              Just Null -> pure Nothing
              Just v -> (Just <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name (TsNullable vc.vcTsType) False]
        , ocDecls = vc.vcDecls
        }

optField :: Text -> (r -> Maybe a) -> ValueContract a -> ObjectContract r (Maybe a)
optField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r -> maybe [] (\v -> [(key, vc.vcEncode v)]) (getter r)
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> pure Nothing
              Just v -> (Just <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name vc.vcTsType True]
        , ocDecls = vc.vcDecls
        }

patchField :: Text -> (r -> Patch a) -> ValueContract a -> ObjectContract r (Patch a)
patchField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r ->
            case getter r of
              Keep -> []
              Clear -> [(key, Null)]
              Set v -> [(key, vc.vcEncode v)]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> pure Keep
              Just Null -> pure Clear
              Just v -> (Set <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name (TsNullable vc.vcTsType) True]
        , ocDecls = vc.vcDecls
        }

-- | Optional TypeScript contract field (@field?: T@) for Inertia v3 'Deferred' props.
deferredField :: Text -> (r -> Deferred a) -> ValueContract a -> ObjectContract r (Deferred a)
deferredField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r ->
            case getter r of
              Deferred Nothing -> []
              Deferred (Just v) -> [(key, vc.vcEncode v)]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> pure (Deferred Nothing)
              Just v -> (Deferred . Just <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name vc.vcTsType True]
        , ocDecls = vc.vcDecls
        }

-- | Optional TypeScript contract field (@field?: T@) for Inertia v3 'Once' props.
onceField :: Text -> (r -> Once a) -> ValueContract a -> ObjectContract r (Once a)
onceField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r ->
            case getter r of
              Once Nothing -> []
              Once (Just v) -> [(key, vc.vcEncode v)]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> pure (Once Nothing)
              Just v -> (Once . Just <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name vc.vcTsType True]
        , ocDecls = vc.vcDecls
        }

-- | Required TypeScript contract field (@field: T@) for Inertia v3 'Merge' props.
mergeField :: Text -> (r -> Merge a) -> ValueContract a -> ObjectContract r (Merge a)
mergeField name getter vc =
  let key = Key.fromText name
   in ObjectContract
        { ocEncode = \r -> [(key, vc.vcEncode (getter r).unMerge)]
        , ocDecode = \o ->
            case KM.lookup key o of
              Nothing -> fail ("Missing required merge key: " <> T.unpack name) <?> Key key
              Just v -> (Merge <$> vc.vcDecode v) <?> Key key
        , ocFields = [FieldSpec name vc.vcTsType False]
        , ocDecls = vc.vcDecls
        }

data VariantSpec a = VariantSpec
  { vsTag :: !Text
  , vsFields :: ![FieldSpec]
  , vsMatch :: a -> Maybe [(Aeson.Key, Value)]
  , vsParse :: Aeson.Object -> Parser a
  , vsDecls :: ![TsDecl]
  }

emptyVariant :: Text -> a -> (a -> Bool) -> VariantSpec a
emptyVariant tagVal ctor predMatch =
  VariantSpec
    { vsTag = tagVal
    , vsFields = []
    , vsMatch = \a -> if predMatch a then Just [] else Nothing
    , vsParse = const (pure ctor)
    , vsDecls = []
    }

variant :: Text -> (a -> Maybe b) -> (b -> a) -> ObjectContract b b -> VariantSpec a
variant tagVal matchFn wrapFn oc =
  VariantSpec
    { vsTag = tagVal
    , vsFields = oc.ocFields
    , vsMatch = fmap oc.ocEncode . matchFn
    , vsParse = fmap wrapFn . oc.ocDecode
    , vsDecls = oc.ocDecls
    }

taggedSumContract :: Text -> Text -> [VariantSpec a] -> ValueContract a
taggedSumContract name tagKeyName specs =
  let tagKey = Key.fromText tagKeyName
      encodeSum val = go specs
        where
          go [] = error ("taggedSumContract " <> T.unpack name <> ": non-exhaustive variant match")
          go (sp : rest) =
            case sp.vsMatch val of
              Just kvs -> Object (KM.fromList ((tagKey, String sp.vsTag) : kvs))
              Nothing -> go rest
      decodeSum = withObject (T.unpack name) $ \o -> do
        rawTag <- case KM.lookup tagKey o of
          Just (String t) -> pure t
          _ -> fail ("Missing string tag field: " <> T.unpack tagKeyName) <?> Key tagKey
        case filter (\sp -> sp.vsTag == rawTag) specs of
          sp : _ -> sp.vsParse o
          [] -> fail ("Unknown " <> T.unpack name <> " tag: " <> T.unpack rawTag) <?> Key tagKey
      variantTsList = [VariantTs sp.vsTag sp.vsFields | sp <- specs]
   in ValueContract
        { vcEncode = encodeSum
        , vcDecode = decodeSum
        , vcTsType = TsNamed name
        , vcDecls = concatMap (.vsDecls) specs <> [TsTaggedUnion name tagKeyName variantTsList]
        }

idContract :: Text -> (a -> Text) -> (Text -> Either Text a) -> ValueContract a
idContract name toTxt fromTxt =
  ValueContract
    { vcEncode = String . toTxt
    , vcDecode = withText (T.unpack name) $ \t ->
        case fromTxt t of
          Right a -> pure a
          Left err -> fail (T.unpack err)
    , vcTsType = TsNamed name
    , vcDecls = [TsBrandedId name]
    }

textContract :: ValueContract Text
textContract = ValueContract String (withText "Text" pure) TsString []

boolContract :: ValueContract Bool
boolContract = ValueContract Bool parseJSON TsBoolean []

jsMaxSafeInt :: Int64
jsMaxSafeInt = 9007199254740991

safeIntContract :: ValueContract Int
safeIntContract =
  ValueContract
    { vcEncode = \n ->
        let n64 = fromIntegral n :: Int64
         in if n64 < negate jsMaxSafeInt || n64 > jsMaxSafeInt
              then error ("safeIntContract overflow outside JS safe integer range: " <> show n)
              else toJSON n
    , vcDecode = withScientific "SafeInt" $ \sci ->
        case toBoundedInteger @Int64 sci of
          Just n64
            | n64 >= negate jsMaxSafeInt && n64 <= jsMaxSafeInt ->
                if n64 >= fromIntegral (minBound :: Int) && n64 <= fromIntegral (maxBound :: Int)
                  then pure (fromIntegral n64)
                  else fail "Integer outside platform Int range"
          _ ->
            fail
              "Integer outside JavaScript safe integer range [-9007199254740991, 9007199254740991]"
    , vcTsType = TsNumber
    , vcDecls = []
    }

int64DecimalContract :: ValueContract Int64
int64DecimalContract =
  ValueContract
    { vcEncode = String . T.pack . show
    , vcDecode = withText "Int64DecimalString" $ \t ->
        case readMaybe @Int64 (T.unpack t) of
          Just n | T.pack (show n) == t -> pure n
          _ -> fail ("Invalid decimal Int64 string: " <> T.unpack t)
    , vcTsType = TsNamed "DecimalIntString"
    , vcDecls = []
    }

integerDecimalContract :: ValueContract Integer
integerDecimalContract =
  ValueContract
    { vcEncode = String . T.pack . show
    , vcDecode = withText "IntegerDecimalString" $ \t ->
        case readMaybe @Integer (T.unpack t) of
          Just n | T.pack (show n) == t -> pure n
          _ -> fail ("Invalid decimal Integer string: " <> T.unpack t)
    , vcTsType = TsNamed "DecimalIntString"
    , vcDecls = []
    }

isoDateContract :: ValueContract Day
isoDateContract =
  ValueContract
    { vcEncode = String . T.pack . formatTime defaultTimeLocale "%Y-%m-%d"
    , vcDecode = withText "IsoDate" $ \t ->
        modifyFailure (\_ -> "Expected ISO calendar date YYYY-MM-DD, got: " <> T.unpack t) $
          parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack t)
    , vcTsType = TsNamed "IsoDate"
    , vcDecls = []
    }

rfc3339UtcContract :: ValueContract UTCTime
rfc3339UtcContract =
  ValueContract
    { vcEncode = String . T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ"
    , vcDecode = withText "Rfc3339Utc" $ \t ->
        let s = T.unpack t
         in modifyFailure (\_ -> "Expected RFC 3339 UTC timestamp, got: " <> s) $
              parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%QZ" s
                <|> parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Q%Ez" s
    , vcTsType = TsNamed "Rfc3339Utc"
    , vcDecls = []
    }

listContract :: ValueContract a -> ValueContract [a]
listContract vc =
  ValueContract
    { vcEncode = toJSON . map vc.vcEncode
    , vcDecode = listParser vc.vcDecode
    , vcTsType = TsArray vc.vcTsType
    , vcDecls = vc.vcDecls
    }

mapTextContract :: ValueContract (Map Text Text)
mapTextContract =
  ValueContract
    { vcEncode = \m -> Object (KM.fromList [(Key.fromText k, String v) | (k, v) <- Map.toList m])
    , vcDecode = withObject "Record<string, string>" $ \o ->
        Map.fromList
          <$> traverse (\(k, v) -> (Key.toText k,) <$> withText "Text" pure v) (KM.toList o)
    , vcTsType = TsRecord TsString
    , vcDecls = []
    }

manualOverrideContract :: ManualContractMeta a -> ValueContract a
manualOverrideContract meta =
  ValueContract
    { vcEncode = meta.encodeManual
    , vcDecode = meta.decodeManual
    , vcTsType = TsNamed meta.tsTypeName
    , vcDecls = [TsManualOverride meta.tsTypeName meta.tsDefinition meta.fixtureRelPath]
    }

contractNameOf :: forall a. HasContract a => Proxy a -> Text
contractNameOf _ =
  case (contract @a).vcTsType of
    TsNamed n -> n
    TsString -> "string"
    TsNumber -> "number"
    TsBoolean -> "boolean"
    _ -> "unknown"

contractDeclsOf :: forall a. HasContract a => Proxy a -> [TsDecl]
contractDeclsOf _ = (contract @a).vcDecls

encodeContract :: HasContract a => a -> LazyByteString
encodeContract = Aeson.encode . ViaContract

decodeContract :: HasContract a => LazyByteString -> Either String a
decodeContract raw = (\(ViaContract x) -> x) <$> Aeson.eitherDecode raw

contractToValue :: HasContract a => a -> Value
contractToValue = contract.vcEncode

contractParseValue :: HasContract a => Value -> Parser a
contractParseValue = contract.vcDecode

{- | Pure deterministic sorted-key pretty-JSON formatter directly over aeson
(2-space indent, lexicographically sorted object keys, LF line endings, trailing newline).
-}
encodePrettySortedJson :: ToJSON a => a -> LazyByteString
encodePrettySortedJson val =
  Builder.toLazyByteString (renderValue 0 (toJSON val) <> Builder.char7 '\n')
  where
    indentSpaces :: Int -> Builder
    indentSpaces n = Builder.string7 (replicate n ' ')

    renderValue :: Int -> Value -> Builder
    renderValue indent v =
      case v of
        Object km ->
          case KM.toAscList km of
            [] -> Builder.string7 "{}"
            pairs ->
              let innerIndent = indent + 2
                  renderEntry (k, ev) =
                    indentSpaces innerIndent
                      <> Builder.lazyByteString (Aeson.encode (Key.toText k))
                      <> Builder.string7 ": "
                      <> renderValue innerIndent ev
               in Builder.string7 "{\n"
                    <> mconcat (intersperse (Builder.string7 ",\n") (map renderEntry pairs))
                    <> Builder.char7 '\n'
                    <> indentSpaces indent
                    <> Builder.char7 '}'
        Array vec ->
          case toList vec of
            [] -> Builder.string7 "[]"
            items ->
              let innerIndent = indent + 2
                  renderItem item = indentSpaces innerIndent <> renderValue innerIndent item
               in Builder.string7 "[\n"
                    <> mconcat (intersperse (Builder.string7 ",\n") (map renderItem items))
                    <> Builder.char7 '\n'
                    <> indentSpaces indent
                    <> Builder.char7 ']'
        other ->
          Builder.lazyByteString (Aeson.encode other)

{- | Escapes @\<@, @\>@, @\&@, @U+2028@, and @U+2029@ inside JSON bytes embedded in
an HTML @\<script type="application/json"\>@ hydration element so HTML parsers
cannot break out of the script element and JSON round-trips verbatim.
-}
escapeJsonForScriptTag :: LazyByteString -> LazyByteString
escapeJsonForScriptTag = Builder.toLazyByteString . go . LBS.toStrict
  where
    isSpecial :: Word8 -> Bool
    isSpecial w = w == 0x3C || w == 0x3E || w == 0x26 || w == 0xE2

    go :: ByteString -> Builder
    go bs
      | BS.null bs = mempty
      | otherwise =
          let (safeChunk, rest) = BS.break isSpecial bs
              prefix = if BS.null safeChunk then mempty else Builder.byteString safeChunk
           in if BS.null rest
                then prefix
                else
                  prefix
                    <> case BS.index rest 0 of
                      0x3C -> Builder.byteString "\\u003c" <> go (BS.drop 1 rest)
                      0x3E -> Builder.byteString "\\u003e" <> go (BS.drop 1 rest)
                      0x26 -> Builder.byteString "\\u0026" <> go (BS.drop 1 rest)
                      0xE2
                        | BS.length rest >= 3 && BS.index rest 1 == 0x80 && BS.index rest 2 == 0xA8 ->
                            Builder.byteString "\\u2028" <> go (BS.drop 3 rest)
                        | BS.length rest >= 3 && BS.index rest 1 == 0x80 && BS.index rest 2 == 0xA9 ->
                            Builder.byteString "\\u2029" <> go (BS.drop 3 rest)
                      byte -> Builder.word8 byte <> go (BS.drop 1 rest)
