module Properties.ContractPropertySpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (Day, UTCTime (..), fromGregorian, picosecondsToDiffTime, secondsToDiffTime)
import Domain.Posts (PostId (..), PostStatus (..), UserId (..))
import Haskavel.Contract (
  Patch (..),
  TsType (..),
  ValueContract (..),
  decodeContract,
  encodeContract,
  int64DecimalContract,
  isoDateContract,
  objectContract,
  optField,
  rfc3339UtcContract,
  safeIntContract,
  textContract,
 )
import Haskavel.Contract.TypeScript (normalizeDecls, renderTsType)
import Haskavel.Test (assertContractRoundTrip)
import Http.Requests.StorePost (PostDto (..), UpdatePostInput (..), starterExtraDecls)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (
  Gen,
  chooseInteger,
  elements,
  forAll,
  frequency,
  listOf,
  oneof,
  property,
  shuffle,
 )

genSafeText :: Gen Text
genSafeText = T.pack <$> listOf (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> " -_./:<>'\""))

genDay :: Gen Day
genDay = do
  yr <- chooseInteger (1970, 2099)
  mo <- fromInteger <$> chooseInteger (1, 12)
  dy <- fromInteger <$> chooseInteger (1, 28)
  pure (fromGregorian yr mo dy)

genUtcTime :: Gen UTCTime
genUtcTime = do
  d <- genDay
  secs <- chooseInteger (0, 86399)
  pure (UTCTime d (secondsToDiffTime secs))

genInt64WithBoundaries :: Gen Int64
genInt64WithBoundaries =
  frequency
    [
      ( 3
      , elements
          [ 0
          , 1
          , -1
          , 9007199254740991
          , -9007199254740991
          , 9007199254740993
          , -9007199254740993
          , maxBound
          , minBound
          ]
      )
    , (7, fromInteger <$> chooseInteger (toInteger (minBound :: Int64), toInteger (maxBound :: Int64)))
    ]

genPatch :: Gen a -> Gen (Patch a)
genPatch g =
  oneof
    [ pure Keep
    , pure Clear
    , Set <$> g
    ]

genPostStatus :: Gen PostStatus
genPostStatus =
  oneof
    [ pure Draft
    , Scheduled <$> genUtcTime
    , Published <$> genUtcTime <*> oneof [pure Nothing, Just . UserId <$> genInt64WithBoundaries]
    ]

genPostDto :: Gen PostDto
genPostDto =
  PostDto
    <$> (PostId <$> genInt64WithBoundaries)
    <*> (UserId <$> genInt64WithBoundaries)
    <*> genSafeText
    <*> genSafeText
    <*> oneof [pure Nothing, Just <$> genSafeText]
    <*> oneof [pure Nothing, Just <$> genDay]
    <*> genSafeText
    <*> genPostStatus
    <*> genInt64WithBoundaries
    <*> genInt64WithBoundaries
    <*> genUtcTime

genUpdatePostInput :: Gen UpdatePostInput
genUpdatePostInput =
  UpdatePostInput
    <$> genSafeText
    <*> genSafeText
    <*> genPatch genSafeText
    <*> genPatch genDay
    <*> genInt64WithBoundaries
    <*> genInt64WithBoundaries
    <*> genPatch genSafeText

spec :: Spec
spec = describe "Properties.ContractPropertySpec (S1.3-12)" $ do
  it "round-trips UpdatePostInput across Patch Keep (omitted), Clear (null), and Set" $
    property $
      forAll genUpdatePostInput $ \inp -> do
        let raw = encodeContract inp
        decodeContract @UpdatePostInput raw `shouldBe` Right inp
        case eitherDecode @Value raw of
          Right (Object o) -> do
            case inp.subtitle of
              Keep -> KM.member "subtitle" o `shouldBe` False
              Clear -> KM.lookup "subtitle" o `shouldBe` Just Null
              Set s -> KM.lookup "subtitle" o `shouldBe` Just (String s)
          other -> fail ("Expected JSON object, got: " <> show other)

  it "round-trips PostStatus across all constructors (Draft, Scheduled, Published)" $
    property $
      forAll genPostStatus assertContractRoundTrip

  it
    "round-trips PostDto including branded IDs, nullable fields, dates, timestamps, and Int64 boundaries"
    $ property
    $ forAll genPostDto assertContractRoundTrip

  it "round-trips Day via isoDateContract" $
    property $
      forAll genDay $ \d ->
        parseEither isoDateContract.vcDecode (isoDateContract.vcEncode d) `shouldBe` Right d

  it "round-trips UTCTime via rfc3339UtcContract" $
    property $
      forAll genUtcTime $ \ts ->
        parseEither rfc3339UtcContract.vcDecode (rfc3339UtcContract.vcEncode ts) `shouldBe` Right ts

  it "preserves sub-second precision in rfc3339UtcContract" $ do
    let subSecTs = UTCTime (fromGregorian 2026 12 4) (picosecondsToDiffTime 123_456_789_000_000)
        encoded = rfc3339UtcContract.vcEncode subSecTs
    parseEither rfc3339UtcContract.vcDecode encoded `shouldBe` Right subSecTs

  it "encodes Int64 at +/-9007199254740993 as decimal strings" $
    property $
      forAll genInt64WithBoundaries $ \n -> do
        let encoded = int64DecimalContract.vcEncode n
        encoded `shouldBe` String (T.pack (show n))
        parseEither int64DecimalContract.vcDecode encoded `shouldBe` Right n

  it "rejects raw JSON numbers for Int64 decimal string fields" $ do
    parseEither int64DecimalContract.vcDecode (Number 9007199254740993)
      `shouldSatisfy` either (const True) (const False)
    parseEither int64DecimalContract.vcDecode (Number (-9007199254740993))
      `shouldSatisfy` either (const True) (const False)

  it "enforces safeIntContract bounds [-9007199254740991, 9007199254740991]" $ do
    parseEither safeIntContract.vcDecode (Number 9007199254740991) `shouldBe` Right 9007199254740991
    parseEither safeIntContract.vcDecode (Number (-9007199254740991))
      `shouldBe` Right (-9007199254740991)
    parseEither safeIntContract.vcDecode (Number 9007199254740992)
      `shouldSatisfy` either (const True) (const False)
    parseEither safeIntContract.vcDecode (Number (-9007199254740992))
      `shouldSatisfy` either (const True) (const False)

  it "M-04: renderTsType emits valid ReadonlyArray<...> for nullable, nested, and union arrays" $ do
    renderTsType (TsArray TsString) `shouldBe` "readonly string[]"
    renderTsType (TsArray (TsNullable TsString)) `shouldBe` "ReadonlyArray<string | null>"
    renderTsType (TsArray (TsArray TsString)) `shouldBe` "ReadonlyArray<readonly string[]>"
    renderTsType (TsArray (TsArray (TsNullable TsNumber)))
      `shouldBe` "ReadonlyArray<ReadonlyArray<number | null>>"
    renderTsType (TsArray (TsNamed "Draft | Published")) `shouldBe` "ReadonlyArray<Draft | Published>"

  it "optField omits Nothing and rejects explicit null" $ do
    let optVc = objectContract "OptBox" (optField "note" id textContract)
    optVc.vcEncode Nothing `shouldBe` Object KM.empty
    parseEither optVc.vcDecode (Object KM.empty) `shouldBe` Right Nothing
    parseEither optVc.vcDecode (Object (KM.singleton "note" (String "ok"))) `shouldBe` Right (Just "ok")
    parseEither optVc.vcDecode (Object (KM.singleton "note" Null))
      `shouldSatisfy` either (const True) (const False)

  it "normalizeDecls is invariant under arbitrary input order permutations" $
    property $
      forAll (shuffle starterExtraDecls) $ \permuted ->
        normalizeDecls permuted `shouldBe` normalizeDecls starterExtraDecls
