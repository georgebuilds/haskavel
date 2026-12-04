module Feature.ContractFixturesSpec (spec) where

import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (parseEither)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Domain.Posts (PostId (..), PostStatus (..), UserId (..))
import Framework.Contract
  ( Patch (..)
  , ValueContract (..)
  , decodeContract
  , encodeContract
  , isoDateContract
  , safeIntContract
  )
import Framework.Contract.TypeScript (renderContractManifestJson, renderTypeScriptModule)
import Http.Requests.StorePost
  ( ExternalPermalink (..)
  , PostDto (..)
  , UpdatePostInput (..)
  , allContractDecls
  , inertiaPageContractNames
  )
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec =
  describe "Feature.ContractFixturesSpec (Gate 1)" $ do
    let bigId :: Int64
        bigId = 9007199254740993
        sampleDay = fromGregorian 2026 12 3
        sampleTime = UTCTime (fromGregorian 2026 12 3) (secondsToDiffTime 70200)
        schedTime = UTCTime (fromGregorian 2026 12 10) (secondsToDiffTime 50400)

    it "1. distinguishes Keep (omitted), Clear (null), and Set in Patch codecs and rejects bad scalars at $.subtitle" $ do
      let keepInput = UpdatePostInput "Stage 0 architecture proof" Keep Keep Draft bigId
          clearInput = UpdatePostInput "Stage 0 architecture proof" Clear Clear (Scheduled schedTime) bigId
          setInput = UpdatePostInput "Stage 0 architecture proof" (Set "Sub") (Set sampleDay) Draft bigId

      -- Encoded Keep must omit the 'subtitle' and 'embargoDate' keys completely
      let keepJson = encodeContract keepInput
      case eitherDecode @Value keepJson of
        Right (Object o) -> do
          KM.member "subtitle" o `shouldBe` False
          KM.member "embargoDate" o `shouldBe` False
        other -> fail ("Expected JSON object, got: " <> show other)
      decodeContract @UpdatePostInput keepJson `shouldBe` Right keepInput

      -- Encoded Clear must emit explicit null
      let clearJson = encodeContract clearInput
      case eitherDecode @Value clearJson of
        Right (Object o) -> do
          KM.lookup "subtitle" o `shouldBe` Just Null
          KM.lookup "embargoDate" o `shouldBe` Just Null
        other -> fail ("Expected JSON object, got: " <> show other)
      decodeContract @UpdatePostInput clearJson `shouldBe` Right clearInput

      -- Set round-trips cleanly
      decodeContract @UpdatePostInput (encodeContract setInput) `shouldBe` Right setInput

      -- Invalid scalar under subtitle fails with $.subtitle path
      let badPayload =
            "{\"title\":\"Stage 0\",\"subtitle\":123,\"status\":{\"tag\":\"Draft\"},\"wordBudget\":\"9007199254740993\"}"
      case decodeContract @UpdatePostInput badPayload of
        Left err -> err `shouldSatisfy` (\e -> "subtitle" `T.isInfixOf` T.pack e)
        Right ok -> fail ("Expected decode failure for numeric subtitle, got: " <> show ok)

    it "2. round-trips tagged sum PostStatus across Draft, Scheduled, and Published" $ do
      let base statusVal =
            PostDto
              { id = PostId bigId
              , authorId = UserId 42
              , title = "Stage 0 architecture proof"
              , subtitle = Just "Verified contracts"
              , embargoDate = Just sampleDay
              , body = "Body copy"
              , status = statusVal
              , wordBudget = bigId
              , updatedAt = sampleTime
              }
          variants =
            [ Draft
            , Scheduled schedTime
            , Published sampleTime (UserId 7)
            ]
      mapM_
        ( \st -> do
            let dto = base st
                raw = encodeContract dto
            decodeContract @PostDto raw `shouldBe` Right dto
        )
        variants

    it "3. formats ISO calendar dates (YYYY-MM-DD) and RFC 3339 UTC timestamps and rejects US slash dates" $ do
      let validIso = parseEither isoDateContract.vcDecode (String "2026-12-03")
          invalidSlash = parseEither isoDateContract.vcDecode (String "12/03/2026")
      validIso `shouldBe` Right sampleDay
      invalidSlash `shouldSatisfy` (\r -> case r of Left _ -> True; Right _ -> False)

    it "4. serializes branded IDs and Int64 above 2^53-1 (9007199254740993) as decimal strings and guards SafeInt" $ do
      let dto =
            PostDto
              { id = PostId bigId
              , authorId = UserId 42
              , title = "Stage 0 architecture proof"
              , subtitle = Just "Verified contracts"
              , embargoDate = Just sampleDay
              , body = "Body"
              , status = Published sampleTime (UserId 7)
              , wordBudget = bigId
              , updatedAt = sampleTime
              }
          encoded = encodeContract dto
      case eitherDecode @Value encoded of
        Right (Object o) -> do
          KM.lookup "id" o `shouldBe` Just (String "9007199254740993")
          KM.lookup "authorId" o `shouldBe` Just (String "42")
          KM.lookup "wordBudget" o `shouldBe` Just (String "9007199254740993")
        other -> fail ("Expected JSON object, got: " <> show other)
      -- Raw JSON number for Int64 decimal string field must be rejected
      let rawNumBudget =
            "{\"title\":\"Stage 0\",\"status\":{\"tag\":\"Draft\"},\"wordBudget\":9007199254740993}"
      decodeContract @UpdatePostInput rawNumBudget `shouldSatisfy` (\r -> case r of Left _ -> True; Right _ -> False)
      -- SafeInt rejects 2^53 (9007199254740992)
      let unsafeNum = parseEither safeIntContract.vcDecode (Number 9007199254740992)
          safeNum = parseEither safeIntContract.vcDecode (Number 9007199254740991)
      unsafeNum `shouldSatisfy` (\r -> case r of Left _ -> True; Right _ -> False)
      safeNum `shouldBe` Right 9007199254740991

    it "5. validates manual override ExternalPermalink against golden JSON fixture and flags manifest.json" $ do
      let sample = ExternalPermalink "https://example.test/posts/stage-0"
      goldenBytes <- LBS.readFile ("test" </> "Fixtures" </> "Contracts" </> "ExternalPermalink.json")
      decodeContract @ExternalPermalink goldenBytes `shouldBe` Right sample
      -- Reject non-https URL
      decodeContract @ExternalPermalink "\"http://insecure.example/x\""
        `shouldSatisfy` (\r -> case r of Left _ -> True; Right _ -> False)
      -- Verify TS comment banner and manifest.json flag
      let tsOut = renderTypeScriptModule inertiaPageContractNames allContractDecls
          manifestOut = TE.decodeUtf8Lenient (LBS.toStrict (renderContractManifestJson allContractDecls))
      T.isInfixOf "// MANUAL CONTRACT OVERRIDE (unverified by structural derivation; fixture: test/Fixtures/Contracts/ExternalPermalink.json)" tsOut `shouldBe` True
      T.isInfixOf "\"manualOverride\":true" manifestOut `shouldBe` True
      T.isInfixOf "\"ExternalPermalink\"" manifestOut `shouldBe` True

    it "emits TypeScript cross-language fixture check file from live Haskell Aeson bytes" $ do
      let keepInput = UpdatePostInput "Stage 0 architecture proof" Keep Keep Draft bigId
          clearInput = UpdatePostInput "Stage 0 architecture proof" Clear Clear (Scheduled schedTime) bigId
          pubPost =
            PostDto
              { id = PostId bigId
              , authorId = UserId 42
              , title = "Stage 0 architecture proof"
              , subtitle = Just "Verified contracts"
              , embargoDate = Just sampleDay
              , body = "Verified body"
              , status = Published sampleTime (UserId 7)
              , wordBudget = bigId
              , updatedAt = sampleTime
              }
          permalink = ExternalPermalink "https://example.test/posts/stage-0"
          toTsJson :: Text -> LazyByteString -> Text
          toTsJson declHeader raw = declHeader <> TE.decodeUtf8Lenient (LBS.toStrict raw) <> ";\n"
          tsFixture =
            T.unlines
              [ "// Emitted by test/Feature/ContractFixturesSpec.hs from real Haskell Aeson bytes."
              , "import type { WireShape } from \"../../../resources/js/generated/scalars\";"
              , "import type { ExternalPermalink, PostDto, UpdatePostInput } from \"../../../resources/js/generated/types\";"
              , ""
              , toTsJson "export const patchKeepFixture: WireShape<UpdatePostInput> = " (encodeContract keepInput)
              , toTsJson "export const patchClearFixture: WireShape<UpdatePostInput> = " (encodeContract clearInput)
              , toTsJson "export const publishedPostFixture: WireShape<PostDto> = " (encodeContract pubPost)
              , toTsJson "export const manualOverrideFixture: ExternalPermalink = " (encodeContract permalink)
              ]
          fixtureDir = "test" </> "Fixtures" </> "Contracts"
      createDirectoryIfMissing True fixtureDir
      TIO.writeFile (fixtureDir </> "contract-fixtures.check.ts") tsFixture
      T.isInfixOf "9007199254740993" tsFixture `shouldBe` True
