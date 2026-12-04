module Feature.ContractFixturesSpec (spec) where

import Data.Text qualified as T
import Framework.Contract (Patch (..), decodeContract, encodeContract)
import Framework.Contract.TypeScript (renderTypeScriptModule)
import Http.Requests.StorePost (UpdatePostInput (..), allPostContracts)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec =
  describe "Feature.ContractFixturesSpec (baseline)" $ do
    it "distinguishes omitted field (Keep), null (Clear), and string (Set) in Patch codecs" $ do
      let keepPayload = "{\"title\":\"Hello\",\"body\":\"World\"}"
          clearPayload = "{\"title\":\"Hello\",\"subtitle\":null,\"body\":\"World\"}"
          setPayload = "{\"title\":\"Hello\",\"subtitle\":\"Sub\",\"body\":\"World\"}"
      decodeContract @UpdatePostInput keepPayload
        `shouldBe` Right (UpdatePostInput "Hello" Keep "World")
      decodeContract @UpdatePostInput clearPayload
        `shouldBe` Right (UpdatePostInput "Hello" Clear "World")
      decodeContract @UpdatePostInput setPayload
        `shouldBe` Right (UpdatePostInput "Hello" (Set "Sub") "World")

    it "round-trips UpdatePostInput via ViaContract and emits TypeScript interfaces" $ do
      let sample = UpdatePostInput { title = "Roundtrip", subtitle = Set "Sub", body = "Copy" }
      decodeContract (encodeContract sample) `shouldBe` Right sample
      let tsOut = renderTypeScriptModule allPostContracts
      T.isInfixOf "export interface PostDto" tsOut `shouldSatisfy` id
      T.isInfixOf "export interface UpdatePostInput" tsOut `shouldSatisfy` id
