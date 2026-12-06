{-# LANGUAGE NoImplicitPrelude #-}

module Haskavel.PreludeCompatSpec (spec) where

import Data.Map.Strict qualified as Map
import Haskavel.Prelude
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Haskavel.Prelude" $ do
  it "provides safe helpers and ubiquitous types" $ do
    listToMaybe ([] :: [Int]) `shouldBe` Nothing
    listToMaybe ([1, 2, 3] :: [Int]) `shouldBe` Just 1
    readMaybe @Int "42" `shouldBe` Just 42
    readMaybe @Int "not-a-number" `shouldBe` Nothing
    fromMaybe ("fallback" :: Text) Nothing `shouldBe` "fallback"
    let sampleMap :: Map Text Int64
        sampleMap = Map.singleton "posts" 3
    Map.lookup "posts" sampleMap `shouldBe` Just 3

  it "re-exports Patch and core runtime types" $ do
    let patch :: Patch Text
        patch = Set "updated"
        cleared :: Patch Text
        cleared = Clear
        kept :: Patch Text
        kept = Keep
        _txType :: Maybe (TxM Int)
        _txType = Nothing
        _appType :: Maybe (AppM Int)
        _appType = Nothing
        _webType :: Maybe (WebM Int)
        _webType = Nothing
    fmap (<> "!") patch `shouldBe` Set "updated!"
    cleared `shouldBe` Clear
    kept `shouldBe` Keep
