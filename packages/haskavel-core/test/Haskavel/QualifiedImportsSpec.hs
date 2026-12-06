{-# LANGUAGE NoImplicitPrelude #-}

module Haskavel.QualifiedImportsSpec (spec) where

import Data.Text qualified as T
import Haskavel.Extension qualified as Ext
import Haskavel.Services qualified as Services
import Test.Hspec (Spec, describe, it, shouldBe)
import Prelude (Either (..), Maybe (..), ($), (.), (<$>))

spec :: Spec
spec = describe "Qualified imports without Haskavel.Prelude" $ do
  it "works cleanly under NoImplicitPrelude with standard Prelude and qualified imports" $ do
    let ext = Ext.emptyExtension (T.pack "qualified-ext")
    case Ext.composeExtensions [ext] of
      Left _ -> shouldBe (Just (T.pack "error")) Nothing
      Right reg ->
        ( T.length . (.extName) <$> case Ext.registryExtensions reg of
            (firstExt : _) -> Just firstExt
            [] -> Nothing
        )
          `shouldBe` Just 13

  it "validates ObjectKey via qualified Haskavel.Services" $ do
    (Services.unObjectKey <$> Services.mkObjectKey (T.pack "uploads/photo.png"))
      `shouldBe` Right (T.pack "uploads/photo.png")
