module Main (main) where

import Laravel.Inertia (
  Page (..),
  inertiaHeader,
  inertiaVersionHeader,
  isAssetVersionMismatch,
  isInertiaRequest,
  mkPage,
 )
import Test.Hspec (describe, hspec, it, shouldBe)

main :: IO ()
main = hspec $ describe "Laravel.Inertia" $ do
  it "constructs a typed Page payload without frontend framework dependencies" $ do
    let page = mkPage "Posts/Index" ("ok" :: String) "/posts" (Just "v1")
    page.pageComponent `shouldBe` "Posts/Index"
    page.pageUrl `shouldBe` "/posts"
    page.pageVersion `shouldBe` Just "v1"

  it "detects Inertia request and version mismatch headers" $ do
    isInertiaRequest [(inertiaHeader, "true")] `shouldBe` True
    isInertiaRequest [] `shouldBe` False
    isAssetVersionMismatch "v1" [(inertiaVersionHeader, "v1")] `shouldBe` False
    isAssetVersionMismatch "v1" [(inertiaVersionHeader, "v2")] `shouldBe` True
