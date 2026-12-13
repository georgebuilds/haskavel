module Haskavel.AcceptLanguageSpec (spec) where

import Data.ByteString.Char8 qualified as BS8
import Data.Either (isLeft)
import Data.Text (Text)
import Haskavel.Web.AcceptLanguage (
  AcceptLanguageConfig (..),
  LanguageRange (..),
  acceptLanguageVaryHeader,
  defaultAcceptLanguageConfig,
  mkAcceptLanguageConfig,
  negotiateAcceptLanguage,
  parseAcceptLanguage,
 )
import Network.HTTP.Types (hVary)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

mkConfig :: [Text] -> Maybe Text -> AcceptLanguageConfig
mkConfig supported fallback =
  either (error . show) id (mkAcceptLanguageConfig supported fallback)

negotiate :: AcceptLanguageConfig -> String -> Text
negotiate cfg = negotiateAcceptLanguage cfg . Just . BS8.pack

spec :: Spec
spec = describe "Haskavel.Web.AcceptLanguage (AL-01..AL-10)" $ do
  it "returns the configured fallback for a missing header" $ do
    negotiateAcceptLanguage defaultAcceptLanguageConfig Nothing `shouldBe` "en_US"

  it "returns the configured fallback for empty or whitespace-only headers" $ do
    negotiate defaultAcceptLanguageConfig "" `shouldBe` "en_US"
    negotiate defaultAcceptLanguageConfig "   " `shouldBe` "en_US"

  it "matches exact locale tags case-insensitively and treats underscores as hyphens" $ do
    negotiate defaultAcceptLanguageConfig "fr" `shouldBe` "fr"
    negotiate defaultAcceptLanguageConfig "EN_us" `shouldBe` "en_US"
    negotiate defaultAcceptLanguageConfig "en-US" `shouldBe` "en_US"

  it "prefers an exact regional match over a same-primary match" $ do
    let cfg = mkConfig ["en_GB", "en_US"] Nothing
    negotiate cfg "en-US,en;q=0.9" `shouldBe` "en_US"
    negotiate cfg "en-GB,en;q=0.9" `shouldBe` "en_GB"

  it "uses the highest-quality matching range before exact-match specificity" $ do
    let cfg = mkConfig ["en_US", "fr"] Nothing
    negotiate cfg "en;q=0.9, en-US;q=0.5, fr;q=0.7" `shouldBe` "en_US"
    negotiate cfg "en-US;q=0, en;q=0.9, fr;q=0.7" `shouldBe` "fr"

  it "orders candidates by quality value" $ do
    negotiate defaultAcceptLanguageConfig "de;q=1, es;q=0.5, fr;q=0.8" `shouldBe` "fr"
    negotiate defaultAcceptLanguageConfig "de, fr;q=0.5, es;q=0.8" `shouldBe` "es"

  it "breaks equal-quality ties by client range order and then server catalog order" $ do
    negotiate defaultAcceptLanguageConfig "fr;q=0.8, es;q=0.8" `shouldBe` "fr"
    negotiate defaultAcceptLanguageConfig "de;q=0.8, *;q=0.8" `shouldBe` "en_US"

  it "honours wildcards and explicit q=0 exclusions" $ do
    negotiate defaultAcceptLanguageConfig "*" `shouldBe` "en_US"
    negotiate defaultAcceptLanguageConfig "en;q=0, *;q=1" `shouldBe` "es"
    negotiate defaultAcceptLanguageConfig "fr;q=0, *;q=0.5" `shouldBe` "en_US"
    negotiate defaultAcceptLanguageConfig "fr;q=0, es;q=0, *;q=0" `shouldBe` "en_US"

  it "honours equally specific exclusions in either duplicate range order" $ do
    let cfg = mkConfig ["en_US", "fr"] Nothing
    negotiate cfg "en-US, en_US;q=0, fr;q=0.5" `shouldBe` "fr"
    negotiate cfg "en-US;q=0, en_US, fr;q=0.5" `shouldBe` "fr"

  it "treats all valid decimal forms of full quality as positive weights" $ do
    let cfg = mkConfig ["en_US", "fr"] Nothing
    map
      (\range -> range.languageRangeQuality)
      (parseAcceptLanguage "en;q=1., en;q=1.0, en;q=1.00, en;q=1.000")
      `shouldBe` [1000, 1000, 1000, 1000]
    negotiate cfg "en-US, en_US;q=1.0, fr;q=0.5" `shouldBe` "en_US"

  it "skips malformed ranges and quality values without rejecting sibling ranges" $ do
    negotiate defaultAcceptLanguageConfig "en--US, fr;q=0.5" `shouldBe` "fr"
    negotiate defaultAcceptLanguageConfig "fr;q,es;q=0.5" `shouldBe` "es"
    negotiate defaultAcceptLanguageConfig "en;q=abc, es;q=0.4" `shouldBe` "es"
    negotiate defaultAcceptLanguageConfig "en;q=1.500, fr;q=0.5" `shouldBe` "fr"
    negotiate defaultAcceptLanguageConfig "de, nl" `shouldBe` "en_US"

  it "uses the configured fallback when no range matches" $ do
    let cfg = mkConfig ["fr", "es"] (Just "es")
    negotiate cfg "de" `shouldBe` "es"
    negotiateAcceptLanguage cfg Nothing `shouldBe` "es"

  it "rejects invalid catalogs and fallbacks" $ do
    mkAcceptLanguageConfig [] Nothing `shouldSatisfy` isLeft
    mkAcceptLanguageConfig ["en_US"] (Just "fr") `shouldSatisfy` isLeft

  it "parses ranges into canonical tags with exact thousandth qualities" $ do
    let ranges = parseAcceptLanguage "fr-CH;q=0.25, *;q=0"
    map (\range -> range.languageRangeTag) ranges `shouldBe` ["fr-ch", "*"]
    map (\range -> range.languageRangeQuality) ranges `shouldBe` [250, 0]
    map (\range -> range.languageRangeWildcard) ranges `shouldBe` [False, True]

  it "exposes a Vary pair for Accept-Language responses" $ do
    acceptLanguageVaryHeader `shouldBe` (hVary, "Accept-Language")
