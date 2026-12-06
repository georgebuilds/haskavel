module Main (main) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Haskavel.Broadcast (ChannelType (..), mkChannel)
import Haskavel.Contract (HasContract (..), objectContract, reqField, textContract)
import Haskavel.Inertia (
  InertiaGet,
  LiveListenerSpec (..),
  Page (..),
  PageEntry (..),
  PageRegistryError (..),
  buildPageEnvelope,
  checkAssetVersionConflict,
  emptyPageRegistry,
  escapeJsonForScriptTag,
  filterPartialProps,
  inertiaHeader,
  inertiaPartialComponentHeader,
  inertiaPartialDataHeader,
  inertiaPartialExceptHeader,
  inertiaVersionHeader,
  isAssetVersionMismatch,
  isInertiaRequest,
  liveProp,
  livePropWithThrottle,
  lookupPageContract,
  page,
  pageRegistryComponentNames,
  pageRegistryFromApi,
  pageRegistryPropsNames,
  registerPage,
  renderInertiaDocument,
  withLivePropsEnvelope,
 )
import Haskavel.InertiaConformanceSpec qualified as InertiaConformanceSpec
import Haskavel.InertiaProtocolSpec qualified as InertiaProtocolSpec
import Network.HTTP.Types (status409)
import Network.Wai qualified as Wai
import Servant.API (NamedRoutes, (:-), (:>))
import Test.Hspec (Spec, describe, expectationFailure, hspec, it, shouldBe, shouldSatisfy)

newtype HomeProps = HomeProps {homeHeading :: Text}
  deriving stock (Eq, Show)

instance HasContract HomeProps where
  contract =
    objectContract "HomeProps" $
      HomeProps <$> reqField "heading" (.homeHeading) textContract

newtype AltHomeProps = AltHomeProps {altTitle :: Text}
  deriving stock (Eq, Show)

instance HasContract AltHomeProps where
  contract =
    objectContract "AltHomeProps" $
      AltHomeProps <$> reqField "title" (.altTitle) textContract

data SampleRoutes mode = SampleRoutes
  { home :: mode :- "home" :> InertiaGet "Pages/Home" HomeProps
  }
  deriving stock (Generic)

data DuplicateRoutes mode = DuplicateRoutes
  { first :: mode :- "one" :> InertiaGet "Pages/Home" HomeProps
  , second :: mode :- "two" :> InertiaGet "Pages/Home" AltHomeProps
  }
  deriving stock (Generic)

main :: IO ()
main = hspec $ do
  InertiaProtocolSpec.spec
  InertiaConformanceSpec.spec
  legacySpec

legacySpec :: Spec
legacySpec = describe "Haskavel.Inertia" $ do
  it "constructs a typed Page wrapper without frontend framework dependencies" $ do
    let p :: Page "Pages/Home" HomeProps
        p = page (HomeProps "Welcome")
    p.unPage.homeHeading `shouldBe` "Welcome"

  it "detects Inertia request, asset version mismatch, and 409 conflict responses" $ do
    isInertiaRequest [(inertiaHeader, "true")] `shouldBe` True
    isInertiaRequest [] `shouldBe` False
    isAssetVersionMismatch "v1" [(inertiaVersionHeader, "v1")] `shouldBe` False
    isAssetVersionMismatch "v1" [(inertiaVersionHeader, "v2")] `shouldBe` True
    let req =
          Wai.defaultRequest
            { Wai.rawPathInfo = "/posts"
            , Wai.rawQueryString = "?search=hs"
            , Wai.requestHeaders =
                [ (inertiaHeader, "true")
                , (inertiaVersionHeader, "stale")
                ]
            }
    case checkAssetVersionConflict "v2" req [] of
      Nothing -> expectationFailure "Expected 409 conflict response"
      Just resp -> do
        Wai.responseStatus resp `shouldBe` status409
        lookup "X-Inertia-Location" (Wai.responseHeaders resp) `shouldBe` Just "/posts?search=hs"

  it
    "filters partial props on matching component while always preserving errors, flash, and csrfToken"
    $ do
      let baseObj =
            KM.fromList
              [ ("post", String "p1")
              , ("submitUrl", String "/posts/1")
              , ("errors", object [])
              , ("flash", object [])
              , ("csrfToken", String "tok")
              ]
          onlyHdrs =
            [ (inertiaPartialComponentHeader, "Posts/Edit")
            , (inertiaPartialDataHeader, "post")
            ]
          filteredOnly = filterPartialProps True "Posts/Edit" onlyHdrs baseObj
      KM.member "post" filteredOnly `shouldBe` True
      KM.member "submitUrl" filteredOnly `shouldBe` False
      KM.member "errors" filteredOnly `shouldBe` True
      KM.member "flash" filteredOnly `shouldBe` True
      KM.member "csrfToken" filteredOnly `shouldBe` True

      let exceptHdrs =
            [ (inertiaPartialComponentHeader, "Posts/Edit")
            , (inertiaPartialExceptHeader, "submitUrl,errors,flash,csrfToken")
            ]
          filteredExcept = filterPartialProps True "Posts/Edit" exceptHdrs baseObj
      KM.member "post" filteredExcept `shouldBe` True
      KM.member "submitUrl" filteredExcept `shouldBe` False
      KM.member "errors" filteredExcept `shouldBe` True
      KM.member "flash" filteredExcept `shouldBe` True
      KM.member "csrfToken" filteredExcept `shouldBe` True

  it "escapes script-closing JSON characters and renders minimal HTML5 document" $ do
    let raw = LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"</script>&<!--\"}")
    escapeJsonForScriptTag raw
      `shouldBe` LBS.fromStrict (TE.encodeUtf8 "{\"xss\":\"\\u003c/script\\u003e\\u0026\\u003c!--\"}")
    let envVal = buildPageEnvelope "Pages/Home" (object ["heading" .= ("</script>" :: Text)]) "/home" "v1"
        doc = TE.decodeUtf8Lenient (LBS.toStrict (renderInertiaDocument envVal Nothing))
    doc `shouldSatisfy` T.isInfixOf "<div id=\"app\"></div>"
    doc `shouldSatisfy` T.isInfixOf "<script type=\"application/json\" data-page=\"app\">"
    doc `shouldSatisfy` (not . T.isInfixOf "</script></script>")

  it "populates PageRegistry from NamedRoutes and rejects duplicate conflicting components" $ do
    case pageRegistryFromApi (Proxy @(NamedRoutes SampleRoutes)) of
      Left err -> expectationFailure ("Unexpected PageRegistry error: " <> show err)
      Right reg -> do
        pageRegistryComponentNames reg `shouldBe` Set.singleton "Pages/Home"
        pageRegistryPropsNames reg `shouldBe` Set.singleton "HomeProps"
        fmap (.pagePropsContractName) (lookupPageContract "Pages/Home" reg) `shouldBe` Just "HomeProps"

    case pageRegistryFromApi (Proxy @(NamedRoutes DuplicateRoutes)) of
      Left (DuplicatePageComponent comp existing incoming) -> do
        comp `shouldBe` "Pages/Home"
        existing `shouldBe` "HomeProps"
        incoming `shouldBe` "AltHomeProps"
      other -> expectationFailure ("Expected DuplicatePageComponent, got: " <> show other)

    case registerPage (Proxy @(Page "Pages/Home" HomeProps)) emptyPageRegistry
      >>= registerPage (Proxy @(Page "Pages/Home" HomeProps)) of
      Left (DuplicatePageComponent "Pages/Home" "HomeProps" "HomeProps") -> pure ()
      other ->
        expectationFailure ("Expected DuplicatePageComponent on double registerPage, got: " <> show other)

  it
    "S5.3-03: emits @inertiajs/core 3.11.0 liveProps envelope metadata with listeners and optional throttle"
    $ do
      priv <- either (fail . T.unpack) pure (mkChannel PrivateChannel "posts.42")
      pub <- either (fail . T.unpack) pure (mkChannel PublicChannel "announcements")
      let baseEnv = buildPageEnvelope "Posts/Show" (object ["title" .= ("Hello" :: Text)]) "/posts/42" "v1"
          liveMap =
            Map.fromList
              [ ("post", liveProp priv ["post.updated"])
              , ("banner", livePropWithThrottle 500 [LiveListenerSpec pub ["banner.changed"]])
              ]
          enriched = withLivePropsEnvelope liveMap baseEnv
      case enriched of
        Object o ->
          case KM.lookup "liveProps" o of
            Just (Object lp) -> do
              KM.lookup "post" lp
                `shouldBe` Just
                  ( object
                      [ "listeners"
                          .= [ object
                                 [ "channel" .= object ["name" .= ("posts.42" :: Text), "type" .= ("private" :: Text)]
                                 , "events" .= (["post.updated"] :: [Text])
                                 ]
                             ]
                      ]
                  )
              KM.lookup "banner" lp
                `shouldBe` Just
                  ( object
                      [ "listeners"
                          .= [ object
                                 [ "channel" .= object ["name" .= ("announcements" :: Text), "type" .= ("public" :: Text)]
                                 , "events" .= (["banner.changed"] :: [Text])
                                 ]
                             ]
                      , "throttle" .= (500 :: Int)
                      ]
                  )
            other -> expectationFailure ("Expected liveProps object, got: " <> show other)
        other -> expectationFailure ("Expected page envelope object, got: " <> show other)
