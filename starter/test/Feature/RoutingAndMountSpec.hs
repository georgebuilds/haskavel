module Feature.RoutingAndMountSpec (spec) where

import Application (buildWaiApplication, starterAppMounts)
import Data.Aeson (Value (..), eitherDecode)
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text qualified as T
import Domain.Posts (PostId (..))
import Haskavel.Contract.TypeScript (GeneratedFiles (..), generateAllContractFiles)
import Haskavel.Extension (Extension (..), emptyExtension)
import Haskavel.Inertia (
  Page,
  PageEntry (..),
  PageRegistry (..),
  PageRegistryError (..),
  emptyPageRegistry,
  pageRegistryComponentNames,
  pageRegistryDecls,
  pageRegistryPropsNames,
  registerPage,
 )
import Haskavel.Routing (
  QueryParamKind (..),
  QueryParamMeta (..),
  RouteMeta (..),
  mountSubApp,
  mountWai,
  mountedWaiRouteMeta,
  normalizeMountPrefix,
  renderRoutesTs,
  routeName,
  routeUri,
  validateMountedPrefixes,
 )
import Haskavel.Test (assertGeneratedFilesFresh, mkTestAppEnv)
import Http.Requests.Auth (authExtraDecls)
import Http.Requests.StorePost (PostEditProps, PostsIndexProps, starterExtraDecls)
import Network.HTTP.Types (hContentType, methodGet, status200)
import Network.Wai qualified as Wai
import Network.Wai.Test (
  SRequest (..),
  SResponse (..),
  defaultRequest,
  runSession,
  setPath,
  srequest,
 )
import Routes.Api (ApiRoutes (..), PostsApiRoutes (..), apiLinks, apiRouteInventory)
import Routes.Web (
  HtmlPostsWebRoutes (..),
  PostsWebRoutes (..),
  WebRoutes (..),
  starterPageRegistry,
  webLinks,
  webRouteInventory,
 )
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

sendGet :: Wai.Application -> ByteString -> IO SResponse
sendGet app path =
  runSession
    ( srequest
        SRequest
          { simpleRequest = (setPath defaultRequest path) {Wai.requestMethod = methodGet}
          , simpleRequestBody = ""
          }
    )
    app

resolveStarterDir :: IO FilePath
resolveStarterDir = do
  here <- doesFileExist "application.cabal"
  pure (if here then "." else "starter")

spec :: Spec
spec = describe "Feature.RoutingAndMountSpec (S1.3-02, S1.3-03, S1.3-04, S1.3-06)" $ do
  it "renders typed relative links and query parameters cleanly from cycle-free route modules" $ do
    let pid = PostId 9007199254740993
    webLinks.posts.index Nothing Nothing `shouldBe` "/posts"
    webLinks.posts.index (Just "haskell") Nothing `shouldBe` "/posts?search=haskell"
    webLinks.posts.index (Just "haskell") (Just 2) `shouldBe` "/posts?search=haskell&page=2"
    webLinks.posts.create `shouldBe` "/posts/create"
    webLinks.posts.store `shouldBe` "/posts"
    webLinks.posts.edit pid `shouldBe` "/posts/9007199254740993/edit"
    webLinks.posts.update pid `shouldBe` "/posts/9007199254740993"
    webLinks.posts.destroy pid `shouldBe` "/posts/9007199254740993"
    webLinks.htmlPosts.index Nothing Nothing `shouldBe` "/html/posts"
    webLinks.htmlPosts.create `shouldBe` "/html/posts/create"
    webLinks.htmlPosts.edit pid `shouldBe` "/html/posts/9007199254740993/edit"
    apiLinks.posts.show pid `shouldBe` "/api/posts/9007199254740993"
    apiLinks.posts.patch pid `shouldBe` "/api/posts/9007199254740993"

  it "strips MountedWai prefixes on pathInfo and rawPathInfo while preserving query strings" $ do
    (env, _) <- mkTestAppEnv
    app <- buildWaiApplication env [] starterAppMounts

    -- Exact mount root
    respRoot <- sendGet app "/internal/ping"
    simpleStatus respRoot `shouldBe` status200
    case eitherDecode @Value (simpleBody respRoot) of
      Right (Object o) -> do
        KM.lookup "mount" o `shouldBe` Just (String "internal-ping")
        KM.lookup "rawPathInfo" o `shouldBe` Just (String "/")
        KM.lookup "rawQueryString" o `shouldBe` Just (String "")
      other -> expectationFailure ("Unexpected /internal/ping JSON: " <> show other)

    -- Nested sub-path + query string
    respSub <- sendGet app "/internal/ping/v1/status?verbose=true&n=2"
    simpleStatus respSub `shouldBe` status200
    case eitherDecode @Value (simpleBody respSub) of
      Right (Object o) -> do
        KM.lookup "rawPathInfo" o `shouldBe` Just (String "/v1/status")
        KM.lookup "rawQueryString" o `shouldBe` Just (String "?verbose=true&n=2")
      other -> expectationFailure ("Unexpected /internal/ping sub-path JSON: " <> show other)

  it "dispatches longest mount prefix first and composes Extension.extRoutes" $ do
    let parentApp _ respond =
          respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "parent-mount")
        childApp _ respond =
          respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "child-mount")
        primaryApp _ respond =
          respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "primary")
        composed =
          mountSubApp
            [ mountWai ["/tools/"] "tools-parent" parentApp
            , mountWai ["tools", "metrics"] "tools-metrics" childApp
            ]
            primaryApp
    normalizeMountPrefix ["/tools/", "metrics/"] `shouldBe` ["tools", "metrics"]
    rChild <- sendGet composed "/tools/metrics/live"
    simpleBody rChild `shouldBe` "child-mount"
    rParent <- sendGet composed "/tools/other"
    simpleBody rParent `shouldBe` "parent-mount"
    rPrimary <- sendGet composed "/posts"
    simpleBody rPrimary `shouldBe` "primary"

    -- Extension.extRoutes composition through buildWaiApplication
    (env, _) <- mkTestAppEnv
    let extApp _ respond =
          respond (Wai.responseLBS status200 [(hContentType, "text/plain")] "from-ext")
        ext =
          (emptyExtension "sample-ext")
            { extRoutes = [mountWai ["ext", "metrics"] "ext-metrics" extApp]
            }
    appWithExt <- buildWaiApplication env [ext] starterAppMounts
    rExt <- sendGet appWithExt "/ext/metrics"
    simpleStatus rExt `shouldBe` status200
    simpleBody rExt `shouldBe` "from-ext"

  it "rejects empty, duplicate, and Servant-colliding mount prefixes" $ do
    let dummyApp _ respond = respond (Wai.responseLBS status200 [] "")
        servantRoutes = webRouteInventory <> apiRouteInventory
    validateMountedPrefixes [mountWai [] "empty-mount" dummyApp] servantRoutes
      `shouldSatisfy` either (any (T.isInfixOf "empty mountPrefix")) (const False)
    validateMountedPrefixes
      [mountWai ["internal", "a"] "first" dummyApp, mountWai ["internal", "a"] "second" dummyApp]
      servantRoutes
      `shouldSatisfy` either (any (T.isInfixOf "Duplicate MountedWai prefix")) (const False)
    validateMountedPrefixes [mountWai ["posts"] "bad-posts" dummyApp] servantRoutes
      `shouldSatisfy` either (any (T.isInfixOf "collides with Servant route")) (const False)
    validateMountedPrefixes [mountWai ["api", "posts"] "bad-api" dummyApp] servantRoutes
      `shouldSatisfy` either (any (T.isInfixOf "collides with Servant route")) (const False)
    validateMountedPrefixes starterAppMounts servantRoutes `shouldBe` Right ()

    let meta = mountedWaiRouteMeta (mountWai ["internal", "ping"] "internal-ping" dummyApp)
    routeUri meta `shouldBe` "/internal/ping"
    routeName meta `shouldBe` "mount.internal-ping"
    meta.routeSurface `shouldBe` "wai:mount"

  it "populates starterPageRegistry automatically and rejects duplicate registrations" $ do
    case starterPageRegistry of
      Left err -> expectationFailure ("Unexpected starterPageRegistry failure: " <> show err)
      Right reg -> do
        pageRegistryComponentNames reg
          `shouldBe` Set.fromList
            [ "Auth/ForgotPassword"
            , "Auth/Login"
            , "Auth/Register"
            , "Auth/ResetPassword"
            , "Auth/VerifyEmail"
            , "Posts/Create"
            , "Posts/Edit"
            , "Posts/Index"
            ]
        pageRegistryPropsNames reg
          `shouldBe` Set.fromList
            [ "ForgotPasswordProps"
            , "LoginProps"
            , "PostCreateProps"
            , "PostEditProps"
            , "PostsIndexProps"
            , "RegisterProps"
            , "ResetPasswordProps"
            , "VerifyEmailProps"
            ]

    case registerPage (Proxy @(Page "Posts/Edit" PostEditProps)) emptyPageRegistry
      >>= registerPage (Proxy @(Page "Posts/Edit" PostsIndexProps)) of
      Left (DuplicatePageComponent "Posts/Edit" "PostEditProps" "PostsIndexProps") -> pure ()
      other -> expectationFailure ("Expected DuplicatePageComponent, got: " <> show other)

  it "generates byte-for-byte deterministic contract files matching starter/resources/js/generated/" $ do
    starterDir <- resolveStarterDir
    case starterPageRegistry of
      Left err -> expectationFailure ("Unexpected starterPageRegistry error: " <> show err)
      Right reg -> do
        let pages = [(e.pageComponent, e.pagePropsContractName) | e <- Map.elems reg.unPageRegistry]
            allDecls = pageRegistryDecls reg <> starterExtraDecls <> authExtraDecls
            allRoutes = webRouteInventory <> apiRouteInventory
        case ( generateAllContractFiles pages allDecls allRoutes
             , generateAllContractFiles pages allDecls allRoutes
             ) of
          (Right g1, Right g2) -> do
            g1 `shouldBe` g2
            LBS.length g1.manifestJson `shouldSatisfy` (> 0)
            assertGeneratedFilesFresh (starterDir </> "resources" </> "js" </> "generated") g1
          other -> expectationFailure ("Unexpected contract generation failure: " <> show other)

  it "renderRoutesTs passes flagKeys only for QueryBooleanFlag so QueryParam Bool preserves false" $ do
    let sampleRoute =
          RouteMeta
            { routeMethod = "GET"
            , routeSegments = [Left "items"]
            , routeQueryParams =
                [ QueryParamMeta
                    { queryName = "published"
                    , queryHaskellType = "Bool"
                    , queryTsType = "boolean"
                    , queryKind = QuerySingleOptional
                    }
                , QueryParamMeta
                    { queryName = "drafts"
                    , queryHaskellType = "Bool"
                    , queryTsType = "boolean"
                    , queryKind = QueryBooleanFlag
                    }
                ]
            , routeNameParts = ["items", "index"]
            , routeSurface = "api:json"
            , routeAccess = "auth"
            , inertiaComponent = Nothing
            , requestContract = Nothing
            , responseContract = Just "ItemsDto"
            }
        rendered = renderRoutesTs [sampleRoute]
    rendered `shouldSatisfy` T.isInfixOf "if (flagKeys?.includes(key))"
    rendered `shouldSatisfy` T.isInfixOf "sp.set(key, String(val));"
    rendered `shouldSatisfy` T.isInfixOf "appendQuery(\"/items\", query, [\"drafts\"])"
