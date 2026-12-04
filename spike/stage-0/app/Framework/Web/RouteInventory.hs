{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Framework.Web.RouteInventory
  ( ParamMeta (..), RouteMeta (..), HasParamTsType (..), HasRouteInventory (..)
  , renderRouteTable, renderRouteJson, renderRoutesTs
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy (LazyByteString)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (Typeable, typeRep)
import Framework.Contract (HasContract, ViaContract, contractNameOf)
import Framework.Web.Inertia (BrowserDelete, BrowserForm, InertiaGet)
import GHC.Generics (C, D, Generic (..), K1 (..), M1 (..), S, Selector (..), (:*:) (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Servant.API (Capture, NamedRoutes, ReflectMethod (..), ReqBody, Verb, (:>))
import Servant.API.Generic (AsApi)

data ParamMeta = ParamMeta { paramName :: Text, haskellType :: Text, tsType :: Text }
  deriving stock (Eq, Show)

instance ToJSON ParamMeta where
  toJSON p = object ["name" .= p.paramName, "haskellType" .= p.haskellType, "tsType" .= p.tsType]

data RouteMeta = RouteMeta
  { routeMethod :: Text, routeSegments :: [Either Text ParamMeta], routeNameParts :: [Text]
  , routeSurface :: Text, inertiaComponent :: Maybe Text, requestContract :: Maybe Text, responseContract :: Maybe Text
  } deriving stock (Eq, Show)

routeUri :: RouteMeta -> Text
routeUri r = "/" <> T.intercalate "/" (map (either id (\p -> ":" <> p.paramName)) r.routeSegments)

routeName :: RouteMeta -> Text
routeName r = T.intercalate "." r.routeNameParts

routeParams :: RouteMeta -> [ParamMeta]
routeParams r = [p | Right p <- r.routeSegments]

instance ToJSON RouteMeta where
  toJSON r = object
    [ "method" .= r.routeMethod, "uri" .= routeUri r, "name" .= routeName r
    , "surface" .= r.routeSurface, "params" .= routeParams r
    , "inertiaComponent" .= r.inertiaComponent, "requestContract" .= r.requestContract, "responseContract" .= r.responseContract
    ]

class HasParamTsType a where
  paramHaskellType :: Proxy a -> Text
  paramTsType :: Proxy a -> Text

instance {-# OVERLAPPING #-} HasParamTsType Text where
  paramHaskellType _ = "Text"
  paramTsType _ = "string"

instance {-# OVERLAPPING #-} HasParamTsType Int64 where
  paramHaskellType _ = "Int64"
  paramTsType _ = "DecimalIntString"

instance {-# OVERLAPPABLE #-} Typeable a => HasParamTsType a where
  paramHaskellType p = T.pack (show (typeRep p))
  paramTsType p = T.pack (show (typeRep p))

class HasRouteInventory api where
  routeInventory :: Proxy api -> [RouteMeta]

instance (KnownSymbol seg, HasRouteInventory sub) => HasRouteInventory (seg :> sub) where
  routeInventory _ = [r { routeSegments = Left (T.pack (symbolVal (Proxy @seg))) : r.routeSegments } | r <- routeInventory (Proxy @sub)]

instance (KnownSymbol name, HasParamTsType a, HasRouteInventory sub) => HasRouteInventory (Capture name a :> sub) where
  routeInventory _ =
    let p = ParamMeta (T.pack (symbolVal (Proxy @name))) (paramHaskellType (Proxy @a)) (paramTsType (Proxy @a))
     in [r { routeSegments = Right p : r.routeSegments } | r <- routeInventory (Proxy @sub)]

instance (HasContract req, HasRouteInventory sub) => HasRouteInventory (ReqBody ct (ViaContract req) :> sub) where
  routeInventory _ = [r { requestContract = Just (contractNameOf (Proxy @req)) } | r <- routeInventory (Proxy @sub)]

instance (KnownSymbol pageId, HasContract props) => HasRouteInventory (InertiaGet pageId props) where
  routeInventory _ = [RouteMeta "GET" [] [] "inertia:page" (Just (T.pack (symbolVal (Proxy @pageId)))) Nothing (Just (contractNameOf (Proxy @props)))]

instance (ReflectMethod method, HasContract req) => HasRouteInventory (BrowserForm method req) where
  routeInventory _ = [RouteMeta (TE.decodeUtf8Lenient (reflectMethod (Proxy @method))) [] [] "web:redirect" Nothing (Just (contractNameOf (Proxy @req))) (Just "303")]

instance HasRouteInventory BrowserDelete where
  routeInventory _ = [RouteMeta "DELETE" [] [] "web:redirect" Nothing Nothing (Just "303")]

instance (ReflectMethod method, HasContract resp) => HasRouteInventory (Verb method status ct (ViaContract resp)) where
  routeInventory _ = [RouteMeta (TE.decodeUtf8Lenient (reflectMethod (Proxy @method))) [] [] "api:json" Nothing Nothing (Just (contractNameOf (Proxy @resp)))]

instance GRouteInventory (Rep (routes AsApi)) => HasRouteInventory (NamedRoutes routes) where
  routeInventory _ = gRouteInventory (Proxy @(Rep (routes AsApi)))

class GRouteInventory f where
  gRouteInventory :: Proxy f -> [RouteMeta]

instance GRouteInventory f => GRouteInventory (M1 D c f) where
  gRouteInventory _ = gRouteInventory (Proxy @f)

instance GRouteInventory f => GRouteInventory (M1 C c f) where
  gRouteInventory _ = gRouteInventory (Proxy @f)

instance (GRouteInventory a, GRouteInventory b) => GRouteInventory (a :*: b) where
  gRouteInventory _ = gRouteInventory (Proxy @a) <> gRouteInventory (Proxy @b)

instance (Selector s, HasRouteInventory sub) => GRouteInventory (M1 S s (K1 i sub)) where
  gRouteInventory _ =
    let field = T.pack (selName (undefined :: M1 S s (K1 i sub) p))
     in [r { routeNameParts = field : r.routeNameParts } | r <- routeInventory (Proxy @sub)]

renderRouteTable :: [RouteMeta] -> Text
renderRouteTable routes = T.unlines ("METHOD  URI                            NAME             SURFACE       CONTRACT" : map fmtRow routes)
  where
    fmtContract r = case (r.inertiaComponent, r.requestContract, r.responseContract) of
      (Just c, _, Just resp)   -> c <> " -> " <> resp
      (_, Just req, Just resp) -> req <> " -> " <> resp
      (_, Nothing, Just resp)  -> "-> " <> resp
      _                        -> ""
    fmtRow r = T.justifyLeft 8 ' ' r.routeMethod <> T.justifyLeft 31 ' ' (routeUri r) <> T.justifyLeft 17 ' ' (routeName r) <> T.justifyLeft 14 ' ' r.routeSurface <> fmtContract r

renderRouteJson :: [RouteMeta] -> LazyByteString
renderRouteJson routes = Aeson.encode (object ["schemaVersion" .= (1 :: Int), "routes" .= routes])

data RouteTree = TreeLeaf RouteMeta | TreeNode (Map.Map Text RouteTree)

insertTree :: [Text] -> RouteMeta -> RouteTree -> RouteTree
insertTree [] r _ = TreeLeaf r
insertTree (k : ks) r (TreeNode m) = TreeNode (Map.insertWith (\_ old -> insertTree ks r old) k (insertTree ks r (TreeNode Map.empty)) m)
insertTree _ _ leaf = leaf

renderRoutesTs :: [RouteMeta] -> Text
renderRoutesTs routes =
  let builtins = Set.fromList ["string", "number", "boolean", "DecimalIntString"]
      imports = Set.toAscList $ Set.fromList [p.tsType | r <- routes, p <- routeParams r, not (Set.member p.tsType builtins)]
      importLine = if null imports then [] else ["import type { " <> T.intercalate ", " imports <> " } from \"./types\";", ""]
      tree = foldr (\r acc -> insertTree r.routeNameParts r acc) (TreeNode Map.empty) routes
      renderNode indent (TreeNode m) =
        let pad = T.replicate indent " "
            entries = [pad <> k <> ": " <> renderChild (indent + 2) v <> "," | (k, v) <- Map.toAscList m]
         in "{\n" <> T.unlines entries <> T.replicate (indent - 2) " " <> "}"
      renderNode _ (TreeLeaf r) = renderLeaf r
      renderChild _ (TreeLeaf r) = renderLeaf r
      renderChild indent node = renderNode indent node
      renderLeaf r =
        let mLower = T.toLower r.routeMethod
            ps = routeParams r
            paramSig = if null ps then "()" else "(params: { " <> T.intercalate "; " ["readonly " <> p.paramName <> ": " <> p.tsType | p <- ps] <> " })"
            urlExpr = if null ps then "\"" <> routeUri r <> "\"" else "`/" <> T.intercalate "/" (map (either id (\p -> "${encodeURIComponent(params." <> p.paramName <> ")}")) r.routeSegments) <> "`"
         in paramSig <> ": RouteTarget<\"" <> mLower <> "\"> => ({ method: \"" <> mLower <> "\", url: " <> urlExpr <> " })"
   in T.unlines $
        [ "// Generated in resources/js/generated/routes.ts by `cabal run contract-gen`"
        , "// DO NOT EDIT MANUALLY. Source of truth: Routes.Web and Routes.Api."
        ] <> importLine <>
        [ "export interface RouteTarget<M extends \"get\" | \"post\" | \"put\" | \"patch\" | \"delete\"> {"
        , "  readonly method: M;"
        , "  readonly url: string;"
        , "}"
        , ""
        , "export const routes = " <> renderNode 2 tree <> " as const;"
        ]
