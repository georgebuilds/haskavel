{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

{- |
Module      : Haskavel.Routing
Description : Servant route inventory, typed relative links, WAI mounting, and routes.ts rendering.
License     : MIT

Route metadata extraction, prefix-safe 'MountedWai' sub-application routing,
typed link rendering, and deterministic TypeScript route helper generation.
-}
module Haskavel.Routing (
  MountedWai (..),
  mountWai,
  mountSubApp,
  normalizeMountPrefix,
  validateMountedPrefixes,
  mountedWaiRouteMeta,
  renderRelativeLink,
  ParamMeta (..),
  QueryParamKind (..),
  QueryParamModsKind (..),
  QueryParamMeta (..),
  RouteMeta (..),
  StreamDownload,
  routeUri,
  routeName,
  routeParams,
  HasParamTsType (..),
  HasRouteInventory (..),
  GRouteInventory (..),
  renderRouteTable,
  renderRouteJson,
  renderRoutesTs,
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.Either (isLeft)
import Data.Int (Int64)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (Typeable, typeRep)
import GHC.Generics (C, D, Generic (..), K1 (..), M1 (..), S, Selector (..), (:*:) (..))
import GHC.TypeLits (KnownSymbol, symbolVal)
import Haskavel.Contract (HasContract, ViaContract, contractNameOf, encodePrettySortedJson)
import Haskavel.Extension (MountedWai (..))
import Network.HTTP.Types (methodGet, methodHead)
import Network.URI (uriPath, uriQuery)
import Network.Wai qualified as Wai
import Servant.API (
  Capture,
  HasLink (..),
  Headers,
  NamedRoutes,
  NoContent,
  NoContentVerb,
  QueryFlag,
  QueryParam',
  QueryParams,
  Raw,
  ReflectMethod (..),
  ReqBody,
  Required,
  Verb,
  (:<|>),
  (:>),
 )
import Servant.API.Generic (AsApi)
import Servant.Links (Link, linkURI)
import Servant.Server (HasServer (..))
import Servant.Server.Internal.Delayed (addMethodCheck, runAction)
import Servant.Server.Internal.DelayedIO (delayedFail)
import Servant.Server.Internal.RouteResult (RouteResult (..))
import Servant.Server.Internal.Router (leafRouter)
import Servant.Server.Internal.ServerError (err405)

-- | Normalizes prefix segments by trimming slashes and removing empty segments.
normalizeMountPrefix :: [Text] -> [Text]
normalizeMountPrefix = concatMap (filter (not . T.null) . T.splitOn "/")

-- | Smart constructor guaranteeing normalized prefix segments.
mountWai :: [Text] -> Text -> Wai.Application -> MountedWai
mountWai rawPrefix label app =
  MountedWai
    { mountPrefix = normalizeMountPrefix rawPrefix
    , mountLabel = label
    , mountApp = app
    }

{- | Strips a matched mount prefix safely from both pathInfo and rawPathInfo while
preserving the leading '/' invariant and leaving rawQueryString intact.
-}
stripMountPrefix :: [Text] -> Wai.Request -> Maybe Wai.Request
stripMountPrefix [] _ = Nothing
stripMountPrefix prefix req =
  case stripPrefixList prefix (Wai.pathInfo req) of
    Nothing -> Nothing
    Just restSegs ->
      let rawPrefixBytes :: ByteString
          rawPrefixBytes = "/" <> TE.encodeUtf8 (T.intercalate "/" prefix)
          oldRaw = Wai.rawPathInfo req
          newRaw =
            case BS.stripPrefix rawPrefixBytes oldRaw of
              Just suffix ->
                case BS.uncons suffix of
                  Nothing -> "/"
                  Just (0x2F, _) -> suffix
                  Just _ -> "/" <> suffix
              Nothing ->
                if null restSegs
                  then "/"
                  else "/" <> TE.encodeUtf8 (T.intercalate "/" restSegs)
       in Just req {Wai.pathInfo = restSegs, Wai.rawPathInfo = newRaw}
  where
    stripPrefixList [] ys = Just ys
    stripPrefixList (x : xs) (y : ys)
      | x == y = stripPrefixList xs ys
      | otherwise = Nothing
    stripPrefixList _ [] = Nothing

{- | Composes mounted WAI sub-applications ahead of the primary Servant WAI app.
Longest mount prefixes match first so nested mounts resolve deterministically.
-}
mountSubApp :: [MountedWai] -> Wai.Application -> Wai.Application
mountSubApp mounts primaryApp =
  let normalized =
        [ m {mountPrefix = p}
        | m <- mounts
        , let p = normalizeMountPrefix m.mountPrefix
        , not (null p)
        ]
      ordered = sortOn (\m -> (Down (length m.mountPrefix), m.mountPrefix)) normalized
   in \req respond -> go ordered req respond
  where
    go [] req respond = primaryApp req respond
    go (m : rest) req respond =
      case stripMountPrefix m.mountPrefix req of
        Just subReq -> m.mountApp subReq respond
        Nothing -> go rest req respond

{- | Rejects empty mount prefixes, duplicate mount prefixes, and mounts whose
prefix collides with a declared Servant route prefix.
-}
validateMountedPrefixes :: [MountedWai] -> [RouteMeta] -> Either [Text] ()
validateMountedPrefixes mounts servantRoutes =
  let normalized = [(m.mountLabel, normalizeMountPrefix m.mountPrefix) | m <- mounts]
      emptyErrs =
        [ "MountedWai '" <> lbl <> "' has an empty mountPrefix."
        | (lbl, p) <- normalized
        , null p
        ]
      dupErrs =
        [ "Duplicate MountedWai prefix /" <> T.intercalate "/" p
        | (p, cnt) <-
            Map.toList
              (Map.fromListWith (+) [(p, 1 :: Int) | (_, p) <- normalized, not (null p)])
        , cnt > 1
        ]
      collisionErrs =
        [ "MountedWai '"
            <> lbl
            <> "' at /"
            <> T.intercalate "/" p
            <> " collides with Servant route '"
            <> routeName r
            <> "' ("
            <> routeUri r
            <> ")."
        | (lbl, p) <- normalized
        , not (null p)
        , r <- servantRoutes
        , collidesWithRoute p r.routeSegments
        ]
      allErrs = emptyErrs <> dupErrs <> collisionErrs
   in if null allErrs then Right () else Left allErrs
  where
    collidesWithRoute :: [Text] -> [Either Text ParamMeta] -> Bool
    collidesWithRoute p segs =
      let (leadingLefts, remainder) = span isLeft segs
          leadingStatic = [s | Left s <- leadingLefts]
          hasCaptureAfterLeading = not (null remainder)
       in p `isPrefixOfList` leadingStatic
            || (not (null leadingStatic) && hasCaptureAfterLeading && leadingStatic `isPrefixOfList` p)

    isPrefixOfList [] _ = True
    isPrefixOfList (x : xs) (y : ys) = x == y && isPrefixOfList xs ys
    isPrefixOfList _ [] = False

-- | Formats a Servant Link as an application-relative URL including any encoded query parameters.
renderRelativeLink :: Link -> Text
renderRelativeLink l =
  let u = linkURI l
      p = T.pack (uriPath u)
      q = T.pack (uriQuery u)
      prefixed = if "/" `T.isPrefixOf` p then p else "/" <> p
   in prefixed <> q

-- | Surfaces a MountedWai sub-application inside route:list and route:list --json.
mountedWaiRouteMeta :: MountedWai -> RouteMeta
mountedWaiRouteMeta m =
  let segs = normalizeMountPrefix m.mountPrefix
   in RouteMeta
        { routeMethod = "*"
        , routeSegments = map Left segs
        , routeQueryParams = []
        , routeNameParts = ["mount", m.mountLabel]
        , routeSurface = "wai:mount"
        , routeAccess = "mount:public"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just m.mountLabel
        }

data ParamMeta = ParamMeta
  { paramName :: !Text
  , haskellType :: !Text
  , tsType :: !Text
  }
  deriving stock (Eq, Show)

instance ToJSON ParamMeta where
  toJSON p =
    object
      [ "haskellType" .= p.haskellType
      , "name" .= p.paramName
      , "tsType" .= p.tsType
      ]

data QueryParamKind
  = QuerySingleOptional
  | QuerySingleRequired
  | QueryMulti
  | QueryBooleanFlag
  deriving stock (Eq, Show)

queryParamKindText :: QueryParamKind -> Text
queryParamKindText kind =
  case kind of
    QuerySingleOptional -> "optional"
    QuerySingleRequired -> "required"
    QueryMulti -> "multi"
    QueryBooleanFlag -> "flag"

data QueryParamMeta = QueryParamMeta
  { queryName :: !Text
  , queryHaskellType :: !Text
  , queryTsType :: !Text
  , queryKind :: !QueryParamKind
  }
  deriving stock (Eq, Show)

instance ToJSON QueryParamMeta where
  toJSON q =
    object
      [ "haskellType" .= q.queryHaskellType
      , "kind" .= queryParamKindText q.queryKind
      , "name" .= q.queryName
      , "tsType" .= q.queryTsType
      ]

data RouteMeta = RouteMeta
  { routeMethod :: !Text
  , routeSegments :: ![Either Text ParamMeta]
  , routeQueryParams :: ![QueryParamMeta]
  , routeNameParts :: ![Text]
  , routeSurface :: !Text
  , routeAccess :: !Text
  , inertiaComponent :: !(Maybe Text)
  , requestContract :: !(Maybe Text)
  , responseContract :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

routeUri :: RouteMeta -> Text
routeUri r =
  "/" <> T.intercalate "/" (map (either id (\p -> ":" <> p.paramName)) r.routeSegments)

routeName :: RouteMeta -> Text
routeName r = T.intercalate "." r.routeNameParts

routeParams :: RouteMeta -> [ParamMeta]
routeParams r = [p | Right p <- r.routeSegments]

instance ToJSON RouteMeta where
  toJSON r =
    object
      [ "access" .= r.routeAccess
      , "inertiaComponent" .= r.inertiaComponent
      , "method" .= r.routeMethod
      , "name" .= routeName r
      , "params" .= routeParams r
      , "queryParams" .= r.routeQueryParams
      , "requestContract" .= r.requestContract
      , "responseContract" .= r.responseContract
      , "surface" .= r.routeSurface
      , "uri" .= routeUri r
      ]

class HasParamTsType a where
  paramHaskellType :: Proxy a -> Text
  paramTsType :: Proxy a -> Text

instance {-# OVERLAPPING #-} HasParamTsType Text where
  paramHaskellType _ = "Text"
  paramTsType _ = "string"

instance {-# OVERLAPPING #-} HasParamTsType Int where
  paramHaskellType _ = "Int"
  paramTsType _ = "number"

instance {-# OVERLAPPING #-} HasParamTsType Int64 where
  paramHaskellType _ = "Int64"
  paramTsType _ = "DecimalIntString"

instance {-# OVERLAPPING #-} HasParamTsType Bool where
  paramHaskellType _ = "Bool"
  paramTsType _ = "boolean"

instance {-# OVERLAPPABLE #-} Typeable a => HasParamTsType a where
  paramHaskellType p = T.pack (show (typeRep p))
  paramTsType p = T.pack (show (typeRep p))

-- | Type-level classification of Servant @QueryParam'@ modifier lists into 'QueryParamKind'.
class QueryParamModsKind (mods :: [Type]) where
  queryParamModsKind :: Proxy mods -> QueryParamKind

instance QueryParamModsKind '[] where
  queryParamModsKind _ = QuerySingleOptional

instance {-# OVERLAPPING #-} QueryParamModsKind (Required ': rest) where
  queryParamModsKind _ = QuerySingleRequired

instance {-# OVERLAPPABLE #-} QueryParamModsKind rest => QueryParamModsKind (m ': rest) where
  queryParamModsKind _ = queryParamModsKind (Proxy @rest)

class HasRouteInventory api where
  routeInventory :: Proxy api -> [RouteMeta]

instance (HasRouteInventory a, HasRouteInventory b) => HasRouteInventory (a :<|> b) where
  routeInventory _ = routeInventory (Proxy @a) <> routeInventory (Proxy @b)

instance (KnownSymbol seg, HasRouteInventory sub) => HasRouteInventory (seg :> sub) where
  routeInventory _ =
    [ r {routeSegments = Left (T.pack (symbolVal (Proxy @seg))) : r.routeSegments}
    | r <- routeInventory (Proxy @sub)
    ]

instance
  (KnownSymbol name, HasParamTsType a, HasRouteInventory sub) =>
  HasRouteInventory (Capture name a :> sub)
  where
  routeInventory _ =
    let p =
          ParamMeta (T.pack (symbolVal (Proxy @name))) (paramHaskellType (Proxy @a)) (paramTsType (Proxy @a))
     in [r {routeSegments = Right p : r.routeSegments} | r <- routeInventory (Proxy @sub)]

instance
  (KnownSymbol name, HasParamTsType a, QueryParamModsKind mods, HasRouteInventory sub) =>
  HasRouteInventory (QueryParam' mods name a :> sub)
  where
  routeInventory _ =
    let q =
          QueryParamMeta
            { queryName = T.pack (symbolVal (Proxy @name))
            , queryHaskellType = paramHaskellType (Proxy @a)
            , queryTsType = paramTsType (Proxy @a)
            , queryKind = queryParamModsKind (Proxy @mods)
            }
     in [r {routeQueryParams = q : r.routeQueryParams} | r <- routeInventory (Proxy @sub)]

instance
  (KnownSymbol name, HasParamTsType a, HasRouteInventory sub) =>
  HasRouteInventory (QueryParams name a :> sub)
  where
  routeInventory _ =
    let q =
          QueryParamMeta
            { queryName = T.pack (symbolVal (Proxy @name))
            , queryHaskellType = "[" <> paramHaskellType (Proxy @a) <> "]"
            , queryTsType = "readonly " <> paramTsType (Proxy @a) <> "[]"
            , queryKind = QueryMulti
            }
     in [r {routeQueryParams = q : r.routeQueryParams} | r <- routeInventory (Proxy @sub)]

instance (KnownSymbol name, HasRouteInventory sub) => HasRouteInventory (QueryFlag name :> sub) where
  routeInventory _ =
    let q =
          QueryParamMeta
            { queryName = T.pack (symbolVal (Proxy @name))
            , queryHaskellType = "Bool"
            , queryTsType = "boolean"
            , queryKind = QueryBooleanFlag
            }
     in [r {routeQueryParams = q : r.routeQueryParams} | r <- routeInventory (Proxy @sub)]

instance
  (HasContract req, HasRouteInventory sub) =>
  HasRouteInventory (ReqBody ct (ViaContract req) :> sub)
  where
  routeInventory _ =
    [r {requestContract = Just (contractNameOf (Proxy @req))} | r <- routeInventory (Proxy @sub)]

instance
  (ReflectMethod method, HasContract resp) =>
  HasRouteInventory (Verb method status ct (ViaContract resp))
  where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = TE.decodeUtf8Lenient (reflectMethod (Proxy @method))
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "api:json"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just (contractNameOf (Proxy @resp))
        }
    ]

instance
  (ReflectMethod method, HasContract resp) =>
  HasRouteInventory (Verb method status ct (Headers hdrs (ViaContract resp)))
  where
  routeInventory _ = routeInventory (Proxy @(Verb method status ct (ViaContract resp)))

instance ReflectMethod method => HasRouteInventory (Verb method status ct NoContent) where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = TE.decodeUtf8Lenient (reflectMethod (Proxy @method))
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "api:empty"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just "NoContent"
        }
    ]

instance ReflectMethod method => HasRouteInventory (NoContentVerb method) where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = TE.decodeUtf8Lenient (reflectMethod (Proxy @method))
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "api:empty"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just "NoContent"
        }
    ]

instance HasRouteInventory Raw where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "*"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "wai:raw"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Nothing
        }
    ]

-- | Typed GET/HEAD endpoint returning a streaming Wai.Response without buffering.
data StreamDownload

instance HasLink StreamDownload where
  type MkLink StreamDownload a = a
  toLink toA _ = toA

instance HasRouteInventory StreamDownload where
  routeInventory _ =
    [ RouteMeta
        { routeMethod = "GET"
        , routeSegments = []
        , routeQueryParams = []
        , routeNameParts = []
        , routeSurface = "web:download"
        , routeAccess = "undeclared"
        , inertiaComponent = Nothing
        , requestContract = Nothing
        , responseContract = Just "BinaryStream"
        }
    ]

instance HasServer StreamDownload ctx where
  type ServerT StreamDownload m = m Wai.Response
  hoistServerWithContext _ _ nt action = nt action
  route Proxy _ delayed = leafRouter $ \env req respond ->
    let checked = addMethodCheck delayed (streamMethodGate req)
     in runAction checked env req respond Route
    where
      streamMethodGate r =
        if Wai.requestMethod r `elem` [methodGet, methodHead]
          then pure ()
          else delayedFail err405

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
     in [r {routeNameParts = field : r.routeNameParts} | r <- routeInventory (Proxy @sub)]

renderRouteTable :: [RouteMeta] -> Text
renderRouteTable routes =
  let methodW = maximumWidth 8 (map (.routeMethod) routes)
      uriW = maximumWidth 31 (map routeUri routes)
      nameW = maximumWidth 19 (map routeName routes)
      surfaceW = maximumWidth 14 (map (.routeSurface) routes)
      accessW = maximumWidth 14 (map (.routeAccess) routes)
      header =
        T.justifyLeft methodW ' ' "METHOD"
          <> T.justifyLeft uriW ' ' "URI"
          <> T.justifyLeft nameW ' ' "NAME"
          <> T.justifyLeft surfaceW ' ' "SURFACE"
          <> T.justifyLeft accessW ' ' "ACCESS"
          <> "CONTRACT"
      fmtContract r =
        case (r.inertiaComponent, r.requestContract, r.responseContract) of
          (Just c, _, Just resp) -> c <> " -> " <> resp
          (_, Just req, Just resp) -> req <> " -> " <> resp
          (_, Nothing, Just resp) -> "-> " <> resp
          _ -> ""
      fmtRow r =
        T.justifyLeft methodW ' ' r.routeMethod
          <> T.justifyLeft uriW ' ' (routeUri r)
          <> T.justifyLeft nameW ' ' (routeName r)
          <> T.justifyLeft surfaceW ' ' r.routeSurface
          <> T.justifyLeft accessW ' ' r.routeAccess
          <> fmtContract r
   in T.unlines (header : map fmtRow routes)
  where
    maximumWidth :: Int -> [Text] -> Int
    maximumWidth base = foldl (\acc t -> max acc (T.length t + 2)) base

renderRouteJson :: [RouteMeta] -> LazyByteString
renderRouteJson routes =
  encodePrettySortedJson
    ( object
        [ "routes" .= routes
        , "schemaVersion" .= (1 :: Int)
        ]
    )

data RouteTree
  = TreeLeaf !RouteMeta
  | TreeNode !(Map.Map Text RouteTree)

insertTree :: [Text] -> RouteMeta -> RouteTree -> RouteTree
insertTree [] r _ = TreeLeaf r
insertTree (k : ks) r (TreeNode m) =
  TreeNode
    (Map.insertWith (\_ old -> insertTree ks r old) k (insertTree ks r (TreeNode Map.empty)) m)
insertTree _ _ leaf = leaf

renderRoutesTs :: [RouteMeta] -> Text
renderRoutesTs rawRoutes =
  let routes =
        filter
          ( \r ->
              r.routeSurface /= "wai:mount"
                && r.routeSurface /= "wai:raw"
                && not ("html:" `T.isPrefixOf` r.routeSurface)
                && not (null r.routeNameParts)
          )
          rawRoutes
      builtins = Set.fromList ["string", "number", "boolean"]
      scalars = Set.fromList ["DecimalIntString", "IsoDate", "Rfc3339Utc"]
      extractTypeName t =
        let stripped = maybe t id (T.stripPrefix "readonly " t)
         in maybe stripped id (T.stripSuffix "[]" stripped)
      allReferenced =
        Set.fromList $
          [extractTypeName p.tsType | r <- routes, p <- routeParams r]
            <> [extractTypeName q.queryTsType | r <- routes, q <- r.routeQueryParams]
      scalarImports = Set.toAscList (Set.intersection allReferenced scalars)
      typeImports = Set.toAscList (Set.difference allReferenced (Set.union builtins scalars))
      importLines =
        [ "import type { " <> T.intercalate ", " scalarImports <> " } from \"./scalars\";"
        | not (null scalarImports)
        ]
          <> [ "import type { " <> T.intercalate ", " typeImports <> " } from \"./types\";"
             | not (null typeImports)
             ]
          <> ["" | not (null scalarImports) || not (null typeImports)]
      hasAnyQuery = any (not . null . (.routeQueryParams)) routes
      queryHelperLines =
        if hasAnyQuery
          then
            [ "type QueryValue = string | number | boolean | readonly (string | number | boolean)[] | undefined;"
            , ""
            , "function appendQuery("
            , "  base: string,"
            , "  query?: Readonly<Record<string, QueryValue>>,"
            , "  flagKeys?: readonly string[],"
            , "): string {"
            , "  if (!query) {"
            , "    return base;"
            , "  }"
            , "  const sp = new URLSearchParams();"
            , "  for (const [key, val] of Object.entries(query)) {"
            , "    if (val === undefined) {"
            , "      continue;"
            , "    }"
            , "    if (Array.isArray(val)) {"
            , "      for (const item of val) {"
            , "        sp.append(key, String(item));"
            , "      }"
            , "    } else if (typeof val === \"boolean\") {"
            , "      if (flagKeys?.includes(key)) {"
            , "        if (val) {"
            , "          sp.set(key, \"true\");"
            , "        }"
            , "      } else {"
            , "        sp.set(key, String(val));"
            , "      }"
            , "    } else {"
            , "      sp.set(key, String(val));"
            , "    }"
            , "  }"
            , "  const qs = sp.toString();"
            , "  return qs.length > 0 ? `${base}?${qs}` : base;"
            , "}"
            , ""
            ]
          else []
      tree = foldr (\r acc -> insertTree r.routeNameParts r acc) (TreeNode Map.empty) routes
      renderNode indent (TreeNode m) =
        let pad = T.replicate indent " "
            entries = [pad <> k <> ": " <> renderChild (indent + 2) v <> "," | (k, v) <- Map.toAscList m]
         in "{\n" <> T.unlines entries <> T.replicate (indent - 2) " " <> "}"
      renderNode _ (TreeLeaf r) = renderLeaf r
      renderChild _ (TreeLeaf r) = renderLeaf r
      renderChild indent node = renderNode indent node
      renderQueryField q =
        let opt =
              case q.queryKind of
                QuerySingleRequired -> ""
                _ -> "?"
         in "readonly " <> q.queryName <> opt <> ": " <> q.queryTsType
      renderLeaf r =
        let mLower = T.toLower r.routeMethod
            ps = routeParams r
            qs = r.routeQueryParams
            anyReqQuery = any (\q -> q.queryKind == QuerySingleRequired) qs
            paramsPart =
              if null ps
                then Nothing
                else
                  Just
                    ( "params: { "
                        <> T.intercalate "; " ["readonly " <> p.paramName <> ": " <> p.tsType | p <- ps]
                        <> " }"
                    )
            queryPart =
              if null qs
                then Nothing
                else
                  Just
                    ( "query"
                        <> (if anyReqQuery then "" else "?")
                        <> ": { "
                        <> T.intercalate "; " (map renderQueryField qs)
                        <> " }"
                    )
            argList = [x | Just x <- [paramsPart, queryPart]]
            paramSig = "(" <> T.intercalate ", " argList <> ")"
            baseUrlExpr =
              if null ps
                then "\"" <> routeUri r <> "\""
                else
                  "`/"
                    <> T.intercalate
                      "/"
                      ( map
                          (either id (\p -> "${encodeURIComponent(String(params." <> p.paramName <> "))}"))
                          r.routeSegments
                      )
                    <> "`"
            flagNames = [q.queryName | q <- qs, q.queryKind == QueryBooleanFlag]
            urlExpr =
              if null qs
                then baseUrlExpr
                else
                  if null flagNames
                    then "appendQuery(" <> baseUrlExpr <> ", query)"
                    else
                      "appendQuery("
                        <> baseUrlExpr
                        <> ", query, ["
                        <> T.intercalate ", " ["\"" <> n <> "\"" | n <- flagNames]
                        <> "])"
         in paramSig
              <> ": RouteTarget<\""
              <> mLower
              <> "\"> => ({ method: \""
              <> mLower
              <> "\", url: "
              <> urlExpr
              <> " })"
   in T.unlines $
        [ "// Generated in resources/js/generated/routes.ts by `haskavel contract:generate`"
        , "// DO NOT EDIT MANUALLY. Source of truth: Routes.Web and Routes.Api."
        ]
          <> importLines
          <> [ "export interface RouteTarget<M extends \"get\" | \"post\" | \"put\" | \"patch\" | \"delete\"> {"
             , "  readonly method: M;"
             , "  readonly url: string;"
             , "}"
             , ""
             ]
          <> queryHelperLines
          <> [ "export const routes = " <> renderNode 2 tree <> " as const;"
             ]
