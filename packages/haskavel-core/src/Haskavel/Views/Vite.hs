module Haskavel.Views.Vite (
  ViteMode (..),
  ViteConfig (..),
  ViteManifestEntry (..),
  ViteManifest (..),
  ViteManifestError (..),
  defaultDevViteConfig,
  defaultProdViteConfig,
  loadViteManifest,
  resolveViteRuntime,
  assetVersionFromManifest,
  renderViteTags,
  viteStaticAssetsMount,
) where

import Control.Exception (IOException, try)
import Crypto.Hash (SHA256 (..), hashWith)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Extension (MountedWai (..))
import Network.HTTP.Types (
  hContentLength,
  hContentType,
  methodGet,
  methodHead,
  status200,
  status404,
  status405,
 )
import Network.Wai qualified as Wai
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist)
import System.FilePath (addTrailingPathSeparator, takeExtension, (</>))
import Text.Blaze.Html (Html)
import Text.Blaze.Html5 qualified as H
import Text.Blaze.Html5.Attributes qualified as A

data ViteMode
  = ViteDev !Text
  | ViteProd !FilePath
  deriving stock (Eq, Show)

data ViteConfig = ViteConfig
  { viteMode :: !ViteMode
  , viteBuildDir :: !FilePath
  , vitePublicBase :: !Text
  , viteEntry :: !Text
  }
  deriving stock (Eq, Show)

data ViteManifestEntry = ViteManifestEntry
  { entryFile :: !Text
  , entryCss :: ![Text]
  , entryImports :: ![Text]
  , entryIsEntry :: !Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ViteManifestEntry where
  parseJSON = withObject "ViteManifestEntry" $ \obj ->
    ViteManifestEntry
      <$> obj .: "file"
      <*> (fromMaybe [] <$> obj .:? "css")
      <*> (fromMaybe [] <$> obj .:? "imports")
      <*> (fromMaybe False <$> obj .:? "isEntry")

data ViteManifest = ViteManifest
  { manifestEntries :: !(Map Text ViteManifestEntry)
  , manifestRawSha256 :: !Text
  }
  deriving stock (Eq, Show)

data ViteManifestError
  = ViteManifestMissing !FilePath
  | ViteManifestInvalidJson !FilePath !Text
  | ViteManifestMissingEntry !FilePath !Text
  deriving stock (Eq, Show)

defaultDevViteConfig :: ViteConfig
defaultDevViteConfig =
  ViteConfig
    { viteMode = ViteDev "http://127.0.0.1:5173"
    , viteBuildDir = "public/build"
    , vitePublicBase = "/build"
    , viteEntry = "resources/js/app.ts"
    }

defaultProdViteConfig :: ViteConfig
defaultProdViteConfig =
  ViteConfig
    { viteMode = ViteProd "public/build/manifest.json"
    , viteBuildDir = "public/build"
    , vitePublicBase = "/build"
    , viteEntry = "resources/js/app.ts"
    }

sha256HexLower :: ByteString -> Text
sha256HexLower raw =
  let digest = hashWith SHA256 raw
   in T.toLower (TE.decodeUtf8Lenient (convertToBase Base16 digest))

{- | Reads and parses a Vite manifest file strictly, validating that the configured
entry key exists so production startup fails fast with a clear diagnostic.
-}
loadViteManifest :: FilePath -> Text -> IO (Either ViteManifestError ViteManifest)
loadViteManifest manifestPath entryKey = do
  exists <- doesFileExist manifestPath
  if not exists
    then pure (Left (ViteManifestMissing manifestPath))
    else do
      rawRes <- try @IOException (BS.readFile manifestPath)
      case rawRes of
        Left _ -> pure (Left (ViteManifestMissing manifestPath))
        Right rawBytes ->
          case eitherDecodeStrict' @(Map Text ViteManifestEntry) rawBytes of
            Left err -> pure (Left (ViteManifestInvalidJson manifestPath (T.pack err)))
            Right entries ->
              if Map.member entryKey entries
                then
                  pure $
                    Right
                      ViteManifest
                        { manifestEntries = entries
                        , manifestRawSha256 = sha256HexLower rawBytes
                        }
                else pure (Left (ViteManifestMissingEntry manifestPath entryKey))

resolveViteRuntime :: ViteConfig -> IO (Either ViteManifestError (Maybe ViteManifest))
resolveViteRuntime cfg =
  case cfg.viteMode of
    ViteDev _ -> pure (Right Nothing)
    ViteProd manifestPath -> fmap Just <$> loadViteManifest manifestPath cfg.viteEntry

{- | Deterministic 16-hex-char asset version token derived from the raw SHA-256
digest of the production manifest.json bytes.
-}
assetVersionFromManifest :: ViteManifest -> Text
assetVersionFromManifest manifest =
  "vite-" <> T.take 16 manifest.manifestRawSha256

{- | Renders HTML head asset tags for either Vite dev HMR or a production Vite 6
manifest (deduplicated CSS links, modulepreload links, and the entry module script).
-}
renderViteTags :: ViteConfig -> Maybe ViteManifest -> Html
renderViteTags cfg mManifest =
  case cfg.viteMode of
    ViteDev origin ->
      let base = T.dropWhileEnd (== '/') origin
          entryPath = T.dropWhile (== '/') cfg.viteEntry
       in do
            H.script H.! A.type_ "module" H.! A.src (H.toValue (base <> "/@vite/client")) $ mempty
            H.script H.! A.type_ "module" H.! A.src (H.toValue (base <> "/" <> entryPath)) $ mempty
    ViteProd _ ->
      case mManifest >>= \m -> Map.lookup cfg.viteEntry m.manifestEntries >>= \e -> Just (m, e) of
        Nothing -> mempty
        Just (manifest, rootEntry) ->
          let importedEntries = collectImportedEntries manifest rootEntry.entryImports
              cssFiles =
                dedupOrder (rootEntry.entryCss <> concatMap (.entryCss) importedEntries)
              preloadFiles =
                dedupOrder [imp.entryFile | imp <- importedEntries, imp.entryFile /= rootEntry.entryFile]
              publicBase = T.dropWhileEnd (== '/') cfg.vitePublicBase
              assetHref rel = publicBase <> "/" <> T.dropWhile (== '/') rel
           in do
                mapM_
                  (\css -> H.link H.! A.rel "stylesheet" H.! A.href (H.toValue (assetHref css)))
                  cssFiles
                mapM_
                  (\js -> H.link H.! A.rel "modulepreload" H.! A.href (H.toValue (assetHref js)))
                  preloadFiles
                H.script H.! A.type_ "module" H.! A.src (H.toValue (assetHref rootEntry.entryFile)) $ mempty

collectImportedEntries :: ViteManifest -> [Text] -> [ViteManifestEntry]
collectImportedEntries manifest initialKeys =
  reverse (snd (go Set.empty [] initialKeys))
  where
    go :: Set Text -> [ViteManifestEntry] -> [Text] -> (Set Text, [ViteManifestEntry])
    go visited acc [] = (visited, acc)
    go visited acc (k : ks)
      | Set.member k visited = go visited acc ks
      | otherwise =
          let visited' = Set.insert k visited
           in case Map.lookup k manifest.manifestEntries of
                Nothing -> go visited' acc ks
                Just entry ->
                  let (visited'', acc') = go visited' (entry : acc) entry.entryImports
                   in go visited'' acc' ks

dedupOrder :: Ord a => [a] -> [a]
dedupOrder = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

{- | Mounts a Vite production build directory at /build via MountedWai with
method restriction, manifest hiding, path traversal guards, symlink escape
rejection, accurate Content-Type headers, and immutable asset caching.
-}
viteStaticAssetsMount :: FilePath -> MountedWai
viteStaticAssetsMount buildDir =
  MountedWai
    { mountPrefix = ["build"]
    , mountLabel = "vite-assets"
    , mountApp = serveViteAsset
    }
  where
    serveViteAsset :: Wai.Application
    serveViteAsset req respond = do
      let method = Wai.requestMethod req
      if method /= methodGet && method /= methodHead
        then
          respond $
            Wai.responseLBS
              status405
              [ ("Allow", "GET, HEAD")
              , (hContentType, "text/plain; charset=utf-8")
              ]
              "Method Not Allowed"
        else do
          let segs = Wai.pathInfo req
              rawPath = Wai.rawPathInfo req
          if not (isSafeAssetRequest rawPath segs)
            then respond notFoundResp
            else do
              rootExists <- doesDirectoryExist buildDir
              if not rootExists
                then respond notFoundResp
                else do
                  canonRootRes <- try @IOException (canonicalizePath buildDir)
                  case canonRootRes of
                    Left _ -> respond notFoundResp
                    Right canonRoot -> do
                      let candidate = foldl (</>) canonRoot (map T.unpack segs)
                      fileExists <- doesFileExist candidate
                      if not fileExists
                        then respond notFoundResp
                        else do
                          canonTargetRes <- try @IOException (canonicalizePath candidate)
                          case canonTargetRes of
                            Left _ -> respond notFoundResp
                            Right canonTarget
                              | not (isWithinRoot canonRoot canonTarget) -> respond notFoundResp
                              | otherwise -> do
                                  bytesRes <- try @IOException (BS.readFile canonTarget)
                                  case bytesRes of
                                    Left _ -> respond notFoundResp
                                    Right bytes -> do
                                      let mime = mimeTypeForPath canonTarget
                                          cacheControl =
                                            case segs of
                                              ("assets" : _) -> "public, max-age=31536000, immutable"
                                              _ -> "public, max-age=3600"
                                          hdrs =
                                            [ (hContentType, mime)
                                            , ("Cache-Control", cacheControl)
                                            , ("X-Content-Type-Options", "nosniff")
                                            , (hContentLength, BS8.pack (show (BS.length bytes)))
                                            ]
                                          body =
                                            if method == methodHead
                                              then LBS.empty
                                              else LBS.fromStrict bytes
                                      respond (Wai.responseLBS status200 hdrs body)

    notFoundResp :: Wai.Response
    notFoundResp =
      Wai.responseLBS
        status404
        [(hContentType, "text/plain; charset=utf-8")]
        "Not Found"

isSafeAssetRequest :: ByteString -> [Text] -> Bool
isSafeAssetRequest rawPath segs =
  let lowerRaw = BS8.map toLower rawPath
      hasUnsafeRaw =
        ".." `BS.isInfixOf` lowerRaw
          || "\0" `BS.isInfixOf` lowerRaw
          || "%2e" `BS.isInfixOf` lowerRaw
          || "%00" `BS.isInfixOf` lowerRaw
          || "%5c" `BS.isInfixOf` lowerRaw
          || "\\" `BS.isInfixOf` lowerRaw
      isSafeSegment s =
        not (T.null s)
          && s /= "."
          && s /= ".."
          && not (T.any (\c -> c == '/' || c == '\\' || c == '\0') s)
      isManifestPath =
        any (\s -> T.toLower s == "manifest.json") segs
          || any (\s -> T.toLower s == ".vite") segs
   in not (null segs)
        && not hasUnsafeRaw
        && all isSafeSegment segs
        && not isManifestPath

isWithinRoot :: FilePath -> FilePath -> Bool
isWithinRoot canonRoot canonTarget =
  let prefix = addTrailingPathSeparator canonRoot
   in prefix `isPrefixOf` canonTarget && canonTarget /= canonRoot

mimeTypeForPath :: FilePath -> ByteString
mimeTypeForPath path =
  case map toLower (takeExtension path) of
    ".js" -> "application/javascript; charset=utf-8"
    ".mjs" -> "application/javascript; charset=utf-8"
    ".css" -> "text/css; charset=utf-8"
    ".map" -> "application/json; charset=utf-8"
    ".json" -> "application/json; charset=utf-8"
    ".svg" -> "image/svg+xml"
    ".png" -> "image/png"
    ".jpg" -> "image/jpeg"
    ".jpeg" -> "image/jpeg"
    ".webp" -> "image/webp"
    ".ico" -> "image/x-icon"
    ".woff2" -> "font/woff2"
    ".woff" -> "font/woff"
    _ -> "application/octet-stream"
