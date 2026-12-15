{- |
Module      : Haskavel.Web.Static
Description : Confined static file serving with ETag, 304, and RFC 9110 byte ranges.
License     : MIT

Serves files from a confined root with:

* strict percent-decoding and @.@ / @..@ / backslash / NUL / control rejection;
* symlink and special-file rejection at every path segment;
* dotfile and caller-supplied path denials;
* @GET@ and @HEAD@ only;
* weak metadata ETags or strong streaming SHA-256 ETags;
* @If-None-Match@ weak comparison (@304 Not Modified@) and @If-Range@ strong
  comparison;
* RFC 9110 single-range @206 Partial Content@ responses, @416@ with
  @Content-Range: bytes *\/total@, and @200@ fallback for multi-range or unknown
  units;
* ordered @Cache-Control@ rules and MIME overrides.

All response bodies stream in bounded chunks. Missing files and directories pass
through when the middleware is in fallthrough mode; traversal and symlink
attempts are rejected with @404@.
-}
module Haskavel.Web.Static (
  -- * Configuration
  StaticConfig (..),
  EtagMode (..),
  CacheRule,
  cacheRulePrefix,
  cacheRuleExtension,
  cacheRuleContentTypePrefix,
  cacheRuleCustom,
  defaultStaticCacheControl,
  defaultStaticConfig,
  StaticConfigError (..),
  renderStaticConfigError,
  StaticServer,
  mkStaticServer,

  -- * Serving
  staticHandler,
  staticMiddleware,
  staticMiddlewareWithFallthrough,
  tryServeStatic,
  mimeTypeForPath,

  -- * ETags
  makeWeakEtag,
  makeStrongEtag,
  etagMatchesIfNoneMatch,
  etagMatchesIfRange,

  -- * RFC 9110 byte ranges
  RangeSpec (..),
  RangeParseResult (..),
  ResolvedRange (..),
  parseSingleRange,
  resolveByteRange,
  contentRangeHeader,
  unsatisfiableContentRange,
) where

import Control.Exception (IOException, bracket, onException, try)
import Control.Monad (unless, when)
import Crypto.Hash (Context, SHA256 (..), hashFinalize, hashInit, hashUpdate)
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Network.HTTP.Types (
  ResponseHeaders,
  Status,
  hAcceptRanges,
  hAllow,
  hCacheControl,
  hContentLength,
  hContentRange,
  hContentType,
  hIfNoneMatch,
  hIfRange,
  hRange,
  methodGet,
  methodHead,
  status200,
  status206,
  status304,
  status404,
  status405,
  status416,
 )
import Network.Mime (defaultMimeLookup)
import Network.Wai qualified as Wai
import Numeric (showHex)
import System.Directory (canonicalizePath, makeAbsolute)
import System.FilePath (takeFileName, (</>))
import System.IO (Handle, SeekMode (..), hClose, hSeek)
import System.IO.Error (eofErrorType, isDoesNotExistError, isPermissionError, mkIOError)
import System.Posix.Files (
  FileStatus,
  fileID,
  fileSize,
  getSymbolicLinkStatus,
  isDirectory,
  isRegularFile,
  isSymbolicLink,
  modificationTimeHiRes,
 )
import System.Posix.IO (
  OpenFileFlags (nofollow),
  OpenMode (ReadOnly),
  closeFd,
  defaultFileFlags,
  fdToHandle,
  openFd,
 )

-- | Entity-tag strategy.
data EtagMode
  = EtagWeak
  | EtagStrong
  | EtagDisabled
  deriving stock (Eq, Show)

-- | Default @Cache-Control@ value when no rule matches.
defaultStaticCacheControl :: ByteString
defaultStaticCacheControl = "public, max-age=0, must-revalidate"

-- | Ordered cache rule: the first matching rule supplies @Cache-Control@.
data CacheRule = CacheRule
  { cacheRuleMatch :: Text -> ByteString -> Bool
  , cacheRuleValue :: ByteString
  }

-- | Per-request static server configuration.
data StaticConfig = StaticConfig
  { staticRoot :: !FilePath
  , staticUrlPrefix :: ![Text]
  , staticEtagMode :: !EtagMode
  , staticCacheRules :: ![CacheRule]
  , staticDefaultCacheControl :: !(Maybe ByteString)
  , staticMimeOverrides :: ![(Text, ByteString)]
  , staticDenyDotfiles :: !Bool
  , staticDenyPath :: !(Text -> Bool)
  , staticChunkSize :: !Int
  }

-- | Safe defaults rooted at the supplied directory, served at the URL root.
defaultStaticConfig :: FilePath -> StaticConfig
defaultStaticConfig root =
  StaticConfig
    { staticRoot = root
    , staticUrlPrefix = []
    , staticEtagMode = EtagWeak
    , staticCacheRules = []
    , staticDefaultCacheControl = Just defaultStaticCacheControl
    , staticMimeOverrides = []
    , staticDenyDotfiles = True
    , staticDenyPath = const False
    , staticChunkSize = 65_536
    }

-- | Configuration validation failures returned by 'mkStaticServer'.
data StaticConfigError
  = -- | Empty root or a root containing NUL.
    StaticConfigInvalidRoot
  | -- | Non-positive 'staticChunkSize'.
    StaticConfigInvalidChunkSize
  | -- | CR, LF, NUL, or another control byte in a configured header value.
    StaticConfigUnsafeHeaderValue !Text
  deriving stock (Eq, Show)

-- | User-facing text for a 'StaticConfigError'.
renderStaticConfigError :: StaticConfigError -> Text
renderStaticConfigError err =
  case err of
    StaticConfigInvalidRoot ->
      "Static root must be a non-empty path without NUL bytes."
    StaticConfigInvalidChunkSize ->
      "Static chunk size must be positive."
    StaticConfigUnsafeHeaderValue label ->
      "Static configuration contains unsafe control characters in " <> label <> "."

-- | Validated server with a canonical absolute root.
data StaticServer = StaticServer
  { serverConfig :: !StaticConfig
  , serverRoot :: !FilePath
  }

{- | Validates header values, chunk size, and root, then canonicalizes the root
when it exists. A missing root is tolerated and produces @404@ responses until
the directory appears.
-}
mkStaticServer :: StaticConfig -> IO (Either StaticConfigError StaticServer)
mkStaticServer cfg =
  case validateConfig cfg of
    Left err -> pure (Left err)
    Right () -> do
      absolute <- makeAbsolute (T.unpack (T.strip (T.pack cfg.staticRoot)))
      canonical <- try @IOException (canonicalizePath absolute)
      pure
        ( Right
            StaticServer
              { serverConfig = cfg
              , serverRoot = either (const absolute) id canonical
              }
        )

validateConfig :: StaticConfig -> Either StaticConfigError ()
validateConfig cfg = do
  let root = T.strip (T.pack cfg.staticRoot)
  if T.null root || T.any (== '\0') root
    then Left StaticConfigInvalidRoot
    else Right ()
  if cfg.staticChunkSize <= 0
    then Left StaticConfigInvalidChunkSize
    else Right ()
  case cfg.staticDefaultCacheControl of
    Nothing -> Right ()
    Just value ->
      if safeHeaderValue value
        then Right ()
        else Left (StaticConfigUnsafeHeaderValue "staticDefaultCacheControl")
  unless (all (safeHeaderValue . (\rule -> rule.cacheRuleValue)) cfg.staticCacheRules) $
    Left (StaticConfigUnsafeHeaderValue "staticCacheRules")
  unless (all (safeHeaderValue . snd) cfg.staticMimeOverrides) $
    Left (StaticConfigUnsafeHeaderValue "staticMimeOverrides")

-- * Cache rules

-- | Matches relative paths beginning with the supplied prefix.
cacheRulePrefix :: Text -> ByteString -> CacheRule
cacheRulePrefix rawPrefix value =
  let prefix = T.dropWhile (== '/') (T.strip rawPrefix)
   in CacheRule
        { cacheRuleMatch = \relPath _ -> T.null prefix || prefix `T.isPrefixOf` relPath
        , cacheRuleValue = value
        }

-- | Matches a case-insensitive file extension, with or without a leading dot.
cacheRuleExtension :: Text -> ByteString -> CacheRule
cacheRuleExtension rawExtension value =
  let extension = normalizeExtension rawExtension
   in CacheRule
        { cacheRuleMatch = \relPath _ -> extensionOfPath relPath == Just extension
        , cacheRuleValue = value
        }

-- | Matches resolved content types beginning with the supplied prefix.
cacheRuleContentTypePrefix :: Text -> ByteString -> CacheRule
cacheRuleContentTypePrefix rawPrefix value =
  let prefix = asciiLower (TE.encodeUtf8 (T.strip rawPrefix))
   in CacheRule
        { cacheRuleMatch = \_ contentType -> prefix `BS.isPrefixOf` asciiLower contentType
        , cacheRuleValue = value
        }

-- | Matches using an arbitrary predicate over the relative path and content type.
cacheRuleCustom :: (Text -> ByteString -> Bool) -> ByteString -> CacheRule
cacheRuleCustom predicate value =
  CacheRule
    { cacheRuleMatch = predicate
    , cacheRuleValue = value
    }

resolveCacheControl :: StaticConfig -> Text -> ByteString -> Maybe ByteString
resolveCacheControl cfg relPath contentType =
  case mapMaybe matchRule cfg.staticCacheRules of
    (value : _) -> Just value
    [] -> cfg.staticDefaultCacheControl
  where
    matchRule rule =
      if rule.cacheRuleMatch relPath contentType
        then Just rule.cacheRuleValue
        else Nothing

-- * MIME types

builtinMimeTypes :: Map Text ByteString
builtinMimeTypes =
  Map.fromList
    [ ("html", "text/html; charset=utf-8")
    , ("htm", "text/html; charset=utf-8")
    , ("css", "text/css; charset=utf-8")
    , ("js", "text/javascript; charset=utf-8")
    , ("mjs", "text/javascript; charset=utf-8")
    , ("cjs", "text/javascript; charset=utf-8")
    , ("json", "application/json; charset=utf-8")
    , ("map", "application/json; charset=utf-8")
    , ("webmanifest", "application/manifest+json; charset=utf-8")
    , ("wasm", "application/wasm")
    , ("xml", "application/xml; charset=utf-8")
    , ("txt", "text/plain; charset=utf-8")
    , ("md", "text/markdown; charset=utf-8")
    , ("csv", "text/csv; charset=utf-8")
    , ("vtt", "text/vtt; charset=utf-8")
    , ("ics", "text/calendar; charset=utf-8")
    , ("pdf", "application/pdf")
    , ("png", "image/png")
    , ("jpg", "image/jpeg")
    , ("jpeg", "image/jpeg")
    , ("gif", "image/gif")
    , ("webp", "image/webp")
    , ("avif", "image/avif")
    , ("svg", "image/svg+xml")
    , ("ico", "image/x-icon")
    , ("bmp", "image/bmp")
    , ("woff2", "font/woff2")
    , ("woff", "font/woff")
    , ("ttf", "font/ttf")
    , ("otf", "font/otf")
    , ("eot", "application/vnd.ms-fontobject")
    , ("ogg", "audio/ogg")
    , ("oga", "audio/ogg")
    , ("opus", "audio/ogg")
    , ("mp3", "audio/mpeg")
    , ("wav", "audio/wav")
    , ("flac", "audio/flac")
    , ("m4a", "audio/mp4")
    , ("aac", "audio/aac")
    , ("weba", "audio/webm")
    , ("mid", "audio/midi")
    , ("midi", "audio/midi")
    , ("mp4", "video/mp4")
    , ("m4v", "video/mp4")
    , ("webm", "video/webm")
    , ("ogv", "video/ogg")
    , ("mov", "video/quicktime")
    ]

-- | Resolves a content type from the path extension, checking overrides first.
mimeTypeForPath :: [(Text, ByteString)] -> Text -> ByteString
mimeTypeForPath overrides path =
  case extensionOfPath path of
    Nothing -> fallback
    Just extension ->
      fromMaybe
        (fromMaybe fallback (Map.lookup extension builtinMimeTypes))
        (lookup extension normalizedOverrides)
  where
    normalizedOverrides =
      [ (normalizeExtension rawExtension, contentType)
      | (rawExtension, contentType) <- overrides
      ]
    fallback =
      let guessed = defaultMimeLookup (T.pack (takeFileName (T.unpack path)))
       in if guessed == "application/octet-stream"
            then "application/octet-stream"
            else guessed

normalizeExtension :: Text -> Text
normalizeExtension =
  T.toLower . T.dropWhile (== '.') . T.strip

extensionOfPath :: Text -> Maybe Text
extensionOfPath path =
  let fileName = T.pack (takeFileName (T.unpack path))
      (before, after) = T.breakOnEnd "." fileName
   in if T.null before || T.null after
        then Nothing
        else Just (T.toLower after)

-- * Routing and confinement

data PathResolution
  = PathOutside
  | PathDirectoryMiss
  | PathRejected
  | PathSafe ![(Text)] !Text

resolveRequestPath :: StaticConfig -> Wai.Request -> PathResolution
resolveRequestPath cfg req =
  case stripPrefixFromPath (normalizeUrlPrefix cfg.staticUrlPrefix) (Wai.rawPathInfo req) of
    Nothing -> PathOutside
    Just "" -> PathDirectoryMiss
    Just remainder ->
      let rawSegments = BS.split 0x2F remainder
       in go [] rawSegments
  where
    go acc [] =
      let segments = reverse acc
          relPath = T.intercalate "/" segments
       in if cfg.staticDenyPath relPath
            then PathRejected
            else PathSafe segments relPath
    go acc (rawSegment : rest)
      | BS.null rawSegment =
          if null rest && not (null acc)
            then PathDirectoryMiss
            else PathRejected
      | otherwise =
          case decodeSegment rawSegment of
            Nothing -> PathRejected
            Just segment
              | segment == "." || segment == ".." -> PathRejected
              | hasForbiddenSegmentChar segment -> PathRejected
              | cfg.staticDenyDotfiles && "." `T.isPrefixOf` segment -> PathRejected
              | otherwise -> go (segment : acc) rest

normalizeUrlPrefix :: [Text] -> [Text]
normalizeUrlPrefix = concatMap (filter (not . T.null) . T.splitOn "/")

stripPrefixFromPath :: [Text] -> ByteString -> Maybe ByteString
stripPrefixFromPath [] rawPath =
  if "/" `BS.isPrefixOf` rawPath
    then Just (BS.drop 1 rawPath)
    else Nothing
stripPrefixFromPath prefix rawPath =
  let prefixBytes = TE.encodeUtf8 ("/" <> T.intercalate "/" prefix)
   in if rawPath == prefixBytes
        then Just ""
        else BS.stripPrefix (prefixBytes <> "/") rawPath

decodeSegment :: ByteString -> Maybe Text
decodeSegment raw = do
  decoded <- percentDecode raw
  case TE.decodeUtf8' decoded of
    Left _ -> Nothing
    Right segment -> Just segment

percentDecode :: ByteString -> Maybe ByteString
percentDecode raw = go 0 []
  where
    len = BS.length raw
    go i acc
      | i >= len = Just (BS.pack (reverse acc))
      | otherwise =
          case BS.index raw i of
            0x25 -> do
              hi <- hexValue (i + 1)
              lo <- hexValue (i + 2)
              go (i + 3) (fromIntegral (hi * 16 + lo) : acc)
            byte -> go (i + 1) (byte : acc)

    hexValue idx
      | idx >= len = Nothing
      | otherwise =
          let byte = BS.index raw idx
           in if byte >= 0x30 && byte <= 0x39
                then Just (fromIntegral (byte - 0x30) :: Int)
                else
                  if byte >= 0x41 && byte <= 0x46
                    then Just (fromIntegral (byte - 0x41 + 10))
                    else
                      if byte >= 0x61 && byte <= 0x66
                        then Just (fromIntegral (byte - 0x61 + 10))
                        else Nothing

hasForbiddenSegmentChar :: Text -> Bool
hasForbiddenSegmentChar = T.any forbidden
  where
    forbidden c =
      let code = fromEnum c
       in c == '/' || c == '\\' || code < 0x20 || code == 0x7F

data InspectResult
  = FoundFile !FilePath !FileStatus
  | MissingFile
  | RejectedFile

inspectConfinedFile :: FilePath -> [Text] -> IO InspectResult
inspectConfinedFile root segments = go root segments
  where
    go _ [] = pure MissingFile
    go dir [leaf] = do
      let target = dir </> T.unpack leaf
      status <- try @IOException (getSymbolicLinkStatus target)
      pure $
        case status of
          Left err -> classifyIoError err
          Right st
            | isSymbolicLink st -> RejectedFile
            | isRegularFile st -> FoundFile target st
            | isDirectory st -> MissingFile
            | otherwise -> RejectedFile
    go dir (segment : rest) = do
      let next = dir </> T.unpack segment
      status <- try @IOException (getSymbolicLinkStatus next)
      case status of
        Left err -> pure (classifyIoError err)
        Right st
          | isSymbolicLink st -> pure RejectedFile
          | isDirectory st -> go next rest
          | otherwise -> pure MissingFile

classifyIoError :: IOException -> InspectResult
classifyIoError err
  | isDoesNotExistError err = MissingFile
  | isPermissionError err = RejectedFile
  | otherwise = RejectedFile

-- * ETags

-- | Builds a weak metadata ETag: @W/"SIZE-MTIME_US-INODE"@ in lowercase hex.
makeWeakEtag :: Int64 -> Int64 -> Word64 -> ByteString
makeWeakEtag size mtimeMicrosValue inode =
  "W/\""
    <> hexText (toInteger size)
    <> "-"
    <> hexText (toInteger mtimeMicrosValue)
    <> "-"
    <> hexText (toInteger inode)
    <> "\""
  where
    hexText :: Integer -> ByteString
    hexText = BS8.pack . (`showHex` "")

-- | Wraps a lowercase (or uppercase) hex SHA-256 digest in a strong ETag.
makeStrongEtag :: ByteString -> ByteString
makeStrongEtag digest = "\"" <> BS8.map toLowerAscii (BS8.strip digest) <> "\""
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

data EntityTag = EntityTag
  { entityTagWeak :: !Bool
  , entityTagOpaque :: !ByteString
  }

parseEntityTag :: ByteString -> Maybe EntityTag
parseEntityTag raw =
  let trimmed = trimHeader raw
      (weak, rest) =
        case BS.stripPrefix "W/" trimmed of
          Just withoutWeak -> (True, withoutWeak)
          Nothing -> (False, trimmed)
   in if BS.length rest >= 2
        && BS.head rest == 0x22
        && BS.last rest == 0x22
        && safeEtagOpaque rest
        then Just (EntityTag weak rest)
        else Nothing
  where
    safeEtagOpaque opaque =
      BS.all (\byte -> byte >= 0x21 && byte /= 0x7F) opaque

-- | RFC 9110 weak comparison for @If-None-Match@, including @*@ and lists.
etagMatchesIfNoneMatch :: ByteString -> ByteString -> Bool
etagMatchesIfNoneMatch headerValue currentEtag =
  case parseEntityTag currentEtag of
    Nothing -> False
    Just current ->
      any matches (filter (not . BS.null) (map trimHeader (splitEtagList headerValue)))
      where
        matches token
          | token == "*" = True
          | otherwise =
              case parseEntityTag token of
                Just candidate -> candidate.entityTagOpaque == current.entityTagOpaque
                Nothing -> False

-- | RFC 9110 strong comparison for @If-Range@. Weak validators never match.
etagMatchesIfRange :: ByteString -> ByteString -> Bool
etagMatchesIfRange headerValue currentEtag =
  case (parseEntityTag headerValue, parseEntityTag currentEtag) of
    (Just rangeTag, Just current)
      | not rangeTag.entityTagWeak
      , not current.entityTagWeak ->
          rangeTag.entityTagOpaque == current.entityTagOpaque
    _ -> False

splitEtagList :: ByteString -> [ByteString]
splitEtagList raw = finish (step (BS.unpack raw) False False [] [])
  where
    finish (_, _, current, acc) =
      reverse (BS.pack (reverse current) : acc)
    step [] inQuotes escaped current acc = (inQuotes, escaped, current, acc)
    step (byte : rest) inQuotes escaped current acc
      | inQuotes =
          if escaped
            then step rest True False (byte : current) acc
            else
              if byte == 0x5C
                then step rest True True (byte : current) acc
                else
                  if byte == 0x22
                    then step rest False False (byte : current) acc
                    else step rest True False (byte : current) acc
      | byte == 0x22 = step rest True False (byte : current) acc
      | byte == 0x2C =
          step rest False False [] (BS.pack (reverse current) : acc)
      | otherwise = step rest False False (byte : current) acc

trimHeader :: ByteString -> ByteString
trimHeader =
  BS8.dropWhileEnd isHeaderSpace . BS8.dropWhile isHeaderSpace
  where
    isHeaderSpace c = c == ' ' || c == '\t'

safeHeaderValue :: ByteString -> Bool
safeHeaderValue =
  BS.all
    ( \byte ->
        byte /= 0
          && byte /= 0x0A
          && byte /= 0x0D
          && byte /= 0x7F
          && (byte >= 0x20 || byte == 0x09)
    )

-- * RFC 9110 single ranges

-- | A parsed single @bytes=@ range.
data RangeSpec
  = -- | Inclusive @start-end@ bounds.
    RangeBounded !Int64 !Int64
  | -- | Open-ended @start-@ range.
    RangeFrom !Int64
  | -- | Suffix @-length@ range.
    RangeSuffix !Int64
  deriving stock (Eq, Show)

-- | Outcome of parsing a @Range@ header.
data RangeParseResult
  = -- | A supported single range.
    RangeAccepted !RangeSpec
  | -- | Unknown unit or multi-range list; serve @200@.
    RangeIgnored
  | -- | Malformed or inverted @bytes=@ spec; serve @416@.
    RangeUnsatisfiable
  deriving stock (Eq, Show)

-- | A range resolved against a concrete file size.
data ResolvedRange = ResolvedRange
  { resolvedStart :: !Int64
  , resolvedEnd :: !Int64
  , resolvedTotal :: !Int64
  }
  deriving stock (Eq, Show)

{- | Parses a single @bytes=@ range. Unknown units and multi-range lists are
ignored so the caller serves @200@; malformed or inverted @bytes=@ specs are
unsatisfiable.
-}
parseSingleRange :: ByteString -> RangeParseResult
parseSingleRange raw =
  let trimmed = trimHeader raw
   in case BS8.elemIndex '=' trimmed of
        Nothing -> RangeUnsatisfiable
        Just eqIndex ->
          let unit = BS8.map toLowerAscii (trimHeader (BS.take eqIndex trimmed))
              rest = trimHeader (BS.drop (eqIndex + 1) trimmed)
           in if unit /= "bytes"
                then RangeIgnored
                else
                  if BS.elem 0x2C rest
                    then RangeIgnored
                    else case BS8.elemIndex '-' rest of
                      Nothing -> RangeUnsatisfiable
                      Just dashIndex ->
                        let left = BS.take dashIndex rest
                            right = BS.drop (dashIndex + 1) rest
                         in case (left, right) of
                              ("", "") -> RangeUnsatisfiable
                              ("", suffixRaw) ->
                                case parseUInt64 suffixRaw of
                                  Just suffix | suffix > 0 -> RangeAccepted (RangeSuffix suffix)
                                  _ -> RangeUnsatisfiable
                              (startRaw, "") ->
                                case parseUInt64 startRaw of
                                  Just start -> RangeAccepted (RangeFrom start)
                                  Nothing -> RangeUnsatisfiable
                              (startRaw, endRaw) ->
                                case (parseUInt64 startRaw, parseUInt64 endRaw) of
                                  (Just start, Just end)
                                    | start <= end -> RangeAccepted (RangeBounded start end)
                                  _ -> RangeUnsatisfiable
  where
    toLowerAscii c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c

parseUInt64 :: ByteString -> Maybe Int64
parseUInt64 raw
  | BS.null raw = Nothing
  | not (BS.all isDigitByte raw) = Nothing
  | otherwise =
      case BS8.readInteger raw of
        Just (value, rest)
          | BS.null rest
          , value <= toInteger (maxBound :: Int64) ->
              Just (fromIntegral value)
        _ -> Nothing
  where
    isDigitByte byte = byte >= 0x30 && byte <= 0x39

-- | Resolves a parsed range against a file size, clamping bounded ends.
resolveByteRange :: Int64 -> RangeSpec -> Maybe ResolvedRange
resolveByteRange total spec
  | total <= 0 = Nothing
  | otherwise =
      let lastByte = total - 1
       in case spec of
            RangeBounded start end
              | start < 0 || end < start || start >= total -> Nothing
              | otherwise ->
                  Just
                    ResolvedRange
                      { resolvedStart = start
                      , resolvedEnd = min end lastByte
                      , resolvedTotal = total
                      }
            RangeFrom start
              | start < 0 || start >= total -> Nothing
              | otherwise ->
                  Just
                    ResolvedRange
                      { resolvedStart = start
                      , resolvedEnd = lastByte
                      , resolvedTotal = total
                      }
            RangeSuffix suffix
              | suffix <= 0 -> Nothing
              | suffix >= total ->
                  Just
                    ResolvedRange
                      { resolvedStart = 0
                      , resolvedEnd = lastByte
                      , resolvedTotal = total
                      }
              | otherwise ->
                  Just
                    ResolvedRange
                      { resolvedStart = total - suffix
                      , resolvedEnd = lastByte
                      , resolvedTotal = total
                      }

-- | Formats @bytes start-end/total@ for a @206@ response.
contentRangeHeader :: ResolvedRange -> ByteString
contentRangeHeader range =
  "bytes "
    <> BS8.pack (show range.resolvedStart)
    <> "-"
    <> BS8.pack (show range.resolvedEnd)
    <> "/"
    <> BS8.pack (show range.resolvedTotal)

-- | Formats @bytes *\/total@ for a @416@ response.
unsatisfiableContentRange :: Int64 -> ByteString
unsatisfiableContentRange total = "bytes */" <> BS8.pack (show total)

-- * Serving

-- | Serves a confined file or returns 'Nothing' for misses and outside-prefix paths.
tryServeStatic :: StaticServer -> Wai.Request -> IO (Maybe Wai.Response)
tryServeStatic server req
  | Wai.requestMethod req `notElem` [methodGet, methodHead] = pure Nothing
  | otherwise =
      case resolveRequestPath server.serverConfig req of
        PathOutside -> pure Nothing
        PathDirectoryMiss -> pure Nothing
        PathRejected -> pure (Just (emptyResponse status404 []))
        PathSafe segments relPath -> do
          inspected <- inspectConfinedFile server.serverRoot segments
          case inspected of
            MissingFile -> pure Nothing
            RejectedFile -> pure (Just (emptyResponse status404 []))
            FoundFile path status -> do
              let cfg = server.serverConfig
                  contentType =
                    mimeTypeForPath cfg.staticMimeOverrides relPath
                  cacheControl =
                    resolveCacheControl cfg relPath contentType
              etagResult <- computeEtag cfg path status
              case etagResult of
                Left () -> pure (Just (emptyResponse status404 []))
                Right etag ->
                  pure
                    ( Just
                        (buildResponse server req path status contentType cacheControl etag)
                    )

computeEtag :: StaticConfig -> FilePath -> FileStatus -> IO (Either () (Maybe ByteString))
computeEtag cfg path status =
  case cfg.staticEtagMode of
    EtagDisabled -> pure (Right Nothing)
    EtagWeak ->
      pure
        ( Right
            ( Just
                ( makeWeakEtag
                    (fromIntegral (fileSize status))
                    (mtimeMicros status)
                    (fromIntegral (fileID status))
                )
            )
        )
    EtagStrong -> do
      hashed <- try @IOException (withStaticHandle path (hashHandle cfg.staticChunkSize))
      pure $
        case hashed of
          Left _ -> Left ()
          Right digest ->
            Right (Just (makeStrongEtag (convertToBase Base16 digest)))

mtimeMicros :: FileStatus -> Int64
mtimeMicros status =
  floor
    ( realToFrac (modificationTimeHiRes status) * (1_000_000 :: Rational) ::
        Rational
    )

hashHandle :: Int -> Handle -> IO ByteString
hashHandle chunkSize handle = loop (hashInit :: Context SHA256)
  where
    loop context = do
      chunk <- BS.hGetSome handle chunkSize
      if BS.null chunk
        then pure (convert (hashFinalize context))
        else loop (hashUpdate context chunk)

withStaticHandle :: FilePath -> (Handle -> IO a) -> IO a
withStaticHandle path action =
  bracket (openStaticHandle path) hClose action

openStaticHandle :: FilePath -> IO Handle
openStaticHandle path = do
  fd <- openFd path ReadOnly defaultFileFlags {nofollow = True}
  fdToHandle fd `onException` closeFd fd

buildResponse ::
  StaticServer ->
  Wai.Request ->
  FilePath ->
  FileStatus ->
  ByteString ->
  Maybe ByteString ->
  Maybe ByteString ->
  Wai.Response
buildResponse server req path status contentType cacheControl etag =
  let size = fromIntegral (fileSize status)
      baseHeaders =
        (hAcceptRanges, "bytes")
          : ("X-Content-Type-Options", "nosniff")
          : maybe [] (\value -> [(hCacheControl, value)]) cacheControl
            <> maybe [] (\value -> [("ETag", value)]) etag
      notModified =
        case etag of
          Nothing -> False
          Just current ->
            any
              (\headerValue -> etagMatchesIfNoneMatch headerValue current)
              [ value
              | (name, value) <- Wai.requestHeaders req
              , name == hIfNoneMatch
              ]
   in if notModified
        then emptyResponse status304 baseHeaders
        else
          if Wai.requestMethod req == methodHead
            then
              emptyResponse
                status200
                ( baseHeaders
                    <> [(hContentType, contentType), (hContentLength, BS8.pack (show size))]
                )
            else
              serveRangeOrFull server req path size contentType baseHeaders etag

serveRangeOrFull ::
  StaticServer ->
  Wai.Request ->
  FilePath ->
  Int64 ->
  ByteString ->
  ResponseHeaders ->
  Maybe ByteString ->
  Wai.Response
serveRangeOrFull server req path size contentType baseHeaders etag =
  case lookup hRange (Wai.requestHeaders req) of
    Just rawRange
      | shouldHonorRange req etag ->
          case parseSingleRange rawRange of
            RangeIgnored -> fullResponse
            RangeUnsatisfiable -> unsatisfiableResponse size
            RangeAccepted spec ->
              case resolveByteRange size spec of
                Nothing -> unsatisfiableResponse size
                Just range ->
                  let length' = range.resolvedEnd - range.resolvedStart + 1
                      headers =
                        baseHeaders
                          <> [ (hContentType, contentType)
                             , (hContentLength, BS8.pack (show length'))
                             , (hContentRange, contentRangeHeader range)
                             ]
                   in Wai.responseStream
                        status206
                        headers
                        (streamStaticRange server path range.resolvedStart length')
    _ -> fullResponse
  where
    fullResponse =
      if size == 0
        then
          emptyResponse
            status200
            ( baseHeaders
                <> [(hContentType, contentType), (hContentLength, "0")]
            )
        else
          Wai.responseStream
            status200
            ( baseHeaders
                <> [(hContentType, contentType), (hContentLength, BS8.pack (show size))]
            )
            (streamStaticRange server path 0 size)

shouldHonorRange :: Wai.Request -> Maybe ByteString -> Bool
shouldHonorRange req etag =
  case lookup hIfRange (Wai.requestHeaders req) of
    Nothing -> True
    Just headerValue ->
      case etag of
        Nothing -> False
        Just current -> etagMatchesIfRange headerValue current

unsatisfiableResponse :: Int64 -> Wai.Response
unsatisfiableResponse total =
  emptyResponse
    status416
    [ (hAcceptRanges, "bytes")
    , (hContentRange, unsatisfiableContentRange total)
    , ("X-Content-Type-Options", "nosniff")
    ]

streamStaticRange ::
  StaticServer ->
  FilePath ->
  Int64 ->
  Int64 ->
  Wai.StreamingBody
streamStaticRange server path start count sendChunk flush = do
  withStaticHandle path $ \handle -> do
    when (start > 0) (hSeek handle AbsoluteSeek (fromIntegral start))
    copy handle count
  flush
  where
    chunkSize = server.serverConfig.staticChunkSize
    copy _ remaining | remaining <= 0 = pure ()
    copy handle remaining = do
      chunk <-
        BS.hGetSome
          handle
          (fromIntegral (min remaining (fromIntegral chunkSize)))
      if BS.null chunk
        then
          ioError
            ( mkIOError
                eofErrorType
                "Haskavel.Web.Static.streamStaticRange: unexpected EOF"
                (Just handle)
                (Just path)
            )
        else do
          sendChunk (Builder.byteString chunk)
          flush
          copy handle (remaining - fromIntegral (BS.length chunk))

emptyResponse :: Status -> ResponseHeaders -> Wai.Response
emptyResponse status headers = Wai.responseLBS status headers LBS.empty

-- | Standalone handler: @404@ on miss and @405@ with @Allow: GET, HEAD@.
staticHandler :: StaticServer -> Wai.Application
staticHandler server req respond
  | Wai.requestMethod req `notElem` [methodGet, methodHead] =
      respond (methodNotAllowedResponse)
  | otherwise = do
      served <- tryServeStatic server req
      respond (fromMaybe (emptyResponse status404 []) served)

{- | Middleware that passes outside-prefix and missing-file requests to the next
application while serving matches.
-}
staticMiddleware :: StaticServer -> Wai.Middleware
staticMiddleware = staticMiddlewareWithFallthrough True

{- | Middleware with configurable miss handling. With fallthrough disabled,
requests under the URL prefix return @404@ on miss and @405@ for unsupported
methods.
-}
staticMiddlewareWithFallthrough :: Bool -> StaticServer -> Wai.Middleware
staticMiddlewareWithFallthrough fallthrough server next req respond
  | not (pathWithinPrefix server.serverConfig req) = next req respond
  | Wai.requestMethod req `notElem` [methodGet, methodHead] =
      if fallthrough
        then next req respond
        else respond methodNotAllowedResponse
  | otherwise = do
      served <- tryServeStatic server req
      case served of
        Just response -> respond response
        Nothing ->
          if fallthrough
            then next req respond
            else respond (emptyResponse status404 [])

pathWithinPrefix :: StaticConfig -> Wai.Request -> Bool
pathWithinPrefix cfg req =
  case stripPrefixFromPath (normalizeUrlPrefix cfg.staticUrlPrefix) (Wai.rawPathInfo req) of
    Just _ -> True
    Nothing -> False

methodNotAllowedResponse :: Wai.Response
methodNotAllowedResponse =
  emptyResponse
    status405
    [(hAllow, "GET, HEAD"), ("X-Content-Type-Options", "nosniff")]

asciiLower :: ByteString -> ByteString
asciiLower = BS8.map lower
  where
    lower c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c
