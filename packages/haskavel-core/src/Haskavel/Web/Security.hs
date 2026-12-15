module Haskavel.Web.Security (
  -- * CIDR parsing and trusted proxy resolution
  ParsedCidr (..),
  IpAddr (..),
  ProxyResolution (..),
  parseCidr,
  parseTrustedProxyCidrs,
  sockAddrToIpAddr,
  ipMatchesCidr,
  resolveProxyContext,

  -- * Cookie defaults
  effectiveSecureCookies,

  -- * CSRF and origin checks
  CsrfRejectionReason (..),
  verifySameOriginHeaders,
  extractUrlEncodedCsrfToken,
  extractMultipartCsrfToken,
  extractRequestCsrfTokenWithReplay,
  verifyBrowserCsrfMiddleware,

  -- * Security response headers
  SecurityHeadersConfig (..),
  defaultSecurityHeadersConfig,
  withSecurityHeaders,

  -- * Per-route body size limits
  BodyLimitOverride (..),
  withRouteBodyLimits,

  -- * Runtime secret-leakage audit
  SecretAuditConfig (..),
  SecretLeakFinding (..),
  defaultSecretAuditConfig,
  assertNoSecretLeak,

  -- * Composed default browser security stack
  BrowserSecurityConfig (..),
  defaultBrowserSecurityConfig,
  isRequestSessionAuthenticated,
  withBrowserCsrfAndBodyLimits,
  withBrowserSecurityDefaults,
) where

import Control.Exception (try)
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (digitToInt, isDigit, isHexDigit, isSpace)
import Data.Foldable (toList)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (intercalate)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word16, Word32, Word8)
import Haskavel.Config (AppEnvMode (..), CoreConfig (..), ServerConfig (..))
import Haskavel.Config.Secret (exposeDatabaseUrl, exposeSecret)
import Haskavel.Core.Lifecycle (withMaxRequestBodyPolicy)
import Haskavel.Services (LogLevel (..), Logger, logWithLevel)
import Haskavel.Web.Session (
  SessionRecord (..),
  SessionStore (..),
  SessionStoreUnavailable (..),
  loadRequestSessionMemoized,
  lookupRequestPostAuthState,
  verifyCsrfConstantTime,
  withRequestSessionMemoization,
 )
import Network.HTTP.Types (
  HeaderName,
  Method,
  hAccept,
  hContentType,
  hHost,
  hOrigin,
  methodDelete,
  methodPatch,
  methodPost,
  methodPut,
  mkStatus,
  parseSimpleQuery,
  status413,
  statusCode,
  urlDecode,
 )
import Network.Socket (
  SockAddr (..),
  hostAddress6ToTuple,
  hostAddressToTuple,
 )
import Network.Wai qualified as Wai
import Numeric (showHex)
import Text.Read (readMaybe)

-- * CIDR parsing and trusted proxy resolution

data IpAddr
  = IpV4 !Word32
  | IpV6 !Word32 !Word32 !Word32 !Word32
  deriving stock (Eq, Ord, Show)

data ParsedCidr
  = -- | Network bits + prefix length 0..32
    CidrV4 !Word32 !Int
  | -- | Network words + prefix length 0..128
    CidrV6 !Word32 !Word32 !Word32 !Word32 !Int
  deriving stock (Eq, Show)

data ProxyResolution = ProxyResolution
  { resolvedClientIp :: !Text
  , resolvedIsHttps :: !Bool
  , peerWasTrustedProxy :: !Bool
  }
  deriving stock (Eq, Show)

packIpv4 :: Word8 -> Word8 -> Word8 -> Word8 -> Word32
packIpv4 a b c d =
  (fromIntegral a `shiftL` 24)
    .|. (fromIntegral b `shiftL` 16)
    .|. (fromIntegral c `shiftL` 8)
    .|. fromIntegral d

unpackIpv4 :: Word32 -> (Word8, Word8, Word8, Word8)
unpackIpv4 w =
  ( fromIntegral (w `shiftR` 24)
  , fromIntegral ((w `shiftR` 16) .&. 0xFF)
  , fromIntegral ((w `shiftR` 8) .&. 0xFF)
  , fromIntegral (w .&. 0xFF)
  )

normalizeIpv6Words :: Word32 -> Word32 -> Word32 -> Word32 -> IpAddr
normalizeIpv6Words w1 w2 w3 w4
  | w1 == 0 && w2 == 0 && w3 == 0x0000FFFF = IpV4 w4
  | otherwise = IpV6 w1 w2 w3 w4

sockAddrToIpAddr :: SockAddr -> Maybe IpAddr
sockAddrToIpAddr sa =
  case sa of
    SockAddrInet _ hostAddr ->
      let (a, b, c, d) = hostAddressToTuple hostAddr
       in Just (IpV4 (packIpv4 a b c d))
    SockAddrInet6 _ _ hostAddr6 _ ->
      let (h1, h2, h3, h4, h5, h6, h7, h8) = hostAddress6ToTuple hostAddr6
          packPair :: Word16 -> Word16 -> Word32
          packPair hi lo = (fromIntegral hi `shiftL` 16) .|. fromIntegral lo
       in Just
            ( normalizeIpv6Words
                (packPair h1 h2)
                (packPair h3 h4)
                (packPair h5 h6)
                (packPair h7 h8)
            )
    SockAddrUnix _ -> Nothing

parseIpv4Word32 :: Text -> Maybe Word32
parseIpv4Word32 txt =
  case T.splitOn "." (T.strip txt) of
    [a, b, c, d] -> do
      o1 <- parseOctet a
      o2 <- parseOctet b
      o3 <- parseOctet c
      o4 <- parseOctet d
      pure (packIpv4 o1 o2 o3 o4)
    _ -> Nothing
  where
    parseOctet seg
      | T.null seg || T.length seg > 3 || not (T.all isDigit seg) = Nothing
      | otherwise = do
          n <- readMaybe @Int (T.unpack seg)
          if n >= 0 && n <= 255 then Just (fromIntegral n) else Nothing

parseHextet :: Text -> Maybe Word16
parseHextet seg
  | T.null seg || T.length seg > 4 || not (T.all isHexDigit seg) = Nothing
  | otherwise = Just (T.foldl' (\acc ch -> acc * 16 + fromIntegral (digitToInt ch)) 0 seg)

parseIpv6Words :: Text -> Maybe (Word32, Word32, Word32, Word32)
parseIpv6Words raw = do
  hextets <-
    case T.splitOn "::" (T.strip raw) of
      [single] -> do
        (gs, _) <- parseGroupList single
        if length gs == 8 then Just gs else Nothing
      [leftPart, rightPart] -> do
        (lGs, lHasV4) <- parseOptionalGroups leftPart
        (rGs, _) <- parseOptionalGroups rightPart
        let missing = 8 - length lGs - length rGs
        if lHasV4 || missing <= 0
          then Nothing
          else Just (lGs <> replicate missing 0 <> rGs)
      _ -> Nothing
  case hextets of
    [h1, h2, h3, h4, h5, h6, h7, h8] ->
      Just
        ( packPair h1 h2
        , packPair h3 h4
        , packPair h5 h6
        , packPair h7 h8
        )
    _ -> Nothing
  where
    packPair :: Word16 -> Word16 -> Word32
    packPair hi lo = (fromIntegral hi `shiftL` 16) .|. fromIntegral lo

    parseOptionalGroups part
      | T.null part = Just ([], False)
      | otherwise = parseGroupList part

    parseGroupList part =
      let segs = T.splitOn ":" part
       in case reverse segs of
            [] -> Nothing
            (lastSeg : revInit)
              | "." `T.isInfixOf` lastSeg -> do
                  v4 <- parseIpv4Word32 lastSeg
                  prefixGs <- traverse parseHextet (reverse revInit)
                  let hi16 = fromIntegral (v4 `shiftR` 16) :: Word16
                      lo16 = fromIntegral (v4 .&. 0xFFFF) :: Word16
                  pure (prefixGs <> [hi16, lo16], True)
            _ -> do
              gs <- traverse parseHextet segs
              pure (gs, False)

parseIpAddr :: Text -> Maybe IpAddr
parseIpAddr raw =
  let trimmed = T.strip raw
      unbracketed =
        case T.stripPrefix "[" trimmed >>= T.stripSuffix "]" of
          Just inner -> inner
          Nothing -> trimmed
   in if ":" `T.isInfixOf` unbracketed
        then do
          (w1, w2, w3, w4) <- parseIpv6Words unbracketed
          pure (normalizeIpv6Words w1 w2 w3 w4)
        else IpV4 <$> parseIpv4Word32 unbracketed

formatIpAddr :: IpAddr -> Text
formatIpAddr ip =
  case ip of
    IpV4 w ->
      let (a, b, c, d) = unpackIpv4 w
       in T.pack (show a <> "." <> show b <> "." <> show c <> "." <> show d)
    IpV6 0 0 0 1 -> "::1"
    IpV6 0 0 0 0 -> "::"
    IpV6 w1 w2 w3 w4 ->
      let hs =
            [ fromIntegral (w1 `shiftR` 16) :: Word16
            , fromIntegral (w1 .&. 0xFFFF)
            , fromIntegral (w2 `shiftR` 16)
            , fromIntegral (w2 .&. 0xFFFF)
            , fromIntegral (w3 `shiftR` 16)
            , fromIntegral (w3 .&. 0xFFFF)
            , fromIntegral (w4 `shiftR` 16)
            , fromIntegral (w4 .&. 0xFFFF)
            ]
       in T.pack (intercalate ":" (map (\h -> showHex h "") hs))

word32Mask :: Int -> Word32
word32Mask bits
  | bits <= 0 = 0
  | bits >= 32 = complement 0
  | otherwise = complement 0 `shiftL` (32 - bits)

parseCidr :: Text -> Either Text ParsedCidr
parseCidr raw =
  let trimmed = T.strip raw
   in case T.splitOn "/" trimmed of
        [addrPart, prefixPart]
          | not (T.null addrPart) && not (T.null prefixPart) && T.all isDigit prefixPart ->
              case readMaybe @Int (T.unpack prefixPart) of
                Nothing -> Left ("Invalid CIDR prefix length in: " <> trimmed)
                Just prefixLen ->
                  if ":" `T.isInfixOf` addrPart
                    then
                      if prefixLen < 0 || prefixLen > 128
                        then Left ("IPv6 CIDR prefix length out of range 0..128: " <> trimmed)
                        else case parseIpv6Words addrPart of
                          Nothing -> Left ("Invalid IPv6 CIDR address: " <> trimmed)
                          Just (w1, w2, w3, w4) ->
                            Right
                              ( CidrV6
                                  (w1 .&. word32Mask prefixLen)
                                  (w2 .&. word32Mask (prefixLen - 32))
                                  (w3 .&. word32Mask (prefixLen - 64))
                                  (w4 .&. word32Mask (prefixLen - 96))
                                  prefixLen
                              )
                    else
                      if prefixLen < 0 || prefixLen > 32
                        then Left ("IPv4 CIDR prefix length out of range 0..32: " <> trimmed)
                        else case parseIpv4Word32 addrPart of
                          Nothing -> Left ("Invalid IPv4 CIDR address: " <> trimmed)
                          Just w -> Right (CidrV4 (w .&. word32Mask prefixLen) prefixLen)
        _ -> Left ("Expected CIDR in addr/prefix format, got: " <> trimmed)

parseTrustedProxyCidrs :: [Text] -> Either Text [ParsedCidr]
parseTrustedProxyCidrs = traverse parseCidr

ipMatchesCidr :: IpAddr -> ParsedCidr -> Bool
ipMatchesCidr ip cidr =
  case (ip, cidr) of
    (IpV4 w, CidrV4 net prefix) ->
      let m = word32Mask prefix
       in (w .&. m) == (net .&. m)
    (IpV4 w, CidrV6 n1 n2 n3 n4 prefix)
      | n1 == 0 && n2 == 0 && n3 == 0x0000FFFF && prefix >= 96 ->
          let m = word32Mask (prefix - 96)
           in (w .&. m) == (n4 .&. m)
      | otherwise -> False
    (IpV6 w1 w2 w3 w4, CidrV6 n1 n2 n3 n4 prefix) ->
      let m1 = word32Mask prefix
          m2 = word32Mask (prefix - 32)
          m3 = word32Mask (prefix - 64)
          m4 = word32Mask (prefix - 96)
       in (w1 .&. m1) == (n1 .&. m1)
            && (w2 .&. m2) == (n2 .&. m2)
            && (w3 .&. m3) == (n3 .&. m3)
            && (w4 .&. m4) == (n4 .&. m4)
    (IpV6 {}, CidrV4 {}) -> False

resolveProxyContext :: Bool -> [ParsedCidr] -> Wai.Request -> ProxyResolution
resolveProxyContext trustProxy cidrs req =
  let mPeerIp = sockAddrToIpAddr (Wai.remoteHost req)
      directIpTxt = maybe (T.pack (show (Wai.remoteHost req))) formatIpAddr mPeerIp
      isTrustedIp ip = any (ipMatchesCidr ip) cidrs
      peerTrusted = trustProxy && not (null cidrs) && maybe False isTrustedIp mPeerIp
   in if not peerTrusted
        then
          ProxyResolution
            { resolvedClientIp = directIpTxt
            , resolvedIsHttps = Wai.isSecure req
            , peerWasTrustedProxy = False
            }
        else
          let hdrs = Wai.requestHeaders req
              xffVals = [TE.decodeUtf8Lenient v | (k, v) <- hdrs, k == "X-Forwarded-For"]
              clientIpTxt =
                case xffVals of
                  [] -> directIpTxt
                  _ ->
                    let rawHops = concatMap (T.splitOn ",") xffVals
                        walkRightToLeft [] lastTrusted = maybe directIpTxt formatIpAddr lastTrusted
                        walkRightToLeft (h : hs) _lastTrusted =
                          let trimmed = T.strip h
                           in if T.null trimmed
                                then directIpTxt
                                else case parseIpAddr trimmed of
                                  Nothing -> directIpTxt
                                  Just ip
                                    | isTrustedIp ip -> walkRightToLeft hs (Just ip)
                                    | otherwise -> formatIpAddr ip
                     in walkRightToLeft (reverse rawHops) Nothing
              xfpVals = [TE.decodeUtf8Lenient v | (k, v) <- hdrs, k == "X-Forwarded-Proto"]
              protoEntries = filter (not . T.null) (map T.strip (concatMap (T.splitOn ",") xfpVals))
              fwdHttps =
                case reverse protoEntries of
                  (rightmostProto : _) -> T.toLower rightmostProto == "https"
                  [] -> False
           in ProxyResolution
                { resolvedClientIp = clientIpTxt
                , resolvedIsHttps = Wai.isSecure req || fwdHttps
                , peerWasTrustedProxy = True
                }

-- * Cookie defaults

effectiveSecureCookies :: AppEnvMode -> Bool -> Bool
effectiveSecureCookies appEnv isHttps = appEnv == Production || isHttps

-- * CSRF and origin checks

data CsrfRejectionReason
  = CrossSiteFetchMetadata !Text
  | OriginMismatch !Text
  | MissingOrInvalidCsrfToken
  deriving stock (Eq, Show)

normalizeOrigin :: Text -> Maybe Text
normalizeOrigin raw =
  let trimmed = T.toLower (T.strip raw)
   in if trimmed == "null" || T.null trimmed
        then Nothing
        else do
          (scheme, rest) <-
            case T.stripPrefix "https://" trimmed of
              Just r -> Just ("https", r)
              Nothing ->
                case T.stripPrefix "http://" trimmed of
                  Just r -> Just ("http", r)
                  Nothing -> Nothing
          let authority = T.takeWhile (\c -> c /= '/' && c /= '?' && c /= '#') rest
              normalizedAuth = stripDefaultPort scheme authority
          if T.null normalizedAuth
            then Nothing
            else Just (scheme <> "://" <> normalizedAuth)
  where
    stripDefaultPort "http" auth = maybe auth id (T.stripSuffix ":80" auth)
    stripDefaultPort "https" auth = maybe auth id (T.stripSuffix ":443" auth)
    stripDefaultPort _ auth = auth

verifySameOriginHeaders ::
  Text ->
  ProxyResolution ->
  Wai.Request ->
  Either CsrfRejectionReason ()
verifySameOriginHeaders appBaseUrl proxyRes req = do
  let hdrs = Wai.requestHeaders req
  case lookup "Sec-Fetch-Site" hdrs of
    Just rawSfs ->
      let val = T.toLower (T.strip (TE.decodeUtf8Lenient rawSfs))
       in if val == "cross-site"
            then Left (CrossSiteFetchMetadata val)
            else Right ()
    Nothing -> Right ()
  case lookup hOrigin hdrs of
    Nothing -> Right ()
    Just rawOriginBs ->
      let rawOrigin = T.strip (TE.decodeUtf8Lenient rawOriginBs)
       in case normalizeOrigin rawOrigin of
            Nothing -> Left (OriginMismatch rawOrigin)
            Just normOrigin ->
              let allowedFromBase = normalizeOrigin appBaseUrl
                  allowedFromHost =
                    case lookup hHost hdrs of
                      Nothing -> Nothing
                      Just hostBs ->
                        let scheme = if proxyRes.resolvedIsHttps then "https://" else "http://"
                         in normalizeOrigin (scheme <> TE.decodeUtf8Lenient hostBs)
                  allowedOrigins = [o | Just o <- [allowedFromBase, allowedFromHost]]
               in if normOrigin `elem` allowedOrigins
                    then Right ()
                    else Left (OriginMismatch rawOrigin)

extractUrlEncodedCsrfToken :: ByteString -> Maybe Text
extractUrlEncodedCsrfToken rawBody =
  TE.decodeUtf8Lenient <$> lookup "_token" (parseSimpleQuery rawBody)

extractMultipartBoundary :: ByteString -> Maybe ByteString
extractMultipartBoundary ctHeader =
  let lowerCt = BS8.map asciiLower ctHeader
   in if not ("multipart/form-data" `BS.isPrefixOf` BS8.dropWhile (== ' ') lowerCt)
        then Nothing
        else
          let parts = map trimBs (BS8.split ';' ctHeader)
              findBoundary p =
                let (k, rest) = BS8.break (== '=') p
                 in if BS8.map asciiLower (trimBs k) == "boundary" && not (BS.null rest)
                      then
                        let v = stripQuotes (trimBs (BS.drop 1 rest))
                         in if BS.null v then Nothing else Just v
                      else Nothing
           in case mapMaybe findBoundary parts of
                (b : _) -> Just b
                [] -> Nothing
  where
    asciiLower c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise = c
    trimBs = BS8.dropWhileEnd (\c -> c == ' ' || c == '\t') . BS8.dropWhile (\c -> c == ' ' || c == '\t')
    stripQuotes bs =
      case (BS8.uncons bs, BS8.unsnoc bs) of
        (Just ('"', inner), Just (_, '"')) | BS.length bs >= 2 -> BS.init inner
        _ -> bs

extractMultipartCsrfToken :: ByteString -> ByteString -> Maybe Text
extractMultipartCsrfToken boundary rawPrefix =
  let delimiter = "--" <> boundary
      go rest =
        case BS.breakSubstring delimiter rest of
          (_, match) | BS.null match -> Nothing
          (_, match) ->
            let afterDelim = BS.drop (BS.length delimiter) match
             in if "--" `BS.isPrefixOf` afterDelim
                  then Nothing
                  else
                    let afterLine = stripLeadingCrlf afterDelim
                        (partBytes, nextRest) = BS.breakSubstring delimiter afterLine
                     in case extractTokenFromPart partBytes of
                          Just tok -> Just tok
                          Nothing -> go nextRest
   in go rawPrefix
  where
    stripLeadingCrlf bs
      | "\r\n" `BS.isPrefixOf` bs = BS.drop 2 bs
      | "\n" `BS.isPrefixOf` bs = BS.drop 1 bs
      | otherwise = bs

    stripTrailingCrlf bs
      | "\r\n" `BS.isSuffixOf` bs = BS.take (BS.length bs - 2) bs
      | "\n" `BS.isSuffixOf` bs = BS.take (BS.length bs - 1) bs
      | otherwise = bs

    splitHeaderBody bs =
      case BS.breakSubstring "\r\n\r\n" bs of
        (h, rest) | not (BS.null rest) -> Just (h, BS.drop 4 rest)
        _ ->
          case BS.breakSubstring "\n\n" bs of
            (h, rest) | not (BS.null rest) -> Just (h, BS.drop 2 rest)
            _ -> Nothing

    extractTokenFromPart partBs = do
      (hdrBlock, bodyBlock) <- splitHeaderBody partBs
      let hdrLines = map (T.stripEnd . T.dropWhileEnd (== '\r')) (T.lines (TE.decodeUtf8Lenient hdrBlock))
      if any isCsrfDispositionLine hdrLines
        then Just (T.strip (TE.decodeUtf8Lenient (stripTrailingCrlf bodyBlock)))
        else Nothing

    isCsrfDispositionLine :: Text -> Bool
    isCsrfDispositionLine line =
      let (hdrName, afterColon) = T.breakOn ":" line
       in T.toLower (T.strip hdrName) == "content-disposition"
            && not (T.null afterColon)
            && any isExactTokenNameParam (T.splitOn ";" (T.drop 1 afterColon))

    isExactTokenNameParam :: Text -> Bool
    isExactTokenNameParam rawParam =
      let (k, afterEq) = T.breakOn "=" rawParam
       in T.toLower (T.strip k) == "name"
            && not (T.null afterEq)
            && let val = T.strip (T.drop 1 afterEq)
                in val == "\"_token\"" || val == "_token"

multipartCsrfPeekLimit :: Int
multipartCsrfPeekLimit = 65_536

readMultipartPrefix :: Int -> IO ByteString -> IO ([ByteString], Bool)
readMultipartPrefix limit nextChunk = go 0 []
  where
    go seen acc
      | seen >= limit = pure (reverse acc, False)
      | otherwise = do
          chunk <- nextChunk
          if BS.null chunk
            then pure (reverse acc, True)
            else go (seen + BS.length chunk) (chunk : acc)

readAllChunksBounded :: Int64 -> IO ByteString -> IO (Maybe [ByteString])
readAllChunksBounded maxBytes nextChunk = go 0 []
  where
    go seen acc = do
      chunk <- nextChunk
      if BS.null chunk
        then pure (Just (reverse acc))
        else
          let nextSeen = seen + fromIntegral (BS.length chunk)
           in if nextSeen > maxBytes
                then pure Nothing
                else go nextSeen (chunk : acc)

isMutatingMethod :: Method -> Bool
isMutatingMethod m =
  m == methodPost || m == methodPut || m == methodPatch || m == methodDelete

defaultFormCsrfBufferLimit :: Int64
defaultFormCsrfBufferLimit = 1_048_576

extractRequestCsrfTokenWithReplay :: Wai.Request -> IO (Maybe Text, Wai.Request)
extractRequestCsrfTokenWithReplay r = do
  res <- extractRequestCsrfTokenWithReplayBounded defaultFormCsrfBufferLimit r
  case res of
    Left () -> pure (Nothing, r)
    Right pair -> pure pair

extractRequestCsrfTokenWithReplayBounded ::
  Int64 -> Wai.Request -> IO (Either () (Maybe Text, Wai.Request))
extractRequestCsrfTokenWithReplayBounded maxBytes r =
  case extractHeaderToken of
    Just tok -> pure (Right (Just tok, r))
    Nothing ->
      case lookup hContentType reqHdrs of
        Just ct | isUrlEncoded ct -> do
          mChunks <- readAllChunksBounded (max 1 maxBytes) (Wai.getRequestBodyChunk r)
          case mChunks of
            Nothing -> pure (Left ())
            Just chunks -> do
              chunksRef <- newIORef chunks
              let replayChunk =
                    atomicModifyIORef' chunksRef $ \xs ->
                      case xs of
                        [] -> ([], BS.empty)
                        (c : cs) -> (cs, c)
                  tok = extractUrlEncodedCsrfToken (BS.concat chunks)
              pure (Right (tok, Wai.setRequestBodyChunks replayChunk r))
        Just ct | Just boundary <- extractMultipartBoundary ct -> do
          let origChunk = Wai.getRequestBodyChunk r
          (peeked, hitEof) <- readMultipartPrefix multipartCsrfPeekLimit origChunk
          peekedRef <- newIORef peeked
          let replayStream = do
                mChunk <- atomicModifyIORef' peekedRef $ \xs ->
                  case xs of
                    [] -> ([], Nothing)
                    (c : cs) -> (cs, Just c)
                case mChunk of
                  Just c -> pure c
                  Nothing -> if hitEof then pure BS.empty else origChunk
              tok = extractMultipartCsrfToken boundary (BS.concat peeked)
          pure (Right (tok, Wai.setRequestBodyChunks replayStream r))
        _ -> pure (Right (Nothing, r))
  where
    reqHdrs = Wai.requestHeaders r

    extractHeaderToken =
      case lookup "X-XSRF-TOKEN" reqHdrs of
        Just raw -> Just (TE.decodeUtf8Lenient (urlDecode False raw))
        Nothing -> TE.decodeUtf8Lenient <$> lookup "X-CSRF-Token" reqHdrs

    isUrlEncoded ct =
      "application/x-www-form-urlencoded" `T.isPrefixOf` T.toLower (T.strip (TE.decodeUtf8Lenient ct))

verifyBrowserCsrfMiddleware :: BrowserSecurityConfig -> Wai.Middleware
verifyBrowserCsrfMiddleware cfg app req respond
  | not (isMutatingMethod (Wai.requestMethod req)) || cfg.csrfExemptMatcher req =
      app req respond
  | otherwise = do
      let proxyRes =
            resolveProxyContext
              cfg.coreConfig.server.trustProxyHeaders
              cfg.parsedProxyCidrs
              req
      case verifySameOriginHeaders cfg.coreConfig.appBaseUrl proxyRes req of
        Left reason -> rejectCsrf reason
        Right () -> do
          mExpected <- lookupSessionCsrf
          case mExpected of
            Nothing -> rejectCsrf MissingOrInvalidCsrfToken
            Just expectedToken -> do
              let reqMaxBytes =
                    selectRouteBodyLimit
                      cfg.coreConfig.server.maxRequestBodyBytes
                      cfg.bodyLimitOverrides
                      req
              extracted <-
                extractRequestCsrfTokenWithReplayBounded reqMaxBytes req
              case extracted of
                Left () ->
                  respond
                    ( Wai.responseLBS
                        status413
                        [(hContentType, "application/json; charset=utf-8")]
                        ( encode
                            ( object
                                [ "error" .= ("Request body exceeds limit" :: Text)
                                , "maxBytes" .= reqMaxBytes
                                ]
                            )
                        )
                    )
                Right (mProvided, replayReq) ->
                  case mProvided of
                    Just provided
                      | verifyCsrfConstantTime expectedToken provided ->
                          let hasCsrfHeader =
                                isJust (lookup "X-XSRF-TOKEN" hdrs) || isJust (lookup "X-CSRF-Token" hdrs)
                              forwardedReq =
                                if hasCsrfHeader
                                  then replayReq
                                  else
                                    replayReq
                                      { Wai.requestHeaders =
                                          ("X-CSRF-Token", TE.encodeUtf8 provided) : Wai.requestHeaders replayReq
                                      }
                           in app forwardedReq respond
                    _ -> rejectCsrf MissingOrInvalidCsrfToken
  where
    hdrs = Wai.requestHeaders req

    lookupSessionCsrf :: IO (Maybe Text)
    lookupSessionCsrf = do
      mSess <- loadRequestSessionMemoized cfg.sessionStore cfg.coreConfig.sessionSecret req
      pure (fmap (\(_, rec) -> rec.csrfToken) mSess)

    rejectCsrf :: CsrfRejectionReason -> IO Wai.ResponseReceived
    rejectCsrf reason = do
      logWithLevel
        cfg.logger
        LogWarn
        Nothing
        "http.security.csrf_rejected"
        ( Map.fromList
            [ ("method", String (TE.decodeUtf8Lenient (Wai.requestMethod req)))
            , ("path", String (TE.decodeUtf8Lenient (Wai.rawPathInfo req)))
            , ("reason", String (renderCsrfReason reason))
            ]
        )
      mCustom <-
        case cfg.csrfErrorResponseHook of
          Nothing -> pure Nothing
          Just hook -> hook req
      respond (fromMaybe (csrfErrorResponse req) mCustom)

    renderCsrfReason :: CsrfRejectionReason -> Text
    renderCsrfReason r =
      case r of
        CrossSiteFetchMetadata v -> "cross_site_fetch_metadata:" <> v
        OriginMismatch v -> "origin_mismatch:" <> v
        MissingOrInvalidCsrfToken -> "missing_or_invalid_csrf_token"

    csrfErrorResponse :: Wai.Request -> Wai.Response
    csrfErrorResponse r =
      let reqHdrs = Wai.requestHeaders r
          isInertia = lookup "X-Inertia" reqHdrs == Just "true"
          isApiPath =
            case Wai.pathInfo r of
              ("api" : _) -> True
              _ -> False
          wantsJson =
            isInertia
              || isApiPath
              || maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept reqHdrs)
          st419 = mkStatus 419 "Page Expired"
       in if wantsJson
            then
              let baseHdrs =
                    [(hContentType, "application/json; charset=utf-8")]
                      <> [("Vary", "X-Inertia, Accept") | isInertia]
               in Wai.responseLBS
                    st419
                    baseHdrs
                    (encode (object ["error" .= ("CSRF token mismatch." :: Text)]))
            else
              Wai.responseLBS
                st419
                [(hContentType, "text/html; charset=utf-8")]
                "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><title>419 Page Expired</title></head><body><p>CSRF token mismatch (419 Page Expired).</p></body></html>"

-- * Security response headers

data SecurityHeadersConfig = SecurityHeadersConfig
  { contentTypeOptions :: !ByteString
  , frameOptions :: !ByteString
  , referrerPolicy :: !ByteString
  , authCacheControl :: !ByteString
  , strictTransportSecurity :: !(Maybe ByteString)
  }
  deriving stock (Eq, Show)

defaultSecurityHeadersConfig :: SecurityHeadersConfig
defaultSecurityHeadersConfig =
  SecurityHeadersConfig
    { contentTypeOptions = "nosniff"
    , frameOptions = "DENY"
    , referrerPolicy = "strict-origin-when-cross-origin"
    , authCacheControl = "no-store, private"
    , strictTransportSecurity = Nothing
    }

hXContentTypeOptions
  , hXFrameOptions
  , hReferrerPolicy
  , hCacheControl
  , hStrictTransportSecurity
  , hSetCookie ::
    HeaderName
hXContentTypeOptions = "X-Content-Type-Options"
hXFrameOptions = "X-Frame-Options"
hReferrerPolicy = "Referrer-Policy"
hCacheControl = "Cache-Control"
hStrictTransportSecurity = "Strict-Transport-Security"
hSetCookie = "Set-Cookie"

withSecurityHeaders ::
  SecurityHeadersConfig ->
  (Wai.Request -> IO Bool) ->
  Wai.Middleware
withSecurityHeaders secHdrs isAuthed app req respond =
  app req $ \resp -> do
    let respHdrs = Wai.responseHeaders resp
        isHtmlOrInertia hdrs =
          lookup "X-Inertia" hdrs == Just "true"
            || maybe False ("text/html" `BS.isInfixOf`) (lookup hContentType hdrs)
        setsAnyCookie hdrs =
          any (\(k, _) -> k == hSetCookie) hdrs
        addDefaultHeader name val hdrs =
          case lookup name hdrs of
            Just _ -> hdrs
            Nothing -> (name, val) : hdrs
        setHeader name val hdrs =
          (name, val) : filter (\(k, _) -> k /= name) hdrs
        withHsts hdrs =
          case secHdrs.strictTransportSecurity of
            Just hstsVal -> addDefaultHeader hStrictTransportSecurity hstsVal hdrs
            Nothing -> hdrs
        withCoreHeaders hdrs =
          withHsts
            . addDefaultHeader hXContentTypeOptions secHdrs.contentTypeOptions
            . addDefaultHeader hXFrameOptions secHdrs.frameOptions
            . addDefaultHeader hReferrerPolicy secHdrs.referrerPolicy
            $ hdrs
    let respCode = statusCode (Wai.responseStatus resp)
        setsCookie = setsAnyCookie respHdrs
        hasCacheControl = isJust (lookup hCacheControl respHdrs)
        needsAuthCheck = isHtmlOrInertia respHdrs || not hasCacheControl
    mustNoStore <-
      if respCode < 500
        then
          if setsCookie
            then pure True
            else
              if needsAuthCheck
                then either (const True) id <$> try @SessionStoreUnavailable (isAuthed req)
                else pure False
        else pure False
    let transformHeaders hdrs =
          let withCore = withCoreHeaders hdrs
           in if mustNoStore
                then setHeader hCacheControl secHdrs.authCacheControl withCore
                else withCore
    respond (Wai.mapResponseHeaders transformHeaders resp)

-- * Per-route body size limits

data BodyLimitOverride = BodyLimitOverride
  { bloMethod :: !Method
  , bloPathMatcher :: !([Text] -> Bool)
  , bloMaxBytes :: !Int64
  , bloLabel :: !Text
  }

selectRouteBodyLimit :: Int64 -> [BodyLimitOverride] -> Wai.Request -> Int64
selectRouteBodyLimit defaultMax overrides req =
  case filter (\o -> o.bloMethod == Wai.requestMethod req && o.bloPathMatcher (Wai.pathInfo req)) overrides of
    (matched : _) -> matched.bloMaxBytes
    [] -> defaultMax

withRouteBodyLimits :: Int64 -> [BodyLimitOverride] -> Wai.Middleware
withRouteBodyLimits defaultMax overrides =
  withMaxRequestBodyPolicy (selectRouteBodyLimit defaultMax overrides)

-- * Runtime secret-leakage audit

data SecretAuditConfig = SecretAuditConfig
  { forbiddenKeySubstrings :: !(Set Text)
  , allowedExactKeys :: !(Set Text)
  , canarySecretValues :: ![Text]
  }
  deriving stock (Eq, Show)

data SecretLeakFinding
  = -- | JSON path + matched key name
    ForbiddenKeyLeak !Text !Text
  | -- | JSON path + canary label (does not echo raw secret)
    SecretValueLeak !Text !Text
  deriving stock (Eq, Show)

defaultSecretAuditConfig :: CoreConfig -> SecretAuditConfig
defaultSecretAuditConfig cfg =
  let rawSessionSec = TE.decodeUtf8Lenient (exposeSecret cfg.sessionSecret)
      rawDbUrl = TE.decodeUtf8Lenient (exposeDatabaseUrl cfg.databaseUrl)
      mDbPass = extractDatabasePassword rawDbUrl
      canaries =
        filter
          (\t -> T.length t >= 6)
          (rawSessionSec : rawDbUrl : [p | Just p <- [mDbPass]])
   in SecretAuditConfig
        { forbiddenKeySubstrings =
            Set.fromList
              [ "password_hash"
              , "passwordhash"
              , "session_secret"
              , "sessionsecret"
              , "database_url"
              , "databaseurl"
              , "session_id"
              , "sessionid"
              , "reset_token"
              , "resettoken"
              , "verification_token"
              , "verificationtoken"
              , "raw_token"
              , "private_key"
              , "secret_key"
              , "object_key"
              , "objectkey"
              ]
        , allowedExactKeys =
            Set.fromList
              [ "csrftoken"
              , "csrf_token"
              , "xsrf_token"
              ]
        , canarySecretValues = canaries
        }

extractDatabasePassword :: Text -> Maybe Text
extractDatabasePassword raw =
  case T.breakOn "://" raw of
    (_, afterScheme)
      | not (T.null afterScheme) ->
          let rest = T.drop 3 afterScheme
              (authority, pathAndQuery) = T.break (\c -> c == '/' || c == '?') rest
              mAuthPw =
                case T.breakOnEnd "@" authority of
                  ("", _) -> Nothing
                  (userInfoWithAt, _) ->
                    let userInfo = T.dropEnd 1 userInfoWithAt
                     in case T.breakOn ":" userInfo of
                          (_, afterColon)
                            | T.length afterColon > 1 ->
                                Just (T.drop 1 afterColon)
                          _ -> Nothing
              mQueryPw = extractUriQueryPassword pathAndQuery
           in case mAuthPw of
                Just pw -> Just pw
                Nothing -> mQueryPw
    _ -> extractLibpqPassword (T.dropWhile isSpace raw)
  where
    isPwKey :: Text -> Bool
    isPwKey k =
      let lower = T.toLower (T.strip k)
       in lower == "password" || lower == "sslpassword"

    extractUriQueryPassword :: Text -> Maybe Text
    extractUriQueryPassword pq =
      case T.breakOn "?" pq of
        (_, "") -> Nothing
        (_, qPart) ->
          let params = T.splitOn "&" (T.drop 1 qPart)
              findParam p =
                case T.breakOn "=" p of
                  (k, eqVal)
                    | isPwKey k && T.length eqVal > 1 ->
                        let rawVal = T.drop 1 eqVal
                            decoded = TE.decodeUtf8Lenient (urlDecode True (TE.encodeUtf8 rawVal))
                         in if T.null decoded then Nothing else Just decoded
                  _ -> Nothing
           in case mapMaybe findParam params of
                (pw : _) -> Just pw
                [] -> Nothing

    extractLibpqPassword :: Text -> Maybe Text
    extractLibpqPassword t
      | T.null t = Nothing
      | otherwise =
          let (key, rest1) = T.break (\c -> isSpace c || c == '=') t
              restAfterKey = T.dropWhile isSpace rest1
           in case T.uncons restAfterKey of
                Just ('=', afterEq) ->
                  let valStart = T.dropWhile isSpace afterEq
                      (valTok, remaining) = consumeLibpqValue valStart
                   in if isPwKey key && not (T.null valTok)
                        then Just valTok
                        else extractLibpqPassword (T.dropWhile isSpace remaining)
                _ -> extractLibpqPassword restAfterKey

    consumeLibpqValue :: Text -> (Text, Text)
    consumeLibpqValue s =
      case T.uncons s of
        Just ('\'', afterQuote) -> consumeSingleQuoted afterQuote ""
        _ -> T.break isSpace s

    consumeSingleQuoted :: Text -> Text -> (Text, Text)
    consumeSingleQuoted s acc =
      case T.uncons s of
        Nothing -> (acc, "")
        Just ('\\', rest) ->
          case T.uncons rest of
            Nothing -> (acc <> "\\", "")
            Just (escaped, rest') -> consumeSingleQuoted rest' (acc <> T.singleton escaped)
        Just ('\'', rest) -> (acc, rest)
        Just (c, rest) -> consumeSingleQuoted rest (acc <> T.singleton c)

assertNoSecretLeak :: SecretAuditConfig -> Value -> Either [SecretLeakFinding] ()
assertNoSecretLeak cfg rootVal =
  let forbiddenList = map T.toLower (Set.toList cfg.forbiddenKeySubstrings)
      allowedSet = Set.map T.toLower cfg.allowedExactKeys
      canaries =
        [ (T.pack ("canary#" <> show idx), val)
        | (idx, val) <- zip [1 :: Int ..] cfg.canarySecretValues
        , not (T.null val)
        ]
      go :: Text -> Value -> [SecretLeakFinding]
      go path val =
        case val of
          Object km -> concatMap (checkEntry path) (KM.toAscList km)
          Array vec ->
            concat
              [ go (path <> "[" <> T.pack (show idx) <> "]") item
              | (idx, item) <- zip [0 :: Int ..] (toList vec)
              ]
          String txt ->
            [ SecretValueLeak path label
            | (label, needle) <- canaries
            , needle `T.isInfixOf` txt
            ]
          _ -> []
      checkEntry path (k, v) =
        let kTxt = Key.toText k
            lowerK = T.toLower kTxt
            nextPath = if T.null path then kTxt else path <> "." <> kTxt
            keyFindings =
              if Set.member lowerK allowedSet
                then []
                else
                  if any (`T.isInfixOf` lowerK) forbiddenList
                    then [ForbiddenKeyLeak nextPath kTxt]
                    else []
         in keyFindings <> go nextPath v
      findings = go "" rootVal
   in if null findings then Right () else Left findings

-- * Composed default browser security stack

data BrowserSecurityConfig = BrowserSecurityConfig
  { coreConfig :: !CoreConfig
  , parsedProxyCidrs :: ![ParsedCidr]
  , sessionStore :: !SessionStore
  , logger :: !Logger
  , securityHeaders :: !SecurityHeadersConfig
  , bodyLimitOverrides :: ![BodyLimitOverride]
  , csrfExemptMatcher :: !(Wai.Request -> Bool)
  , isRequestAuthed :: !(Wai.Request -> IO Bool)
  , csrfErrorResponseHook :: !(Maybe (Wai.Request -> IO (Maybe Wai.Response)))
  }

defaultBrowserSecurityConfig ::
  CoreConfig ->
  [ParsedCidr] ->
  SessionStore ->
  Logger ->
  (Wai.Request -> IO Bool) ->
  BrowserSecurityConfig
defaultBrowserSecurityConfig cfg cidrs store logger isAuthed =
  let hstsVal =
        if cfg.appEnv == Production
          && effectiveSecureCookies cfg.appEnv ("https://" `T.isPrefixOf` T.toLower cfg.appBaseUrl)
          && "https://" `T.isPrefixOf` T.toLower cfg.appBaseUrl
          then Just "max-age=31536000; includeSubDomains"
          else Nothing
   in BrowserSecurityConfig
        { coreConfig = cfg
        , parsedProxyCidrs = cidrs
        , sessionStore = store
        , logger = logger
        , securityHeaders = defaultSecurityHeadersConfig {strictTransportSecurity = hstsVal}
        , bodyLimitOverrides = []
        , csrfExemptMatcher = const False
        , isRequestAuthed = isAuthed
        , csrfErrorResponseHook = Nothing
        }

isRequestSessionAuthenticated :: CoreConfig -> SessionStore -> Wai.Request -> IO Bool
isRequestSessionAuthenticated cfg store req = do
  mPostAuth <- lookupRequestPostAuthState req
  case mPostAuth of
    Just authed -> pure authed
    Nothing -> do
      mSess <- loadRequestSessionMemoized store cfg.sessionSecret req
      pure (maybe False (\(_, rec) -> isJust rec.accountId) mSess)

withBrowserCsrfAndBodyLimits :: BrowserSecurityConfig -> Wai.Middleware
withBrowserCsrfAndBodyLimits cfg =
  withRouteBodyLimits cfg.coreConfig.server.maxRequestBodyBytes cfg.bodyLimitOverrides
    . verifyBrowserCsrfMiddleware cfg

withBrowserSecurityDefaults :: BrowserSecurityConfig -> Wai.Middleware
withBrowserSecurityDefaults cfg =
  withRequestSessionMemoization
    . withRouteBodyLimits cfg.coreConfig.server.maxRequestBodyBytes cfg.bodyLimitOverrides
    . withSecurityHeaders cfg.securityHeaders cfg.isRequestAuthed
    . verifyBrowserCsrfMiddleware cfg
