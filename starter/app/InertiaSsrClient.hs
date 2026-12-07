{- |
Module      : InertiaSsrClient
Description : Hardened opt-in HTTP/1.1 and Unix-socket Inertia SSR client for the starter app.
License     : MIT

Implements an opt-in concrete 'SsrRenderer' using @network@ sockets (keeping
zero TLS/HTTP client dependencies in the default build plan). Enforces
loopback/Unix-socket restriction in Production unless explicitly overridden,
strict per-request timeout bounded below the WAI request timeout, a 2 MiB
response body cap, JSON schema validation via 'parseSsrPageBytes', and
fail-open circuit breaking via 'withSsrCircuitBreaker'.
-}
module InertiaSsrClient (
  InertiaSsrConfig (..),
  SsrTarget (..),
  defaultInertiaSsrConfig,
  parseSsrTarget,
  parseInertiaSsrConfigForMode,
  newHttpSsrRenderer,
) where

import Control.Exception (
  SomeAsyncException,
  SomeException,
  bracket,
  bracketOnError,
  fromException,
  throwIO,
  try,
 )
import Data.Aeson (Value)
import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isControl, isDigit, isHexDigit, toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Haskavel.Config (
  AppEnvMode (..),
  ConfigError (..),
  ConfigErrorKind (..),
  ConfigSource,
  ConfigSourceKind (..),
  defBool,
  defPositiveInt,
  defText,
  runEnvReader,
 )
import Haskavel.Inertia.Ssr (
  SsrCircuitBreakerConfig (..),
  SsrError (..),
  SsrPage,
  SsrRenderer,
  defaultSsrCircuitBreakerConfig,
  isLoopbackSsrEndpoint,
  maxSsrResponseBytes,
  newSsrCircuitBreaker,
  parseSsrPageBytes,
  withSsrCircuitBreaker,
 )
import Haskavel.Services (Clock)
import Network.Socket (
  AddrInfo (..),
  AddrInfoFlag (..),
  Family (AF_UNIX),
  SockAddr (SockAddrUnix),
  Socket,
  SocketType (Stream),
  close,
  connect,
  defaultHints,
  defaultProtocol,
  getAddrInfo,
  socket,
 )
import Network.Socket.ByteString (recv, sendAll)
import Numeric (readHex)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data InertiaSsrConfig = InertiaSsrConfig
  { ssrEnabled :: !Bool
  , ssrEndpoint :: !Text
  , ssrTimeoutMs :: !Int
  , ssrAllowRemoteInProduction :: !Bool
  , ssrBreakerConfig :: !SsrCircuitBreakerConfig
  }
  deriving stock (Eq, Show)

data SsrTarget
  = SsrHttpEndpoint !Text !Int !Text
  | SsrUnixSocket !FilePath !Text
  deriving stock (Eq, Show)

defaultInertiaSsrConfig :: InertiaSsrConfig
defaultInertiaSsrConfig =
  InertiaSsrConfig
    { ssrEnabled = False
    , ssrEndpoint = "http://127.0.0.1:13714/render"
    , ssrTimeoutMs = 500
    , ssrAllowRemoteInProduction = False
    , ssrBreakerConfig = defaultSsrCircuitBreakerConfig
    }

maxSsrHeaderBytes :: Int
maxSsrHeaderBytes = 16 * 1024

hasUnsafeControlChars :: Text -> Bool
hasUnsafeControlChars = T.any (\c -> isControl c || c == ' ')

{- | Parses an SSR endpoint URL into an HTTP/1.1 TCP target (@http://host[:port][/path]@)
or a local Unix domain socket target (@unix:///path/to/sock@ or @unix:///path/to/sock|/render@).
-}
parseSsrTarget :: Text -> Either Text SsrTarget
parseSsrTarget raw =
  let trimmed = T.strip raw
      lowerPrefix = T.toLower (T.take 7 trimmed)
   in if T.null trimmed || hasUnsafeControlChars trimmed
        then Left "INERTIA_SSR_URL must be a valid non-empty URL without whitespace or control characters."
        else
          if lowerPrefix == "unix://"
            then
              let rest = T.drop 7 trimmed
                  (sockPathTxt, rawReqPath) = T.breakOn "|" rest
                  reqPath =
                    case T.stripPrefix "|" rawReqPath of
                      Nothing -> "/render"
                      Just "" -> "/render"
                      Just p -> if "/" `T.isPrefixOf` p then p else "/" <> p
               in if T.null sockPathTxt
                    then Left "INERTIA_SSR_URL unix:// endpoint must include a socket path."
                    else Right (SsrUnixSocket (T.unpack sockPathTxt) reqPath)
            else
              if lowerPrefix == "http://"
                then
                  let afterScheme = T.drop 7 trimmed
                      (authority, pathPart) = T.breakOn "/" afterScheme
                      reqPath = if T.null pathPart then "/render" else pathPart
                   in if "@" `T.isInfixOf` authority
                        then Left "INERTIA_SSR_URL must not contain userinfo (@) in the authority component."
                        else case parseHostPort authority of
                          Left err -> Left err
                          Right (host, port) -> Right (SsrHttpEndpoint host port reqPath)
                else Left "INERTIA_SSR_URL must start with http:// or unix://."

parseHostPort :: Text -> Either Text (Text, Int)
parseHostPort authority
  | T.null authority = Left "INERTIA_SSR_URL must include a host."
  | "[" `T.isPrefixOf` authority =
      case T.breakOn "]" (T.drop 1 authority) of
        (ipv6Host, rest)
          | T.null ipv6Host || T.null rest ->
              Left "INERTIA_SSR_URL has a malformed IPv6 host."
          | otherwise ->
              let afterBracket = T.drop 1 rest
               in if T.null afterBracket
                    then Right (ipv6Host, 80)
                    else case T.stripPrefix ":" afterBracket of
                      Just portTxt -> parsePort ipv6Host portTxt
                      Nothing -> Left "INERTIA_SSR_URL has unexpected characters after IPv6 host."
  | otherwise =
      case T.breakOn ":" authority of
        (host, "") -> Right (host, 80)
        (host, portWithColon) ->
          if T.null host
            then Left "INERTIA_SSR_URL must include a host before port."
            else parsePort host (T.drop 1 portWithColon)
  where
    parsePort :: Text -> Text -> Either Text (Text, Int)
    parsePort host portTxt =
      case readMaybe @Int (T.unpack portTxt) of
        Just p | p >= 1 && p <= 65535 -> Right (host, p)
        _ -> Left "INERTIA_SSR_URL port must be an integer between 1 and 65535."

{- | Reads and validates starter Inertia SSR configuration against the active
environment mode and the server request timeout (in seconds).
-}
parseInertiaSsrConfigForMode ::
  AppEnvMode ->
  Int ->
  ConfigSource ->
  Either [ConfigError] InertiaSsrConfig
parseInertiaSsrConfigForMode mode requestTimeoutSeconds src = do
  cfg <-
    runEnvReader src $
      InertiaSsrConfig
        <$> defBool "INERTIA_SSR_ENABLED" False
        <*> defText "INERTIA_SSR_URL" defaultInertiaSsrConfig.ssrEndpoint
        <*> defPositiveInt "INERTIA_SSR_TIMEOUT_MS" defaultInertiaSsrConfig.ssrTimeoutMs
        <*> defBool "INERTIA_SSR_ALLOW_REMOTE" False
        <*> ( SsrCircuitBreakerConfig
                <$> defPositiveInt
                  "INERTIA_SSR_FAILURE_THRESHOLD"
                  defaultSsrCircuitBreakerConfig.ssrFailureThreshold
                <*> defPositiveInt
                  "INERTIA_SSR_COOLDOWN_MS"
                  defaultSsrCircuitBreakerConfig.ssrCooldownMs
            )
  if not cfg.ssrEnabled
    then Right cfg
    else
      let maxTimeoutMs = max 1 (requestTimeoutSeconds * 1000)
          endpointErrs =
            case parseSsrTarget cfg.ssrEndpoint of
              Left msg ->
                [ ConfigError
                    { errKind = InvalidEnvValue
                    , errKey = "INERTIA_SSR_URL"
                    , errSource = SourceProcessEnv
                    , errExpected = "http://host[:port][/path] or unix:///path/to/sock"
                    , errMessage = msg
                    , errRedacted = False
                    }
                ]
              Right _ -> []
          loopbackErrs =
            if mode == Production
              && not cfg.ssrAllowRemoteInProduction
              && not (isLoopbackSsrEndpoint cfg.ssrEndpoint)
              then
                [ ConfigError
                    { errKind = UnsafeProductionDefault
                    , errKey = "INERTIA_SSR_URL"
                    , errSource = SourceProcessEnv
                    , errExpected = "loopback http:// or unix:// endpoint (or INERTIA_SSR_ALLOW_REMOTE=true)"
                    , errMessage =
                        "Production Inertia SSR requires a loopback HTTP endpoint (127.0.0.1, localhost, [::1]) or unix:// socket unless INERTIA_SSR_ALLOW_REMOTE=true."
                    , errRedacted = False
                    }
                ]
              else []
          timeoutErrs =
            if cfg.ssrTimeoutMs >= maxTimeoutMs
              then
                [ ConfigError
                    { errKind = InvalidEnvValue
                    , errKey = "INERTIA_SSR_TIMEOUT_MS"
                    , errSource = SourceProcessEnv
                    , errExpected = "positive integer strictly less than SERVER_REQUEST_TIMEOUT * 1000"
                    , errMessage =
                        "INERTIA_SSR_TIMEOUT_MS ("
                          <> T.pack (show cfg.ssrTimeoutMs)
                          <> "ms) must be strictly less than SERVER_REQUEST_TIMEOUT ("
                          <> T.pack (show requestTimeoutSeconds)
                          <> "s)."
                    , errRedacted = False
                    }
                ]
              else []
          allErrs = endpointErrs <> loopbackErrs <> timeoutErrs
       in if null allErrs then Right cfg else Left allErrs

{- | Builds an opt-in circuit-broken HTTP/1.1 or Unix-socket 'SsrRenderer'.
Never throws synchronous transport errors; returns 'Left' 'SsrError' so
'Haskavel.Inertia' fails open to client-side rendering cleanly.
-}
newHttpSsrRenderer :: Clock -> InertiaSsrConfig -> IO SsrRenderer
newHttpSsrRenderer clock cfg
  | not cfg.ssrEnabled = pure (const (pure (Left SsrDisabled)))
  | otherwise =
      case parseSsrTarget cfg.ssrEndpoint of
        Left errMsg -> pure (const (pure (Left (SsrRemoteRejected errMsg))))
        Right target -> do
          breaker <- newSsrCircuitBreaker clock cfg.ssrBreakerConfig
          pure (withSsrCircuitBreaker breaker (postSsrEnvelope target cfg.ssrTimeoutMs))

postSsrEnvelope :: SsrTarget -> Int -> Value -> IO (Either SsrError SsrPage)
postSsrEnvelope target timeoutMs envelope = do
  let reqBody = LBS.toStrict (Aeson.encode envelope)
      (hostHdr, reqPath) =
        case target of
          SsrHttpEndpoint host port path ->
            let formattedHost =
                  if ":" `T.isInfixOf` host then "[" <> host <> "]" else host
             in (formattedHost <> ":" <> T.pack (show port), path)
          SsrUnixSocket _ path -> ("localhost", path)
      reqBytes =
        LBS.toStrict . Builder.toLazyByteString $
          Builder.byteString "POST "
            <> Builder.byteString (TE.encodeUtf8 reqPath)
            <> Builder.byteString " HTTP/1.1\r\nHost: "
            <> Builder.byteString (TE.encodeUtf8 hostHdr)
            <> Builder.byteString
              "\r\nContent-Type: application/json; charset=utf-8\r\nAccept: application/json\r\nConnection: close\r\nContent-Length: "
            <> Builder.intDec (BS.length reqBody)
            <> Builder.byteString "\r\n\r\n"
            <> Builder.byteString reqBody
  outcome <-
    try @SomeException $
      timeout (max 1 timeoutMs * 1000) $
        bracket (openTargetSocket target) close $ \sock -> do
          sendAll sock reqBytes
          readBoundedHttpResponse sock
  case outcome of
    Left ex
      | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
      | otherwise -> pure (Left (SsrTransportError "SSR daemon connection failed."))
    Right Nothing -> pure (Left (SsrTimeout timeoutMs))
    Right (Just res) -> pure res

openTargetSocket :: SsrTarget -> IO Socket
openTargetSocket (SsrUnixSocket sockPath _) =
  bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
    connect sock (SockAddrUnix sockPath)
    pure sock
openTargetSocket (SsrHttpEndpoint host port _) = do
  let hints = defaultHints {addrSocketType = Stream, addrFlags = [AI_ADDRCONFIG]}
  addrs <- getAddrInfo (Just hints) (Just (T.unpack host)) (Just (show port))
  case addrs of
    [] -> ioError (userError "Failed to resolve SSR host.")
    _ -> tryAddrs addrs
  where
    tryAddrs :: [AddrInfo] -> IO Socket
    tryAddrs [] = ioError (userError "Failed to connect to SSR host.")
    tryAddrs [addr] = connectOne addr
    tryAddrs (addr : rest) = do
      res <- try @SomeException (connectOne addr)
      case res of
        Right sock -> pure sock
        Left ex
          | Just (_ :: SomeAsyncException) <- fromException ex -> throwIO ex
          | otherwise -> tryAddrs rest

    connectOne :: AddrInfo -> IO Socket
    connectOne addr =
      bracketOnError
        (socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr))
        close
        (\sock -> connect sock (addrAddress addr) >> pure sock)

readBoundedHttpResponse :: Socket -> IO (Either SsrError SsrPage)
readBoundedHttpResponse sock = do
  eHdrs <- readHeadersLoop sock BS.empty
  case eHdrs of
    Left err -> pure (Left err)
    Right (rawHeaderBlock, initialBodyBytes) ->
      case parseHttpResponseHead rawHeaderBlock of
        Left err -> pure (Left err)
        Right (isChunked, mContentLen) ->
          case mContentLen of
            Just cl
              | cl > maxSsrResponseBytes ->
                  pure (Left (SsrPayloadTooLarge cl maxSsrResponseBytes))
            _
              | isChunked -> do
                  eBody <- readChunkedBody sock initialBodyBytes
                  pure (eBody >>= parseSsrPageBytes)
              | otherwise -> do
                  eBody <- readBoundedBody sock mContentLen initialBodyBytes
                  pure (eBody >>= parseSsrPageBytes)

readHeadersLoop :: Socket -> ByteString -> IO (Either SsrError (ByteString, ByteString))
readHeadersLoop sock acc =
  case BS.breakSubstring "\r\n\r\n" acc of
    (hdrs, rest)
      | not (BS.null rest) ->
          if BS.length hdrs > maxSsrHeaderBytes
            then pure (Left (SsrInvalidResponse "SSR response headers exceeded 16 KiB limit."))
            else pure (Right (hdrs, BS.drop 4 rest))
      | BS.length acc > maxSsrHeaderBytes ->
          pure (Left (SsrInvalidResponse "SSR response headers exceeded 16 KiB limit."))
      | otherwise -> do
          chunk <- recv sock 4096
          if BS.null chunk
            then pure (Left (SsrInvalidResponse "SSR daemon closed connection before HTTP headers completed."))
            else readHeadersLoop sock (acc <> chunk)

parseHttpResponseHead :: ByteString -> Either SsrError (Bool, Maybe Int)
parseHttpResponseHead raw =
  case BS8.lines (BS8.filter (/= '\r') raw) of
    [] -> Left (SsrInvalidResponse "Empty HTTP response from SSR daemon.")
    (statusLine : hdrLines) ->
      case BS8.words statusLine of
        (proto : codeBs : _)
          | "HTTP/1." `BS.isPrefixOf` proto && codeBs == "200" -> do
              let parsedHdrs =
                    [ (BS8.map toLower (BS8.strip k), BS8.strip (BS.drop 1 v))
                    | line <- hdrLines
                    , let (k, v) = BS8.break (== ':') line
                    , not (BS.null v)
                    ]
                  isChunked =
                    any
                      (\(k, v) -> k == "transfer-encoding" && "chunked" `BS.isInfixOf` BS8.map toLower v)
                      parsedHdrs
              mContentLen <-
                case lookup "content-length" parsedHdrs of
                  Nothing -> Right Nothing
                  Just clBs
                    | not (BS.null clBs) && BS8.all isDigit clBs ->
                        if BS.length clBs > 18
                          then Left (SsrPayloadTooLarge (maxSsrResponseBytes + 1) maxSsrResponseBytes)
                          else case readMaybe @Integer (BS8.unpack clBs) of
                            Just clInt
                              | clInt > fromIntegral maxSsrResponseBytes ->
                                  Left
                                    (SsrPayloadTooLarge (fromIntegral (min clInt (fromIntegral (maxBound :: Int)))) maxSsrResponseBytes)
                              | clInt >= 0 -> Right (Just (fromIntegral clInt))
                            _ -> Left (SsrInvalidResponse "Invalid Content-Length header from SSR daemon.")
                    | otherwise ->
                        Left (SsrInvalidResponse "Malformed Content-Length header from SSR daemon.")
              Right (isChunked, mContentLen)
          | otherwise ->
              Left (SsrInvalidResponse ("SSR daemon returned non-200 status: " <> TE.decodeUtf8Lenient codeBs))
        _ -> Left (SsrInvalidResponse "Malformed HTTP status line from SSR daemon.")

readBoundedBody :: Socket -> Maybe Int -> ByteString -> IO (Either SsrError ByteString)
readBoundedBody sock mContentLen initial = go [initial] (BS.length initial)
  where
    go :: [ByteString] -> Int -> IO (Either SsrError ByteString)
    go revChunks total
      | total > maxSsrResponseBytes =
          pure (Left (SsrPayloadTooLarge total maxSsrResponseBytes))
      | Just expected <- mContentLen
      , total >= expected =
          pure (Right (BS.take expected (BS.concat (reverse revChunks))))
      | otherwise = do
          chunk <- recv sock 16384
          if BS.null chunk
            then case mContentLen of
              Just expected
                | total < expected ->
                    pure (Left (SsrInvalidResponse "Truncated HTTP body from SSR daemon."))
              _ ->
                pure (Right (BS.concat (reverse revChunks)))
            else go (chunk : revChunks) (total + BS.length chunk)

readChunkedBody :: Socket -> ByteString -> IO (Either SsrError ByteString)
readChunkedBody sock initial = loop initial [] 0
  where
    loop :: ByteString -> [ByteString] -> Int -> IO (Either SsrError ByteString)
    loop buf revAcc total = do
      eLine <- takeCrlfLine buf
      case eLine of
        Left err -> pure (Left err)
        Right (sizeLine, afterSize) ->
          case parseChunkSizeLine sizeLine of
            Left err -> pure (Left err)
            Right 0 -> pure (Right (BS.concat (reverse revAcc)))
            Right chunkLenInt
              | chunkLenInt > fromIntegral (maxSsrResponseBytes - total) ->
                  pure (Left (SsrPayloadTooLarge (maxSsrResponseBytes + 1) maxSsrResponseBytes))
              | otherwise -> do
                  let chunkLen = fromIntegral chunkLenInt :: Int
                  eData <- takeExact (chunkLen + 2) afterSize
                  case eData of
                    Left err -> pure (Left err)
                    Right (chunkWithCrlf, rest) ->
                      let (chunkBytes, trailingCrlf) = BS.splitAt chunkLen chunkWithCrlf
                       in if trailingCrlf /= "\r\n"
                            then pure (Left (SsrInvalidResponse "Malformed chunk terminator in SSR response."))
                            else loop rest (chunkBytes : revAcc) (total + chunkLen)

    parseChunkSizeLine :: ByteString -> Either SsrError Integer
    parseChunkSizeLine sizeLine =
      let trimmed = BS8.strip sizeLine
          (hexPart, afterHex) = BS8.span isHexDigit trimmed
          trimmedAfter = BS8.strip afterHex
          validTrailing = BS.null trimmedAfter || BS8.take 1 trimmedAfter == ";"
       in if BS.null hexPart || not validTrailing
            then Left (SsrInvalidResponse "Malformed chunk size in SSR chunked response.")
            else
              if BS.length hexPart > 16
                then Left (SsrPayloadTooLarge (maxSsrResponseBytes + 1) maxSsrResponseBytes)
                else case readHex @Integer (BS8.unpack hexPart) of
                  [(n, "")] | n >= 0 -> Right n
                  _ -> Left (SsrInvalidResponse "Malformed chunk size in SSR chunked response.")

    takeCrlfLine :: ByteString -> IO (Either SsrError (ByteString, ByteString))
    takeCrlfLine buf =
      case BS.breakSubstring "\r\n" buf of
        (line, rest)
          | not (BS.null rest) -> pure (Right (line, BS.drop 2 rest))
          | BS.length buf > 1024 ->
              pure (Left (SsrInvalidResponse "Overlong chunk header in SSR response."))
          | otherwise -> do
              more <- recv sock 4096
              if BS.null more
                then pure (Left (SsrInvalidResponse "Truncated chunked SSR response."))
                else takeCrlfLine (buf <> more)

    takeExact :: Int -> ByteString -> IO (Either SsrError (ByteString, ByteString))
    takeExact needed initialBuf = go [initialBuf] (BS.length initialBuf)
      where
        go revChunks total
          | total >= needed =
              pure (Right (BS.splitAt needed (BS.concat (reverse revChunks))))
          | otherwise = do
              more <- recv sock 16384
              if BS.null more
                then pure (Left (SsrInvalidResponse "Truncated chunk body in SSR response."))
                else go (more : revChunks) (total + BS.length more)
