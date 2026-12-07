{- |
Module      : Haskavel.Inertia.Ssr
Description : Transport-free opt-in SSR hook types, 2 MiB response validator, loopback URL check, and circuit breaker.
License     : MIT

Provides the transport-free 'SsrRenderer' callback contract injected into
'Haskavel.Inertia.InertiaRuntime' without adding HTTP, TLS, or JS runtime
dependencies to @haskavel-inertia@. Concrete HTTP/Unix-socket clients live in
application code (e.g., @starter/app/InertiaSsrClient.hs@).
-}
module Haskavel.Inertia.Ssr (
  SsrPage (..),
  SsrError (..),
  SsrRenderer,
  maxSsrResponseBytes,
  parseSsrPageBytes,
  isLoopbackSsrEndpoint,
  injectSsrIntoHtml,
  SsrCircuitBreakerConfig (..),
  defaultSsrCircuitBreakerConfig,
  SsrCircuitBreaker,
  newSsrCircuitBreaker,
  withSsrCircuitBreaker,
) where

import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  fromException,
  mask,
  onException,
  throwIO,
  try,
 )
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.:))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isControl, isDigit)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Haskavel.Services (Clock (..))
import Text.Read (readMaybe)

-- | Validated SSR daemon response payload (@{ "head": [...], "body": "..." }@).
data SsrPage = SsrPage
  { ssrHead :: ![Text]
  , ssrBody :: !Text
  }
  deriving stock (Eq, Show)

instance FromJSON SsrPage where
  parseJSON = withObject "SsrPage" $ \o -> do
    headItems <- o .: "head"
    bodyTxt <- o .: "body"
    pure SsrPage {ssrHead = headItems, ssrBody = bodyTxt}

-- | Typed SSR failures that trigger clean fail-open fallback to client-side rendering.
data SsrError
  = SsrDisabled
  | SsrCircuitOpen
  | SsrTimeout !Int
  | SsrRemoteRejected !Text
  | SsrPayloadTooLarge !Int !Int
  | SsrInvalidResponse !Text
  | SsrTransportError !Text
  deriving stock (Eq, Show)

instance Exception SsrError

-- | Transport-free SSR callback invoked by 'Haskavel.Inertia.InertiaRuntime'.
type SsrRenderer = Value -> IO (Either SsrError SsrPage)

-- | Maximum allowed SSR daemon HTTP response size (2 MiB).
maxSsrResponseBytes :: Int
maxSsrResponseBytes = 2 * 1024 * 1024

{- | Strictly validates an SSR response byte payload against the 2 MiB ceiling
and the required @{ "head": [string], "body": string }@ JSON schema.
-}
parseSsrPageBytes :: ByteString -> Either SsrError SsrPage
parseSsrPageBytes raw
  | BS.length raw > maxSsrResponseBytes =
      Left (SsrPayloadTooLarge (BS.length raw) maxSsrResponseBytes)
  | otherwise =
      case eitherDecodeStrict' @SsrPage raw of
        Left err -> Left (SsrInvalidResponse (T.pack err))
        Right ssrPage -> Right ssrPage

{- | Returns 'True' only for loopback HTTP endpoints (@127.0.0.1@, @localhost@,
@[::1]@) with no RFC 3986 userinfo (@\@@) and valid optional port @1..65535@,
or non-empty local @unix://@ socket paths without whitespace or control characters.
Used in Production unless remote SSR is explicitly opted in.
-}
isLoopbackSsrEndpoint :: Text -> Bool
isLoopbackSsrEndpoint raw =
  let trimmed = T.strip raw
      lower = T.toLower trimmed
   in not (T.null trimmed)
        && not (T.any (\c -> isControl c || c == ' ') trimmed)
        && ( isValidUnixEndpoint lower
               || matchesHttpHost "127.0.0.1" lower
               || matchesHttpHost "localhost" lower
               || matchesHttpHost "[::1]" lower
           )
  where
    isValidUnixEndpoint :: Text -> Bool
    isValidUnixEndpoint url =
      case T.stripPrefix "unix://" url of
        Nothing -> False
        Just rest ->
          let (sockPath, _) = T.breakOn "|" rest
           in not (T.null sockPath)

    matchesHttpHost :: Text -> Text -> Bool
    matchesHttpHost host url =
      case T.stripPrefix ("http://" <> host) url of
        Nothing -> False
        Just rest
          | T.null rest -> True
          | "/" `T.isPrefixOf` rest -> True
          | ":" `T.isPrefixOf` rest ->
              let (portTxt, afterPort) = T.breakOn "/" (T.drop 1 rest)
               in (T.null afterPort || "/" `T.isPrefixOf` afterPort)
                    && not (T.null portTxt)
                    && T.length portTxt <= 5
                    && T.all isDigit portTxt
                    && case readMaybe @Int (T.unpack portTxt) of
                      Just p -> p >= 1 && p <= 65535
                      Nothing -> False
          | otherwise -> False

{- | Injects validated SSR @head@ markup immediately before @\</head\>@ and
replaces the empty @\<div id="app"\>\</div\>@ mount point with @ssrBody@.
-}
injectSsrIntoHtml :: SsrPage -> LazyByteString -> LazyByteString
injectSsrIntoHtml ssrPage rawHtml =
  let htmlBytes = LBS.toStrict rawHtml
      headInsert = TE.encodeUtf8 (T.concat ssrPage.ssrHead)
      bodyInsert = TE.encodeUtf8 ssrPage.ssrBody
      withHead =
        if BS.null headInsert
          then htmlBytes
          else replaceFirst "</head>" (headInsert <> "</head>") htmlBytes
      withBody = replaceFirst "<div id=\"app\"></div>" bodyInsert withHead
   in LBS.fromStrict withBody
  where
    replaceFirst :: ByteString -> ByteString -> ByteString -> ByteString
    replaceFirst needle replacement haystack =
      let (prefix, rest) = BS.breakSubstring needle haystack
       in if BS.null rest
            then haystack
            else prefix <> replacement <> BS.drop (BS.length needle) rest

data SsrCircuitBreakerConfig = SsrCircuitBreakerConfig
  { ssrFailureThreshold :: !Int
  , ssrCooldownMs :: !Int
  }
  deriving stock (Eq, Show)

defaultSsrCircuitBreakerConfig :: SsrCircuitBreakerConfig
defaultSsrCircuitBreakerConfig =
  SsrCircuitBreakerConfig
    { ssrFailureThreshold = 3
    , ssrCooldownMs = 30_000
    }

data BreakerState = BreakerState
  { consecutiveFailures :: !Int
  , openUntilNsec :: !(Maybe Word64)
  , probeInFlight :: !Bool
  }

data SsrCircuitBreaker = SsrCircuitBreaker
  { breakerClock :: !Clock
  , breakerConfig :: !SsrCircuitBreakerConfig
  , breakerStateRef :: !(IORef BreakerState)
  }

newSsrCircuitBreaker :: Clock -> SsrCircuitBreakerConfig -> IO SsrCircuitBreaker
newSsrCircuitBreaker clock cfg = do
  ref <- newIORef (BreakerState 0 Nothing False)
  pure
    SsrCircuitBreaker
      { breakerClock = clock
      , breakerConfig =
          cfg
            { ssrFailureThreshold = max 1 cfg.ssrFailureThreshold
            , ssrCooldownMs = max 1 cfg.ssrCooldownMs
            }
      , breakerStateRef = ref
      }

{- | Wraps an 'SsrRenderer' with a fail-open circuit breaker. While open, makes
zero calls to the underlying renderer and returns @Left SsrCircuitOpen@
immediately until the cooldown window elapses, after which a single half-open
probe is admitted until it settles.
-}
withSsrCircuitBreaker :: SsrCircuitBreaker -> SsrRenderer -> SsrRenderer
withSsrCircuitBreaker breaker inner envelope = do
  nowNs <- breaker.breakerClock.monotonicNsec
  mask $ \restore -> do
    admission <-
      atomicModifyIORef' breaker.breakerStateRef $ \st ->
        case st.openUntilNsec of
          Nothing -> (st, Right False)
          Just untilNs
            | nowNs < untilNs -> (st, Left SsrCircuitOpen)
            | st.probeInFlight -> (st, Left SsrCircuitOpen)
            | otherwise -> (st {probeInFlight = True}, Right True)
    case admission of
      Left openErr -> pure (Left openErr)
      Right isProbe -> do
        let releaseProbeIfAsync =
              if isProbe
                then atomicModifyIORef' breaker.breakerStateRef (\cur -> (cur {probeInFlight = False}, ()))
                else pure ()
        outcome <- restore (try @SomeException (inner envelope)) `onException` releaseProbeIfAsync
        case outcome of
          Left ex
            | Just (_ :: SomeAsyncException) <- fromException ex -> do
                releaseProbeIfAsync
                throwIO ex
            | otherwise -> do
                recordFailure isProbe
                pure (Left (SsrTransportError "SSR renderer raised an unexpected error"))
          Right (Left err) -> do
            recordFailure isProbe
            pure (Left err)
          Right (Right ssrPage) -> do
            atomicModifyIORef' breaker.breakerStateRef (\_ -> (BreakerState 0 Nothing False, ()))
            pure (Right ssrPage)
  where
    cooldownNs :: Word64
    cooldownNs = fromIntegral breaker.breakerConfig.ssrCooldownMs * 1_000_000

    recordFailure :: Bool -> IO ()
    recordFailure isProbe = do
      failNs <- breaker.breakerClock.monotonicNsec
      atomicModifyIORef' breaker.breakerStateRef $ \cur ->
        let nextFails = cur.consecutiveFailures + 1
            nextOpen =
              if isProbe || nextFails >= breaker.breakerConfig.ssrFailureThreshold
                then Just (failNs + cooldownNs)
                else cur.openUntilNsec
            nextProbe = if isProbe then False else cur.probeInFlight
         in (BreakerState nextFails nextOpen nextProbe, ())
