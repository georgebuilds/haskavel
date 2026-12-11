module Haskavel.Core.Lifecycle (
  ResourceScope,
  newResourceScope,
  registerCleanup,
  acquireInScope,
  releaseResourceScope,
  withResourceScope,
  ShutdownHandle,
  DrainResult (..),
  newShutdownHandle,
  markDraining,
  requestShutdown,
  isShuttingDown,
  waitForShutdown,
  waitForShutdownOrDelay,
  currentInFlightCount,
  spawnScopedTask,
  drainInFlight,
  isHealthProbeRequest,
  trackInFlightMiddlewareWithBypass,
  trackInFlightMiddleware,
  withRequestTimeout,
  withRequestTimeoutExcept,
  BodyTooLargeException (..),
  withMaxRequestBody,
  withMaxRequestBodyPolicy,
  installShutdownHandlers,
  installShutdownHandlersWithDrainGrace,
  runServerWithGracefulShutdown,
  BoundedRunner,
  newBoundedRunner,
  withBoundedPermit,
  mapConcurrentlyBounded,
  raceWithDeadline,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (Async, AsyncCancelled (..), async, cancel, mapConcurrently, race)
import Control.Concurrent.STM (
  TVar,
  atomically,
  check,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  registerDelay,
  retry,
  stateTVar,
  writeTVar,
 )
import Control.Exception (
  Exception,
  SomeAsyncException,
  SomeException,
  bracket,
  bracket_,
  catch,
  finally,
  fromException,
  mask,
  throwIO,
  uninterruptibleMask_,
 )
import Control.Monad (unless, void)
import Data.Aeson (encode, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (traverse_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.Word (Word64)
import GHC.IO.Exception (IOErrorType (InvalidArgument), IOException (IOError))
import Haskavel.Config (ServerConfig (..))
import Haskavel.Services (LogLevel (..), Logger, logInfo, logWithLevel)
import Network.HTTP.Types (
  hAccept,
  hContentLength,
  hContentType,
  methodGet,
  methodHead,
  status413,
  status503,
  status504,
 )
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)
import Text.Read (readMaybe)

-- | Exception-safe LIFO cleanup scope for startup and request-independent resources.
newtype ResourceScope = ResourceScope
  { cleanupsVar :: TVar [(Text, IO ())]
  }

newResourceScope :: IO ResourceScope
newResourceScope = ResourceScope <$> newTVarIO []

registerCleanup :: ResourceScope -> Text -> IO () -> IO ()
registerCleanup scope label action =
  atomically $ modifyTVar' scope.cleanupsVar ((label, action) :)

acquireInScope :: ResourceScope -> Text -> IO a -> (a -> IO ()) -> IO a
acquireInScope scope label acquire release =
  mask $ \restore -> do
    resource <- restore acquire
    registerCleanup scope label (release resource)
    pure resource

releaseResourceScope :: ResourceScope -> IO ()
releaseResourceScope scope =
  uninterruptibleMask_ $ do
    cleanups <- atomically $ stateTVar scope.cleanupsVar (\xs -> (xs, []))
    runCleanupsLifo cleanups Nothing

withResourceScope :: (ResourceScope -> IO a) -> IO a
withResourceScope = bracket newResourceScope releaseResourceScope

isSyncException :: SomeException -> Bool
isSyncException err =
  case fromException @SomeAsyncException err of
    Just _ -> False
    Nothing -> True

runCleanupsLifo :: [(Text, IO ())] -> Maybe SomeException -> IO ()
runCleanupsLifo [] firstErr =
  case firstErr of
    Nothing -> pure ()
    Just err -> throwIO err
runCleanupsLifo ((_label, action) : rest) firstErr = do
  res <-
    (Right <$> action) `catch` \(err :: SomeException) ->
      if isSyncException err
        then pure (Left err)
        else throwIO err
  let nextErr =
        case (firstErr, res) of
          (Just existing, _) -> Just existing
          (Nothing, Left err) -> Just err
          (Nothing, Right ()) -> Nothing
  runCleanupsLifo rest nextErr

-- | Convert a positive NominalDiffTime to microseconds (clamped to >= 1).
nominalDiffTimeToMicros :: NominalDiffTime -> Int
nominalDiffTimeToMicros dt =
  let micros :: Integer
      micros = ceiling (toRational dt * 1_000_000)
      clamped = max 1 (min (toInteger (maxBound :: Int)) micros)
   in fromInteger clamped

delayNominalDiffTime :: NominalDiffTime -> IO ()
delayNominalDiffTime dt =
  let totalMicros :: Integer
      totalMicros = max 1 (ceiling (toRational dt * 1_000_000))
      maxStep :: Integer
      maxStep = toInteger (maxBound :: Int)
      go remaining
        | remaining <= 0 = pure ()
        | remaining <= maxStep = threadDelay (fromInteger remaining)
        | otherwise = do
            threadDelay (maxBound :: Int)
            go (remaining - maxStep)
   in go totalMicros

{- | Request timeout middleware: cancels hung handlers cleanly, runs bracket
cleanups, logs a warning, and sends HTTP 504 without ever calling respond twice.
-}
withRequestTimeout :: NominalDiffTime -> Logger -> Wai.Middleware
withRequestTimeout = withRequestTimeoutExcept (const False)

{- | Additive request timeout middleware that bypasses timeout cancellation when
the request satisfies the supplied predicate (for example long-lived SSE streams).
-}
withRequestTimeoutExcept :: (Wai.Request -> Bool) -> NominalDiffTime -> Logger -> Wai.Middleware
withRequestTimeoutExcept isExempt timeout logger app req respond
  | isExempt req = app req respond
  | otherwise = do
      respondedVar <- newTVarIO (Nothing :: Maybe (Maybe Wai.ResponseReceived))
      let guardedRespond resp =
            mask $ \restore -> do
              claimed <- atomically $ do
                st <- readTVar respondedVar
                case st of
                  Nothing -> do
                    writeTVar respondedVar (Just Nothing)
                    pure True
                  Just _ -> pure False
              if claimed
                then do
                  rr <- restore (respond resp)
                  atomically (writeTVar respondedVar (Just (Just rr)))
                  pure rr
                else throwIO AsyncCancelled
      outcome <- race (delayNominalDiffTime timeout) (app req guardedRespond)
      case outcome of
        Right rr -> pure rr
        Left () -> do
          -- Handler thread has already been cancelled and its bracket cleanups completed.
          claimStatus <- atomically $ do
            st <- readTVar respondedVar
            case st of
              Nothing -> do
                writeTVar respondedVar (Just Nothing)
                pure (Left ())
              Just mRr -> pure (Right mRr)
          case claimStatus of
            Left () -> do
              logWithLevel
                logger
                LogWarn
                Nothing
                "http.request.timeout"
                ( Map.fromList
                    [ ("method", toJSONText (TE.decodeUtf8Lenient (Wai.requestMethod req)))
                    , ("path", toJSONText (TE.decodeUtf8Lenient (Wai.rawPathInfo req)))
                    , ("timeoutSeconds", toJSONText (T.pack (show timeout)))
                    ]
                )
              rr <- respond (mkTimeoutResponse req)
              atomically (writeTVar respondedVar (Just (Just rr)))
              pure rr
            Right (Just rr) -> pure rr
            Right Nothing -> throwIO AsyncCancelled
  where
    toJSONText = fromString . T.unpack

    mkTimeoutResponse r =
      let hdrs = Wai.requestHeaders r
          wantsJson =
            lookup "X-Inertia" hdrs == Just "true"
              || maybe False ("application/json" `BS.isInfixOf`) (lookup hAccept hdrs)
       in if wantsJson
            then
              Wai.responseLBS
                status504
                [(hContentType, "application/json; charset=utf-8")]
                (encode (object ["error" .= ("Request timed out" :: Text)]))
            else
              Wai.responseLBS
                status504
                [(hContentType, "text/plain; charset=utf-8")]
                "Request timed out"

data BodyTooLargeException = BodyTooLargeException !Int64
  deriving stock (Eq, Show)

instance Exception BodyTooLargeException

{- | Enforces maximum request body size per route without buffering chunked
uploads in heap memory, returning HTTP 413 on overflow.
-}
withMaxRequestBodyPolicy :: (Wai.Request -> Int64) -> Wai.Middleware
withMaxRequestBodyPolicy selectLimit app req respond =
  let maxBytes = max 1 (selectLimit req)
   in case checkDeclaredBodyLength req of
        Just declared | declared > maxBytes -> respond (payloadTooLargeResponse maxBytes)
        _ -> do
          seenRef <- newIORef (0 :: Int64)
          respondedRef <- newIORef False
          let guardedRespond resp = do
                _ <- atomicModifyIORef' respondedRef (\_ -> (True, ()))
                respond resp
              guardedChunk = do
                chunk <- Wai.getRequestBodyChunk req
                let len = fromIntegral (BS.length chunk) :: Int64
                total <- atomicModifyIORef' seenRef (\prev -> let !next = prev + len in (next, next))
                if total > maxBytes
                  then throwIO (BodyTooLargeException maxBytes)
                  else pure chunk
              req' = Wai.setRequestBodyChunks guardedChunk req
          app req' guardedRespond `catch` \(BodyTooLargeException lim) -> do
            already <- atomicModifyIORef' respondedRef (\b -> (True, b))
            if already
              then throwIO (BodyTooLargeException lim)
              else respond (payloadTooLargeResponse lim)

{- | Enforces maximum request body size for both Content-Length and chunked
uploads before the downstream handler executes, returning HTTP 413.
-}
withMaxRequestBody :: Int64 -> Wai.Middleware
withMaxRequestBody maxBytes app req respond =
  case checkDeclaredBodyLength req of
    Just declared | declared > maxBytes -> respond (payloadTooLargeResponse maxBytes)
    _ ->
      case Wai.requestBodyLength req of
        Wai.ChunkedBody -> do
          buffered <- readBoundedChunks maxBytes (Wai.getRequestBodyChunk req)
          case buffered of
            Nothing -> respond (payloadTooLargeResponse maxBytes)
            Just chunks -> do
              chunksRef <- newIORef chunks
              let replayChunk =
                    atomicModifyIORef' chunksRef $ \remaining ->
                      case remaining of
                        [] -> ([], BS.empty)
                        (c : cs) -> (cs, c)
                  req' = Wai.setRequestBodyChunks replayChunk req
              app req' respond
        Wai.KnownLength _ ->
          withMaxRequestBodyPolicy (const maxBytes) app req respond

checkDeclaredBodyLength :: Wai.Request -> Maybe Int64
checkDeclaredBodyLength r =
  case lookup hContentLength (Wai.requestHeaders r) of
    Just rawHeader ->
      case readMaybe @Integer (BS8.unpack rawHeader) of
        Just n
          | n < 0 -> fallbackKnownLength
          | n > toInteger (maxBound :: Int64) -> Just maxBound
          | otherwise -> Just (fromIntegral n)
        Nothing -> fallbackKnownLength
    Nothing -> fallbackKnownLength
  where
    fallbackKnownLength =
      case Wai.requestBodyLength r of
        Wai.KnownLength w ->
          Just (fromIntegral (min (toInteger (maxBound :: Int64)) (toInteger w)))
        Wai.ChunkedBody -> Nothing

readBoundedChunks :: Int64 -> IO ByteString -> IO (Maybe [ByteString])
readBoundedChunks maxBytes nextChunk = go 0 []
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

payloadTooLargeResponse :: Int64 -> Wai.Response
payloadTooLargeResponse maxBytes =
  Wai.responseLBS
    status413
    [(hContentType, "application/json; charset=utf-8")]
    (encode (object ["error" .= ("Request body exceeds limit" :: Text), "maxBytes" .= maxBytes]))

-- | STM permit-based bounded concurrency runner.
newtype BoundedRunner = BoundedRunner
  { permitsVar :: TVar Int
  }

newBoundedRunner :: Int -> IO BoundedRunner
newBoundedRunner limit
  | limit <= 0 =
      throwIO
        ( IOError
            Nothing
            InvalidArgument
            "newBoundedRunner"
            "BoundedRunner limit must be > 0"
            Nothing
            Nothing
        )
  | otherwise = BoundedRunner <$> newTVarIO limit

withBoundedPermit :: BoundedRunner -> IO a -> IO a
withBoundedPermit runner =
  bracket_ acquire release
  where
    acquire = atomically $ do
      n <- readTVar runner.permitsVar
      check (n > 0)
      writeTVar runner.permitsVar (n - 1)
    release = atomically $ modifyTVar' runner.permitsVar (+ 1)

mapConcurrentlyBounded :: Traversable t => BoundedRunner -> (a -> IO b) -> t a -> IO (t b)
mapConcurrentlyBounded runner f = mapConcurrently (withBoundedPermit runner . f)

raceWithDeadline :: NominalDiffTime -> IO a -> IO (Maybe a)
raceWithDeadline timeout action =
  either (const Nothing) Just <$> race (delayNominalDiffTime timeout) action

data DrainResult
  = DrainedCleanly
  | DrainTimedOut !Int
  deriving stock (Eq, Show)

data ShutdownHandle = ShutdownHandle
  { shutdownRequestedVar :: !(TVar Bool)
  , inFlightVar :: !(TVar Int)
  , scopedTasksVar :: !(TVar (Word64, Map Word64 (Async ())))
  , closeSocketVar :: !(TVar (Maybe (IO ())))
  }

newShutdownHandle :: IO ShutdownHandle
newShutdownHandle =
  ShutdownHandle
    <$> newTVarIO False
    <*> newTVarIO 0
    <*> newTVarIO (0, Map.empty)
    <*> newTVarIO Nothing

{- | Marks ShutdownHandle as draining without closing the Warp listening socket yet.
Useful for Kubernetes preStop readiness-flip windows and deterministic WAI/live-socket tests
before requestShutdown closes the listener and begins final in-flight drain.
-}
markDraining :: ShutdownHandle -> IO ()
markDraining handle = atomically (writeTVar handle.shutdownRequestedVar True)

requestShutdown :: ShutdownHandle -> IO ()
requestShutdown handle = do
  mClose <- atomically $ do
    writeTVar handle.shutdownRequestedVar True
    stateTVar handle.closeSocketVar (\m -> (m, Nothing))
  traverse_ id mClose

isShuttingDown :: ShutdownHandle -> IO Bool
isShuttingDown handle = readTVarIO handle.shutdownRequestedVar

waitForShutdown :: ShutdownHandle -> IO ()
waitForShutdown handle =
  atomically $ do
    shutting <- readTVar handle.shutdownRequestedVar
    check shutting

-- | Waits until either shutdown is requested (returns True) or delayMicros elapses (returns False).
waitForShutdownOrDelay :: ShutdownHandle -> Int -> IO Bool
waitForShutdownOrDelay handle delayMicros = do
  timer <- registerDelay (max 1 delayMicros)
  atomically $ do
    shutting <- readTVar handle.shutdownRequestedVar
    if shutting
      then pure True
      else do
        expired <- readTVar timer
        if expired
          then pure False
          else retry

currentInFlightCount :: ShutdownHandle -> IO Int
currentInFlightCount handle = readTVarIO handle.inFlightVar

spawnScopedTask :: ShutdownHandle -> IO () -> IO (Async ())
spawnScopedTask handle action =
  mask $ \restore -> do
    doneVar <- newTVarIO False
    taskId <- atomically $ stateTVar handle.scopedTasksVar $ \(nextId, m) ->
      let !tid = nextId + 1
       in (tid, (tid, m))
    worker <-
      async $
        restore action
          `finally` atomically
            ( do
                writeTVar doneVar True
                modifyTVar' handle.scopedTasksVar (\(n, m) -> (n, Map.delete taskId m))
            )
    alreadyShuttingDown <- atomically $ do
      shutting <- readTVar handle.shutdownRequestedVar
      if shutting
        then pure True
        else do
          finished <- readTVar doneVar
          unless finished $
            modifyTVar' handle.scopedTasksVar (\(n, m) -> (n, Map.insert taskId worker m))
          pure False
    if alreadyShuttingDown
      then do
        cancel worker
        pure worker
      else pure worker

cancelScopedTasks :: ShutdownHandle -> IO ()
cancelScopedTasks handle = do
  tasks <- atomically $ stateTVar handle.scopedTasksVar (\(n, m) -> (Map.elems m, (n, Map.empty)))
  traverse_ cancel tasks

drainInFlight :: NominalDiffTime -> ShutdownHandle -> IO DrainResult
drainInFlight timeout handle = do
  let micros = nominalDiffTimeToMicros timeout
  expiredVar <- registerDelay micros
  atomically $ do
    inFlight <- readTVar handle.inFlightVar
    if inFlight <= 0
      then pure DrainedCleanly
      else do
        expired <- readTVar expiredVar
        if expired
          then pure (DrainTimedOut inFlight)
          else retry

-- | Matches GET or HEAD requests to /healthz or /readyz.
isHealthProbeRequest :: Wai.Request -> Bool
isHealthProbeRequest req =
  (Wai.requestMethod req == methodGet || Wai.requestMethod req == methodHead)
    && (Wai.pathInfo req == ["healthz"] || Wai.pathInfo req == ["readyz"])

shutdown503Response :: Wai.Response
shutdown503Response =
  Wai.responseLBS
    status503
    [ (hContentType, "application/json; charset=utf-8")
    , ("Connection", "close")
    ]
    (encode (object ["error" .= ("Server is shutting down" :: Text)]))

{- | Like trackInFlightMiddleware, except requests matching shouldBypass:
  1. Are allowed through even after shutdownRequestedVar == True (so /healthz returns 200
     and /readyz returns structured 503 draining on keep-alive or pre-close connections).
  2. Do not increment inFlightVar (so continuous health probes never stall drainInFlight).
-}
trackInFlightMiddlewareWithBypass :: (Wai.Request -> Bool) -> ShutdownHandle -> Wai.Middleware
trackInFlightMiddlewareWithBypass shouldBypass handle app req respond
  | shouldBypass req = app req respond
  | otherwise = mask $ \restore -> do
      acquired <- atomically $ do
        shuttingDown <- readTVar handle.shutdownRequestedVar
        if shuttingDown
          then pure False
          else do
            modifyTVar' handle.inFlightVar (+ 1)
            pure True
      if not acquired
        then restore (respond shutdown503Response)
        else
          restore (app req respond)
            `finally` atomically (modifyTVar' handle.inFlightVar (\n -> max 0 (n - 1)))

trackInFlightMiddleware :: ShutdownHandle -> Wai.Middleware
trackInFlightMiddleware = trackInFlightMiddlewareWithBypass (const False)

installShutdownHandlers :: ShutdownHandle -> Logger -> IO ()
installShutdownHandlers = installShutdownHandlersWithDrainGrace 0

{- | Installs SIGINT and SIGTERM handlers with an optional readiness drain grace window.
When @grace > 0@, the first signal immediately calls 'markDraining' so @GET /readyz@
flips to @503 draining@ while the Warp socket stays open for probes and active
connections, then closes the listener once @grace@ elapses.
-}
installShutdownHandlersWithDrainGrace :: NominalDiffTime -> ShutdownHandle -> Logger -> IO ()
installShutdownHandlersWithDrainGrace grace handle logger = do
  scheduledVar <- newTVarIO False
  let onSignal sigName =
        if grace <= 0
          then do
            logInfo logger Nothing ("Received " <> sigName <> ", initiating graceful shutdown")
            requestShutdown handle
          else do
            markDraining handle
            shouldSchedule <- atomically $ do
              already <- readTVar scheduledVar
              if already
                then pure False
                else do
                  writeTVar scheduledVar True
                  pure True
            if shouldSchedule
              then do
                logWithLevel
                  logger
                  LogInfo
                  Nothing
                  ("Received " <> sigName <> ", marking draining before closing listener")
                  (Map.singleton "readinessGraceSeconds" (toJSON (realToFrac grace :: Double)))
                void $
                  async $ do
                    delayNominalDiffTime grace
                    requestShutdown handle
              else
                logInfo logger Nothing ("Received duplicate " <> sigName <> " while draining")
  void $ installHandler sigINT (Catch (onSignal "SIGINT")) Nothing
  void $ installHandler sigTERM (Catch (onSignal "SIGTERM")) Nothing

runServerWithGracefulShutdown ::
  ServerConfig ->
  ShutdownHandle ->
  Logger ->
  Wai.Application ->
  IO ()
runServerWithGracefulShutdown cfg handle logger app = do
  let timeoutSecs = max 1 (ceiling cfg.gracefulShutdownTimeout)
      settings =
        Warp.setHost (fromString (T.unpack cfg.host))
          . Warp.setPort cfg.port
          . Warp.setGracefulShutdownTimeout (Just timeoutSecs)
          . Warp.setInstallShutdownHandler installCloseSocket
          $ Warp.defaultSettings
      installCloseSocket closeSocket = do
        already <- atomically $ do
          shutting <- readTVar handle.shutdownRequestedVar
          if shutting
            then pure True
            else do
              writeTVar handle.closeSocketVar (Just closeSocket)
              pure False
        if already then closeSocket else pure ()
  Warp.runSettings settings (trackInFlightMiddlewareWithBypass isHealthProbeRequest handle app) `finally` do
    drainRes <- drainInFlight cfg.gracefulShutdownTimeout handle
    cancelScopedTasks handle
    case drainRes of
      DrainedCleanly ->
        logInfo logger Nothing "All in-flight HTTP requests drained cleanly"
      DrainTimedOut remaining ->
        logWithLevel
          logger
          LogWarn
          Nothing
          "Graceful shutdown drain timed out"
          (Map.singleton "remainingInFlight" (fromString (show remaining)))
