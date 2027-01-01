module Haskavel.OAuth.KeySetSpec (spec) where

import Control.Concurrent (
  MVar,
  ThreadId,
  forkIO,
  getNumCapabilities,
  killThread,
  myThreadId,
  newEmptyMVar,
  putMVar,
  readMVar,
  takeMVar,
  threadDelay,
  throwTo,
  yield,
 )
import Control.Exception (
  AsyncException (ThreadKilled),
  Exception,
  MaskingState (MaskedInterruptible),
  SomeException,
  bracket_,
  finally,
  fromException,
  getMaskingState,
  onException,
  throwIO,
  try,
  uninterruptibleMask_,
 )
import Control.Monad (forever, replicateM, replicateM_, unless, void, when, (>=>))
import Data.Bits (shiftR, xor)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Data.Traversable (for)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Haskavel.OAuth.KeySet
import Haskavel.Services (Clock (..))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldReturn, shouldSatisfy)

data FetchFailed = FetchFailed
  deriving stock (Eq, Show)

instance Exception FetchFailed

epoch :: UTCTime
epoch = UTCTime (fromGregorian 2026 12 31) 0

-- | A clock whose two readings come from one number of nanoseconds.
clockFrom :: IO Word64 -> Clock
clockFrom nanoseconds =
  Clock
    { nowUtc = (`addUTCTime` epoch) . (/ 1_000_000_000) . fromIntegral <$> nanoseconds
    , monotonicNsec = nanoseconds
    }

newCache :: IO (KeySetCache Int)
newCache = newKeySetCache (clockFrom (pure 0))

fresh :: KeySetCache keys -> Text -> IO (keys, [UnusableKey]) -> IO (Answer keys)
fresh cache uri = requestKeySet cache uri (FreshWithin 300)

-- | Runs an action in a thread and gives its result.
inBackground :: IO a -> IO (ThreadId, MVar (Either SomeException a))
inBackground action = do
  result <- newEmptyMVar
  thread <- forkIO (try action >>= putMVar result)
  pure (thread, result)

-- | Waits at most five seconds.
soon :: String -> IO a -> IO a
soon what action = timeout 5_000_000 action >>= maybe (fail ("timed out: " <> what)) pure

keysOf :: Answer keys -> Maybe keys
keysOf (Cached keySet) = Just keySet.cachedKeys
keysOf (Requested result) = either (const Nothing) (Just . (.cachedKeys)) result

isTooOld :: Answer keys -> Bool
isTooOld (Requested (Left err)) = fromException err == Just KeysTooOld
isTooOld _ = False

requestedSet :: IO (Answer keys) -> IO (CachedKeySet keys)
requestedSet action =
  action >>= \answer -> case answer of
    Requested (Right keySet) -> pure keySet
    _ -> fail "expected the result of a request"

requestB :: KeySetCache keys -> IO (keys, [UnusableKey]) -> IO (Answer keys)
requestB cache = fresh cache "b"

-- | Runs an action while a change is being made, so that every other change waits.
holdingState :: KeySetCache keys -> IO a -> IO a
holdingState cache action = changeState cache (\state -> (state,) <$> action)

isClosed :: Answer keys -> Bool
isClosed (Requested (Left err)) = fromException err == Just ThreadKilled
isClosed _ = False

spec :: Spec
spec = describe "key set cache" $ do
  it "masks exceptions during a change, and keeps the state when the wait for it is cancelled" $ do
    cache <- newCache
    changeState cache (\state -> (state,) <$> getMaskingState) `shouldReturn` MaskedInterruptible
    started <- newEmptyMVar
    (caller, cancelled) <- holdingState cache $ do
      waiting@(caller, _) <- inBackground (fresh cache "a" (putMVar started () >> pure (1, [])))
      threadDelay 20_000
      killThread caller
      pure waiting
    soon "the cancelled caller" (readMVar cancelled) >>= (`shouldSatisfy` isLeft) . void
    killThread caller
    timeout 20_000 (takeMVar started) `shouldReturn` Nothing
    fresh cache "a" (pure (2, [])) >>= (`shouldBe` Just 2) . keysOf

  it "gives the result to its callers when the thread of the request is interrupted after the fetch" $ do
    cache <- newCache
    fetched <- newEmptyMVar
    answer <- newEmptyMVar
    (_, waiting) <- inBackground (fresh cache "a" (myThreadId >>= putMVar fetched >> readMVar answer))
    worker <- takeMVar fetched
    -- The finished request has to wait for another change.
    holdingState cache $ do
      putMVar answer (7 :: Int, [])
      threadDelay 20_000
      _ <- forkIO (throwTo worker ThreadKilled)
      threadDelay 20_000
    soon "the caller" (readMVar waiting) >>= (`shouldBe` Right (Just 7)) . mapRight keysOf
    -- The request is gone from the state, so the keys come from the cache.
    fresh cache "a" (fail "a second request") >>= (`shouldBe` Just 7) . keysOf

  it "does not let a clock that waits hold up other URLs, their callers, a store, or close" $ do
    paused <- newIORef False
    inClock <- newEmptyMVar
    leaveClock <- newEmptyMVar
    fetched <- newEmptyMVar
    answer <- newEmptyMVar
    -- After the flag is set, the first reading waits.
    let pausing = do
          first <- atomicModifyIORef' paused (False,)
          when first (putMVar inClock () >> readMVar leaveClock)
          pure 0
        promptly what = timeout 500_000 >=> maybe (fail ("held up: " <> what)) pure
    for_ [void . (`requestB` pure (2, [])), \cache -> storeKeySet cache "b" epoch 2] $ \stuckCall -> do
      cache <- newKeySetCache (clockFrom pausing)
      (_, waiting) <- inBackground (fresh cache "a" (putMVar fetched () >> takeMVar answer))
      takeMVar fetched
      (_, running) <-
        inBackground (fresh cache "d" (putMVar fetched () >> forever (threadDelay 1_000_000)))
      takeMVar fetched
      writeIORef paused True
      (_, stuck) <- inBackground (stuckCall cache)
      takeMVar inClock
      putMVar answer (1 :: Int, [])
      promptly "the waiting caller" (readMVar waiting) >>= (`shouldBe` Right (Just 1)) . mapRight keysOf
      promptly "another URL" (fresh cache "c" (pure (3, []))) >>= (`shouldBe` Just 3) . keysOf
      promptly "a store" (storeKeySet cache "c" epoch 4)
      promptly "close" (closeKeySetCache cache)
      promptly "a caller at close" (readMVar running) >>= (`shouldBe` Right True) . mapRight isClosed
      putMVar leaveClock ()
      soon "the stuck caller" (readMVar stuck) >>= (`shouldSatisfy` isRight)
      cachedUris cache `shouldReturn` []
      takeMVar leaveClock

  it "reads the clock again when the keys changed after the first reading" $ do
    seconds <- newIORef 0
    paused <- newIORef False
    inClock <- newEmptyMVar
    leaveClock <- newEmptyMVar
    let reading = do
          time <- readIORef seconds
          first <- atomicModifyIORef' paused (False,)
          when first (putMVar inClock () >> takeMVar leaveClock)
          pure (time * 1_000_000_000)
    -- The system time is the second of the two readings, so both are from before the pause.
    cache <-
      newKeySetCache
        (clockFrom reading) {monotonicNsec = (* 1_000_000_000) <$> readIORef seconds}
    writeIORef paused True
    -- This caller reads 0 seconds, and continues at 500 seconds.
    (_, slow) <- inBackground (fresh cache "a" (pure (2, [])))
    takeMVar inClock
    writeIORef seconds 100
    soon "the quick caller" (fresh cache "a" (pure (1 :: Int, []))) >>= (`shouldBe` Just 1) . keysOf
    writeIORef seconds 500
    putMVar leaveClock ()
    soon "the slow caller" (readMVar slow) >>= (`shouldBe` Right (Just 2)) . mapRight keysOf

  it "applies the age limit to a newer set from another caller, and to the caller's own set" $ do
    seconds <- newIORef 0
    let newTimedCache = newKeySetCache (clockFrom ((* 1_000_000_000) <$> readIORef seconds))
        first cache = writeIORef seconds 0 >> requestedSet (fresh cache "a" (pure (1 :: Int, [])))
        newer cache used = requestKeySet cache "a" (NewerThan used 10 300) (pure (3, []))
    for_ [(300, 2), (301, 3)] $ \(age, expected) -> do
      cache <- newTimedCache
      used <- first cache
      storeKeySet cache "a" epoch 2
      writeIORef seconds age
      newer cache used >>= (`shouldBe` Just expected) . keysOf
    -- A refresh fails at 299 seconds, so the interval does not allow another one yet.
    for_ [(300, 1), (301, 3)] $ \(age, expected) -> do
      cache <- newTimedCache
      used <- first cache
      writeIORef seconds 299
      requestKeySet cache "a" (NewerThan used 10 300) (throwIO FetchFailed)
        >>= (`shouldBe` Nothing) . keysOf
      writeIORef seconds age
      newer cache used >>= (`shouldBe` Just expected) . keysOf

  it "asks once more when a result arrives too late, and then gives an error" $ do
    seconds <- newIORef 0
    let clock = clockFrom ((* 1_000_000_000) <$> readIORef seconds)
        later time = atomicModifyIORef' seconds (\old -> (old + time, ()))
    for_ [(1, 300, Just 1, 1), (1, 301, Just 2, 2), (9, 301, Nothing, 2)] $ \(late, delay, expected, count) ->
      for_ [False, True] $ \refreshing -> do
        cache <- newKeySetCache clock
        used <- requestedSet (fresh cache "a" (pure (0 :: Int, [])))
        fetches <- newIORef 0
        uri <- newIORef "b"
        when refreshing (writeIORef uri "a")
        name <- readIORef uri
        held <- newEmptyMVar
        let need = if refreshing then NewerThan used 10 300 else FreshWithin 300
            fetchLate = do
              number <- atomicModifyIORef' fetches (\old -> (old + 1, old + 1))
              readMVar held
              when (number <= late) (later delay)
              pure (number, [])
        callers <- replicateM 3 (snd <$> inBackground (requestKeySet cache name need fetchLate))
        threadDelay 20_000
        putMVar held ()
        for_ callers $ \caller -> do
          answer <- soon "a caller" (readMVar caller)
          mapRight keysOf answer `shouldBe` Right expected
          when (expected == Nothing) (mapRight isTooOld answer `shouldBe` Right True)
        -- The callers share each request. Each one can ask again once.
        total <- readIORef fetches
        if expected == Nothing
          then total `shouldSatisfy` (\n -> n >= count && n <= 6)
          else total `shouldBe` count

  it "answers every caller at once on close, although one thread cannot end" $ do
    cache <- newCache
    release <- newEmptyMVar
    stuck <- newEmptyMVar
    ended <- newEmptyMVar
    running <- newEmptyMVar
    (_, first) <-
      inBackground . fresh cache "a" . uninterruptibleMask_ $ do
        putMVar stuck ()
        readMVar release
        pure (1, [])
    takeMVar stuck
    others <- for ["b", "c"] $ \uri -> do
      (_, waiting) <-
        inBackground . fresh cache uri $
          (putMVar running () >> forever (threadDelay 1_000_000)) `onException` putMVar ended ()
      takeMVar running
      pure waiting
    (_, closing) <- inBackground (closeKeySetCache cache)
    for_ (first : others) $ \waiting ->
      timeout 500_000 (readMVar waiting) >>= (`shouldBe` Just (Right True)) . fmap (mapRight isClosed)
    -- The threads that can end do so, and the close call does not wait forever for the other.
    timeout 500_000 (replicateM_ 2 (takeMVar ended)) `shouldReturn` Just ()
    timeout 3_000_000 (readMVar closing) >>= (`shouldBe` Just True) . fmap isRight
    -- The stuck thread ends later and does not change the closed cache.
    putMVar release ()
    closeKeySetCache cache
    fresh cache "a" (fail "a request after close") >>= (`shouldBe` True) . isClosed
    cachedUris cache `shouldReturn` []

  it "stops the requests although a close call is interrupted, and lets a second call wait" $ do
    cache <- newCache
    release <- newEmptyMVar
    stuck <- newEmptyMVar
    running <- newEmptyMVar
    ended <- newEmptyMVar
    (_, first) <-
      inBackground . fresh cache "a" . uninterruptibleMask_ $
        putMVar stuck () >> readMVar release >> pure (1, [])
    takeMVar stuck
    (_, second) <-
      inBackground . fresh cache "b" $
        (putMVar running () >> forever (threadDelay 1_000_000)) `onException` putMVar ended ()
    takeMVar running
    (closer, closing) <- inBackground (closeKeySetCache cache)
    soon "the answers" (traverse_ readMVar [first, second])
    killThread closer
    soon "the interrupted call" (readMVar closing) >>= (`shouldSatisfy` isLeft)
    timeout 500_000 (takeMVar ended) `shouldReturn` Just ()
    -- The second call still knows the thread that did not end.
    timeout 200_000 (closeKeySetCache cache) `shouldReturn` Nothing
    putMVar release ()
    timeout 500_000 (closeKeySetCache cache) `shouldReturn` Just ()

  it "does not keep an entry for a miss or for a failed first request" $ do
    cache <- newCache
    for_ ["a", "b"] $ \uri -> lookupKeySet cache uri epoch 300 >>= (`shouldBe` Nothing) . fmap (.cachedKeys)
    cachedUris cache `shouldReturn` []
    fresh cache "a" (throwIO FetchFailed) >>= (`shouldBe` Nothing) . keysOf
    cachedUris cache `shouldReturn` []
    fresh cache " a " (pure (1, [])) >>= (`shouldBe` Just 1) . keysOf
    cachedUris cache `shouldReturn` ["a"]

  it "keeps its rules when cancellation, failure, refresh, and close are mixed at random" $ do
    seed <- getMonotonicTimeNSec
    capabilities <- getNumCapabilities
    when (capabilities < 2) (putStrLn "one capability: threads only interleave at context switches")
    for_ [1 .. 4_000] $ \number -> do
      outcome <- timeout 6_000_000 (stressRound (mix (seed + number)))
      case outcome of
        Just [] -> pure ()
        Just faults -> expectationFailure (T.unpack (T.unlines (("seed " <> shown (seed + number)) : take 5 faults)))
        Nothing -> expectationFailure ("a caller did not get an answer, seed " <> show (seed + number))

mapRight :: (a -> b) -> Either SomeException a -> Either String b
mapRight f = either (Left . show) (Right . f)

shown :: Show a => a -> Text
shown = T.pack . show

mix :: Word64 -> Word64
mix a = c `xor` (c `shiftR` 31)
  where
    b = (a `xor` (a `shiftR` 30)) * 0xbf58476d1ce4e5b9
    c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb

-- | The keys of the stress test: the URL that they belong to.
type StressCache = KeySetCache Text

{- | Eight threads use one cache at the same time, and the cache closes while they
run. Gives a description of each broken rule.
-}
stressRound :: Word64 -> IO [Text]
stressRound seed = do
  faults <- newIORef []
  nanoseconds <- newIORef 0
  running <- newIORef (Map.empty :: Map Text Int)
  workers <- newIORef ([] :: [ThreadId])
  starts <- newIORef (0 :: Int)
  cache <- newKeySetCache (clockFrom (readIORef nanoseconds <* yield)) :: IO StressCache
  let report fault = atomicModifyIORef' faults (\found -> (fault : found, ()))
      actor = stressActor cache nanoseconds workers report (fetch running workers starts report)
  finished <- for [1 .. 8] $ \number -> do
    generator <- newIORef (mix (seed + number))
    done <- newEmptyMVar
    _ <-
      forkIO ((try (actor generator) >>= either crashed pure . checked report) `finally` putMVar done ())
    pure done
  closer <- newIORef (mix (seed + 99))
  pick closer 4_000 >>= threadDelay
  -- One of the two calls is cancelled at a random moment.
  (interrupted, _) <- inBackground (closeKeySetCache cache)
  pick closer 30 >>= pause
  killThread interrupted
  -- Every fetch is short, so the call must not need its full second.
  timeout 900_000 (closeKeySetCache cache)
    >>= maybe (report "the thread of a request did not signal its end") pure
  startedBeforeClose <- readIORef starts
  traverse_ takeMVar finished
  afterClose <- fresh cache "a" (throwIO FetchFailed)
  unless (isClosed afterClose) (report "a closed cache accepted a request")
  startedAfterClose <- readIORef starts
  unless (startedBeforeClose == startedAfterClose) (report "a request started after close")
  remaining <- Map.filter (/= 0) <$> readIORef running
  unless (Map.null remaining) (report ("requests ran on after close: " <> shown remaining))
  readIORef faults
  where
    crashed :: IO () -> IO ()
    crashed = id
    checked :: (Text -> IO ()) -> Either SomeException () -> Either (IO ()) ()
    checked report = either (Left . report . ("a thread failed: " <>) . shown) Right

-- | A fetch that takes a random time and can fail. It reports a second fetch for the URL.
fetch ::
  IORef (Map Text Int) ->
  IORef [ThreadId] ->
  IORef Int ->
  (Text -> IO ()) ->
  Int ->
  Text ->
  IO (Text, [UnusableKey])
fetch running workers starts report choice uri = bracket_ enter leave $ do
  worker <- myThreadId
  atomicModifyIORef' workers (\known -> (take 8 (worker : known), ()))
  case choice `mod` 5 of
    0 -> throwIO FetchFailed
    1 -> uninterruptibleMask_ (pause (choice `mod` 50))
    2 -> threadDelay (choice `mod` 300)
    _ -> pause (choice `mod` 50)
  pure (uri, [])
  where
    enter = do
      atomicModifyIORef' starts (\count -> (count + 1, ()))
      count <- atomicModifyIORef' running $ \counts ->
        let after = Map.insertWith (+) uri 1 counts in (after, Map.findWithDefault 0 uri after)
      when (count > 1) (report ("two requests at once for " <> uri))
    leave = atomicModifyIORef' running (\counts -> (Map.adjust (subtract 1) uri counts, ()))

stressActor ::
  StressCache ->
  IORef Word64 ->
  IORef [ThreadId] ->
  (Text -> IO ()) ->
  (Int -> Text -> IO (Text, [UnusableKey])) ->
  IORef Word64 ->
  IO ()
stressActor cache nanoseconds workers report fetchKeys generator = do
  seen <- newIORef Map.empty
  replicateM_ 60 $ do
    uri <- (["a", "b", "c"] !!) <$> pick generator 3
    choice <- pick generator 1_000
    action <- pick generator 10
    let request need = do
          earlier <- readIORef nanoseconds
          answer <- requestKeySet cache uri need (fetchKeys choice uri)
          -- The set was at least this old when the caller got it.
          for_ (setOf answer) $ \keySet ->
            when (timeBetween keySet.cachedSince (instantAt earlier) > 300) $
              report ("keys that were too old for " <> uri)
          pure answer
        setOf answer = case answer of
          Cached keySet -> Just keySet
          Requested result -> either (const Nothing) Just result
        check answer = case answer of
          Cached keySet -> remember keySet
          Requested (Right keySet) -> remember keySet
          Requested (Left err) ->
            unless
              ( fromException err == Just ThreadKilled
                  || fromException err == Just FetchFailed
                  || fromException err == Just KeysTooOld
              )
              $ report ("unexpected failure: " <> shown err)
        -- A caller must not get keys of another URL, or older keys than before.
        remember keySet = do
          previous <- Map.lookup uri <$> readIORef seen
          when (keySet.cachedKeys /= uri) (report (uri <> " got the keys of " <> keySet.cachedKeys))
          when (maybe False ((> keySet.cachedNumber) . (.cachedNumber)) previous) $
            report ("older keys came back for " <> uri)
          atomicModifyIORef' seen (\known -> (Map.insert uri keySet known, ()))
        refresh = do
          previous <- Map.lookup uri <$> readIORef seen
          request (maybe (FreshWithin 300) (\keySet -> NewerThan keySet 10 300) previous)
    case action of
      0 -> storeKeySet cache uri epoch uri
      1 -> lookupKeySet cache uri epoch 300 >>= traverse_ remember
      2 -> atomicModifyIORef' nanoseconds (\time -> (time + fromIntegral choice * 1_000_000_000, ()))
      3 -> do
        -- Something else interrupts the thread of a request.
        known <- readIORef workers
        for_ (take 1 (drop (choice `mod` 8) known)) (forkIO . (`throwTo` ThreadKilled))
      _
        | action < 7 -> do
            (caller, _) <- inBackground (if even action then refresh else request (FreshWithin 300))
            pause (choice `mod` 40)
            killThread caller
        | action < 9 -> refresh >>= check
        | otherwise -> request (FreshWithin 300) >>= check

instantAt :: Word64 -> Instant
instantAt nanoseconds = Instant nanoseconds (addUTCTime (fromIntegral nanoseconds / 1_000_000_000) epoch)

-- | A random number below the limit.
pick :: IORef Word64 -> Int -> IO Int
pick generator limit = atomicModifyIORef' generator $ \state ->
  let next = state + 0x9e3779b97f4a7c15 in (next, fromIntegral (mix next `mod` fromIntegral limit))

pause :: Int -> IO ()
pause count = replicateM_ count yield
