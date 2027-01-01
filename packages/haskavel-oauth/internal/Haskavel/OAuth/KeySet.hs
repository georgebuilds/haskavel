{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.KeySet
Description : Key set decoding, and the cache that shares and limits key requests.
License     : MIT

Not exposed by the library. "Haskavel.OAuth.Jwks" exports the public part.
The key type is a parameter, because that module defines it.
-}
module Haskavel.OAuth.KeySet (
  UnusableKey (..),
  VerificationKey (..),
  decodeKeySet,
  CachedKeySet (..),
  KeySetCache,
  HasKeySetCache (..),
  newKeySetCache,
  closeKeySetCache,
  lookupKeySet,
  storeKeySet,
  Need (..),
  Answer (..),
  KeysTooOld (..),
  requestKeySet,
  tryKeys,
  KeyUse (..),
  checkWithKeys,

  -- * For the tests
  Instant (..),
  timeBetween,
  changeState,
  cachedUris,
) where

import Control.Concurrent (ThreadId, forkIO, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (
  MVar,
  modifyMVarMasked,
  newEmptyMVar,
  newMVar,
  putMVar,
  readMVar,
 )
import Control.Exception (
  AsyncException (ThreadKilled),
  Exception,
  SomeException,
  fromException,
  toException,
  try,
  uninterruptibleMask_,
 )
import Control.Monad (join, void)
import Data.Aeson (FromJSON, Value (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Foldable (for_, traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Data.Word (Word64)
import Haskavel.OAuth.StrictJson (
  Document (..),
  decodeDocument,
  parseDocument,
  uniqueNames,
 )
import Haskavel.Services (Clock (..))
import System.Timeout (timeout)

-- | A published key that Haskavel skipped.
data UnusableKey = UnusableKey
  { unusableKeyIds :: ![Text]
  -- ^ Every string @kid@ of the entry. A malformed entry can have none or several.
  , unusableReason :: !Text
  }
  deriving stock (Eq, Show)

-- | A key type that can tell whether a decoded key could verify an ID token.
class VerificationKey key where
  checkVerificationKey :: key -> Either Text ()

{- | Decodes an RFC 7517 key set. An entry that does not decode, that has
duplicate members, or that could not verify an ID token is skipped and reported.
A set without any usable key is an error, so that it does not look like an
unknown key ID later.
-}
decodeKeySet ::
  (FromJSON key, VerificationKey key) => ByteString -> Either Text ([key], [UnusableKey])
decodeKeySet bytes = do
  document <- parseDocument bytes
  members <-
    case document of
      DocumentObject members -> Right members
      _ -> Left "the key set is not an object"
  uniqueNames members
  entries <-
    case lookup "keys" members of
      Just (DocumentArray entries) -> Right entries
      _ -> Left "the key set does not have a keys array"
  case partitionEithers (decodeEntry <$> entries) of
    (unusable, []) ->
      Left $
        T.intercalate "; " $
          "the key set does not have a usable key" : map (.unusableReason) (take 3 unusable)
    (unusable, keys) -> Right (keys, unusable)
  where
    decodeEntry entry =
      first (UnusableKey (keyIds entry)) $ do
        key <- decodeDocument entry
        key <$ checkVerificationKey key
    keyIds (DocumentObject members) = [kid | ("kid", DocumentScalar (String kid)) <- members]
    keyIds _ = []

-- | One moment on two clocks.
data Instant = Instant
  { elapsedNanoseconds :: !Word64
  -- ^ Does not change when the system clock is corrected, but can stop during suspend.
  , systemTime :: !UTCTime
  }

{- | The time between two moments, by the clock that shows more. Suspend stops the
elapsed time on Linux, and only the system clock shows it. A system clock that was
set back shows less than the elapsed time, or a negative time.
-}
timeBetween :: Instant -> Instant -> NominalDiffTime
timeBetween from to = max elapsed (diffUTCTime to.systemTime from.systemTime)
  where
    elapsed =
      fromRational $
        toRational (toInteger to.elapsedNanoseconds - toInteger from.elapsedNanoseconds)
          / 1_000_000_000

{- | A process-local cache of key sets, keyed by the provider @jwks_uri@.

'changeState' makes every change, one at a time. Only the wait for an earlier change
can be interrupted, because a change itself does not wait for anything. These
rules then hold between two changes:

* A request is in the state exactly while its result is missing. The step that
  starts its thread also adds it. The step that removes it also writes its result.
  Every caller that waits therefore gets an answer.
* There is at most one request for a URL, and only that request removes itself.
  Closing the cache removes all of them.
* A closed cache does not open again, and a thread that ends later cannot change it.

Code inside 'changeState' must not wait for a request or for a thread to end. The
clock is the only action from outside that runs there, so that a reading is never
older than the state it is compared with. It must return promptly and must not wait
for anything. A clock that blocks is an application error. It would hold up every
URL and the close call.
-}
data KeySetCache keys = KeySetCache
  { cacheClock :: !Clock
  , cacheState :: !(MVar (State keys))
  }

data State keys
  = -- | The number of the last request or stored set, and the entries.
    Open !Integer !(Map Text (Entry keys))
  | -- | The end signals of the requests that were running when the cache closed.
    Closed ![MVar ()]

-- | An entry has a key set, a running request, or both.
data Entry keys = Entry
  { entryKeySet :: !(Maybe (CachedKeySet keys))
  , entryRequest :: !(Maybe (Request keys))
  , entryRefreshedAt :: !(Maybe Instant)
  }

data CachedKeySet keys = CachedKeySet
  { cachedKeys :: !keys
  , cachedUnusable :: ![UnusableKey]
  , cachedSince :: !Instant
  -- ^ When the request for this set started.
  , cachedNumber :: !Integer
  -- ^ Requests are numbered from their start. A higher number is a newer set.
  }

type Result keys = Either SomeException (CachedKeySet keys)

-- | A running request. It has its own thread, so a cancelled sign-in does not end it.
data Request keys = Request
  { requestNumber :: !Integer
  , requestThread :: !ThreadId
  , requestResult :: !(MVar (Result keys))
  , requestEnded :: !(MVar ())
  -- ^ Filled when the thread ends, which can be later than the result.
  }

{- | Opens a public cache type for the library's own modules, so that the public
type stays abstract and its documentation does not show this module.
-}
class HasKeySetCache keys cache where
  keySetCache :: cache -> KeySetCache keys

-- | Creates an empty cache.
newKeySetCache :: Clock -> IO (KeySetCache keys)
newKeySetCache clock = KeySetCache clock <$> newMVar (Open 0 Map.empty)

{- | Runs one change with exceptions masked. The wait for an earlier change can be
interrupted, and then nothing has changed. An action that waits inside the change
can be interrupted too, so a change must not have one.
-}
changeState :: KeySetCache keys -> (State keys -> IO (State keys, a)) -> IO a
changeState cache = modifyMVarMasked cache.cacheState

-- | The cache key of a URL. The request trims the configured value in the same way.
cacheKey :: Text -> Text
cacheKey = T.strip

{- | Refuses new requests and answers every caller that waits with an error. It then
asks the request threads to end, and waits up to one second for that. A thread can
need longer, for example in a DNS lookup, but it cannot change anything then.
Another call waits for the same threads.
-}
closeKeySetCache :: KeySetCache keys -> IO ()
closeKeySetCache cache = do
  ending <- changeState cache $ \state ->
    case state of
      Closed ending -> pure (state, ending)
      Open _ entries -> do
        let requests = mapMaybe (.entryRequest) (Map.elems entries)
        for_ requests $ \request -> putMVar request.requestResult cacheClosed
        -- 'killThread' waits for its target, so each request gets its own.
        for_ requests $ \request -> forkIO (killThread request.requestThread)
        let ending = map (.requestEnded) requests
        pure (Closed ending, ending)
  void (timeout 1_000_000 (traverse_ readMVar ending))

cacheClosed :: Result keys
cacheClosed = Left (toException ThreadKilled)

readInstant :: KeySetCache keys -> IO Instant
readInstant cache = Instant <$> cache.cacheClock.monotonicNsec <*> cache.cacheClock.nowUtc

-- | The set, unless it is older than the given age at the given moment.
freshKeySet :: Instant -> NominalDiffTime -> CachedKeySet keys -> Maybe (CachedKeySet keys)
freshKeySet time maxAge keySet
  | timeBetween keySet.cachedSince time <= maxAge = Just keySet
  | otherwise = Nothing

-- | The cached set, unless it is older than the given age at the given system time.
lookupKeySet ::
  KeySetCache keys -> Text -> UTCTime -> NominalDiffTime -> IO (Maybe (CachedKeySet keys))
lookupKeySet cache uri now maxAge = do
  state <- readMVar cache.cacheState
  elapsed <- cache.cacheClock.monotonicNsec
  pure $ case state of
    Open _ entries ->
      Map.lookup (cacheKey uri) entries
        >>= (.entryKeySet)
        >>= freshKeySet (Instant elapsed now) maxAge
    Closed _ -> Nothing

-- | Stores a set from elsewhere. A request that is already running does not replace it.
storeKeySet :: KeySetCache keys -> Text -> UTCTime -> keys -> IO ()
storeKeySet cache uri now keys =
  changeState cache $ \state ->
    case state of
      Closed _ -> pure (state, ())
      Open lastNumber entries -> do
        elapsed <- cache.cacheClock.monotonicNsec
        let number = lastNumber + 1
            keySet = CachedKeySet keys [] (Instant elapsed now) number
            store entry = Just (fromMaybe emptyEntry entry) {entryKeySet = Just keySet}
        pure (Open number (Map.alter store (cacheKey uri) entries), ())

emptyEntry :: Entry keys
emptyEntry = Entry Nothing Nothing Nothing

-- | The URLs that have an entry. Only the tests use this.
cachedUris :: KeySetCache keys -> IO [Text]
cachedUris cache = do
  state <- readMVar cache.cacheState
  pure $ case state of
    Open _ entries -> Map.keys entries
    Closed _ -> []

data Need keys
  = -- | Any set that is not older than this.
    FreshWithin NominalDiffTime
  | {- | A newer set than this one, with at most one request in the interval. The last
    field is the greatest age, as in 'FreshWithin'.
    -}
    NewerThan (CachedKeySet keys) NominalDiffTime NominalDiffTime

data Answer keys
  = -- | A set that was in the cache.
    Cached (CachedKeySet keys)
  | -- | The result of a request that the caller started or joined.
    Requested (Result keys)

-- | The result of a request was already too old when it arrived.
data KeysTooOld = KeysTooOld
  deriving stock (Eq, Show)

instance Exception KeysTooOld

{- | Gives a cached set if it meets the need, and the result of a request if it
does not. There is at most one request for each @jwks_uri@ at a time, and every
caller that needs it gets its result, including a failure. 'NewerThan' gives the
caller's own set back when the interval does not allow a request yet. The
interval counts from the start of a request, whatever its result is.

The age limit applies to every set that this gives, and also when a request ends. A
computer that was suspended during a request can make its result too old, and the
caller then gets 'KeysTooOld'. One call starts or joins at most one request.

Both clocks are read in the step that checks the age or starts the request. An
earlier reading could be from before a slow token request or a suspend.
-}
requestKeySet ::
  KeySetCache keys -> Text -> Need keys -> IO (keys, [UnusableKey]) -> IO (Answer keys)
requestKeySet cache uri need fetch =
  join . changeState cache $ \state ->
    case state of
      Closed _ -> pure (state, pure (Requested cacheClosed))
      Open lastNumber entries -> do
        time <- readInstant cache
        let entry = Map.findWithDefault emptyEntry key entries
        case (usable time entry, entry.entryRequest) of
          (Just keySet, _) -> pure (state, pure (Cached keySet))
          (Nothing, Just request) -> pure (state, await request)
          (Nothing, Nothing) -> do
            let number = lastNumber + 1
            request <- startRequest cache key number time fetch
            let started =
                  entry
                    { entryRequest = Just request
                    , entryRefreshedAt = case need of
                        NewerThan {} -> Just time
                        FreshWithin _ -> entry.entryRefreshedAt
                    }
            pure (Open number (Map.insert key started entries), await request)
  where
    key = cacheKey uri
    maxAge = case need of
      FreshWithin age -> age
      NewerThan _ _ age -> age

    usable time entry =
      case need of
        FreshWithin _ -> entry.entryKeySet >>= freshKeySet time maxAge
        NewerThan used interval _
          | Just keySet <- entry.entryKeySet
          , keySet.cachedNumber > used.cachedNumber ->
              freshKeySet time maxAge keySet
          | Nothing <- entry.entryRequest
          , Just refreshedAt <- entry.entryRefreshedAt
          , timeBetween refreshedAt time < interval ->
              freshKeySet time maxAge used
          | otherwise -> Nothing

    await request = do
      result <- readMVar request.requestResult
      time <- readInstant cache
      pure . Requested $ do
        keySet <- result
        maybe (Left (toException KeysTooOld)) Right (freshKeySet time maxAge keySet)

-- | Tries at most this many keys in order until one fits, or gives every reason.
tryKeys :: Int -> (key -> Either reason a) -> [key] -> Either [reason] a
tryKeys limit check = foldr next (Left []) . take limit
  where
    next key others =
      case check key of
        Right found -> Right found
        Left reason -> first (reason :) others

-- | How one check can use and request keys.
data KeyUse = KeyUse
  { useRequests :: !Int
  -- ^ The number of requests that the check can start or join, at least 1.
  , useSeconds :: !NominalDiffTime
  -- ^ The greatest age of a set.
  , useRefreshSeconds :: !NominalDiffTime
  -- ^ The shortest time between two refreshes.
  }

{- | Runs a check with the cached set or a requested one, and gives the set with the
result. A check that fails on a cached set can ask for a refresh. If that request
fails, the first result stays when @keeps@ says so, unless the keys were too old.

The check runs at most once for each set that it gets, because it verifies
signatures. Only a check that asked for a refresh can run again, and it gets the
same set if the interval does not allow a refresh yet.
-}
checkWithKeys ::
  KeyUse ->
  (Need keys -> IO (Answer keys)) ->
  -- | Whether a failure asks for a refresh
  (failure -> Bool) ->
  -- | Whether the first result stays when the refresh fails
  (CachedKeySet keys -> Bool) ->
  (CachedKeySet keys -> Either failure a) ->
  IO (Either SomeException (CachedKeySet keys, Either failure a))
checkWithKeys use request asksForRefresh keeps check = do
  (remaining, answer) <- ask use.useRequests (FreshWithin use.useSeconds)
  case answer of
    Requested result -> pure (checked <$> result)
    Cached keySet ->
      -- One result serves both the refresh decision and the answer.
      case checked keySet of
        firstResult@(_, Left failure) | asksForRefresh failure -> do
          (_, newer) <-
            ask remaining (NewerThan keySet use.useRefreshSeconds use.useSeconds)
          pure $ case newer of
            Requested (Left ex) | not (isTooOld ex), keeps keySet -> Right firstResult
            Requested result -> checked <$> result
            Cached other -> Right (checked other)
        result -> pure (Right result)
  where
    checked keySet = (keySet, check keySet)
    -- Asks again after a late response while the budget allows it. Gives the rest of
    -- the budget, which is at least 1 with a cached set.
    ask budget need = do
      answer <- request need
      case answer of
        Cached _ -> pure (budget, answer)
        Requested (Left ex) | isTooOld ex, budget > 1 -> ask (budget - 1) need
        Requested _ -> pure (budget - 1, answer)
    isTooOld ex = fromException ex == Just KeysTooOld

{- | Starts the thread of a request. 'changeState' calls this with exceptions masked,
and the thread inherits that. Only the fetch itself can be interrupted.
-}
startRequest ::
  KeySetCache keys -> Text -> Integer -> Instant -> IO (keys, [UnusableKey]) -> IO (Request keys)
startRequest cache key number time fetch = do
  result <- newEmptyMVar
  ended <- newEmptyMVar
  thread <- forkIOWithUnmask $ \unmask -> do
    outcome <- try . unmask $ do
      (!keys, !unusable) <- fetch
      pure (CachedKeySet keys unusable time number)
    uninterruptibleMask_ (finishRequest cache key number outcome)
    putMVar ended ()
  pure (Request number thread result ended)

-- | Removes a request and answers its callers, unless closing the cache did that.
finishRequest :: KeySetCache keys -> Text -> Integer -> Result keys -> IO ()
finishRequest cache key number outcome =
  changeState cache $ \state ->
    case state of
      Open lastNumber entries
        | Just entry <- Map.lookup key entries
        , Just request <- entry.entryRequest
        , request.requestNumber == number -> do
            let result = newest entry.entryKeySet <$> outcome
                keySet = either (const entry.entryKeySet) Just result
                -- A failed first request does not leave an entry.
                finished = entry {entryKeySet = keySet, entryRequest = Nothing} <$ keySet
            putMVar request.requestResult result
            pure (Open lastNumber (Map.update (const finished) key entries), ())
      _ -> pure (state, ())
  where
    newest (Just stored) fetched | stored.cachedNumber > fetched.cachedNumber = stored
    newest _ fetched = fetched
