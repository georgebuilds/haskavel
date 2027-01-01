{-# LANGUAGE LambdaCase #-}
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
  requestKeySet,
) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (
  MVar,
  modifyMVar,
  newEmptyMVar,
  newMVar,
  putMVar,
  readMVar,
  swapMVar,
 )
import Control.Exception (
  AsyncException (ThreadKilled),
  SomeException,
  toException,
  try,
  uninterruptibleMask_,
 )
import Control.Monad (join)
import Data.Aeson (FromJSON, Value (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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

data CachedKeySet keys = CachedKeySet
  { cachedKeys :: !keys
  , cachedUnusable :: ![UnusableKey]
  , cachedSince :: !Instant
  -- ^ When the request for this set started.
  , cachedNumber :: !Int
  -- ^ Requests are numbered from their start. A higher number is a newer set.
  }

type Result keys = Either SomeException (CachedKeySet keys)

-- | A running request. It has its own thread, so a cancelled sign-in does not end it.
data Flight keys = Flight
  { flightThread :: !ThreadId
  , flightResult :: !(MVar (Result keys))
  }

data Entry keys = Entry
  { entryKeySet :: !(Maybe (CachedKeySet keys))
  , entryFlight :: !(Maybe (Flight keys))
  , entryRefreshedAt :: !(Maybe Instant)
  , entryLastNumber :: !Int
  }

-- | A process-local cache of key sets, keyed by the provider @jwks_uri@.
data KeySetCache keys = KeySetCache
  { cacheNanoseconds :: !(IO Word64)
  , cacheEntries :: !(MVar (Maybe (Map Text (Entry keys))))
  -- ^ 'Nothing' after the cache is closed.
  }

{- | Opens a public cache type for the library's own modules, so that the public
type stays abstract and its documentation does not show this module.
-}
class HasKeySetCache keys cache where
  keySetCache :: cache -> KeySetCache keys

-- | Creates an empty cache that reads elapsed nanoseconds from the given action.
newKeySetCache :: IO Word64 -> IO (KeySetCache keys)
newKeySetCache clock = KeySetCache clock <$> newMVar (Just Map.empty)

-- | Ends running requests and refuses new ones. Callers that wait get an error.
closeKeySetCache :: KeySetCache keys -> IO ()
closeKeySetCache cache = do
  entries <- swapMVar cache.cacheEntries Nothing
  for_ (foldMap Map.elems entries) $ \entry ->
    for_ entry.entryFlight $ \flight -> killThread flight.flightThread

-- | Runs a change of one entry. A closed cache gives the fallback.
withEntry :: KeySetCache keys -> Text -> a -> (Entry keys -> IO (Entry keys, a)) -> IO a
withEntry cache uri fallback change =
  modifyMVar cache.cacheEntries $ \case
    Nothing -> pure (Nothing, fallback)
    Just entries -> do
      (entry, result) <- change (Map.findWithDefault (Entry Nothing Nothing Nothing 0) uri entries)
      pure (Just (Map.insert uri entry entries), result)

freshKeySet :: Instant -> NominalDiffTime -> Entry keys -> Maybe (CachedKeySet keys)
freshKeySet time maxAge entry =
  case entry.entryKeySet of
    Just keySet | timeBetween keySet.cachedSince time <= maxAge -> Just keySet
    _ -> Nothing

-- | The cached set, unless it is older than the given age.
lookupKeySet ::
  KeySetCache keys -> Text -> UTCTime -> NominalDiffTime -> IO (Maybe (CachedKeySet keys))
lookupKeySet cache uri now maxAge = do
  time <- (`Instant` now) <$> cache.cacheNanoseconds
  withEntry cache uri Nothing $ \entry -> pure (entry, freshKeySet time maxAge entry)

-- | Stores a set from elsewhere. A request that is already running does not replace it.
storeKeySet :: KeySetCache keys -> Text -> UTCTime -> keys -> IO ()
storeKeySet cache uri now keys = do
  time <- (`Instant` now) <$> cache.cacheNanoseconds
  withEntry cache uri () $ \entry ->
    let number = entry.entryLastNumber + 1
     in pure
          ( entry {entryKeySet = Just (CachedKeySet keys [] time number), entryLastNumber = number}
          , ()
          )

data Need keys
  = -- | Any set that is not older than this.
    FreshWithin NominalDiffTime
  | -- | A newer set than this one, with at most one request in the interval.
    NewerThan (CachedKeySet keys) NominalDiffTime

data Answer keys
  = -- | A set that was in the cache.
    Cached (CachedKeySet keys)
  | -- | The result of a request that the caller started or joined.
    Requested (Result keys)

{- | Gives a cached set if it meets the need, and the result of a request if it
does not. There is at most one request for each @jwks_uri@ at a time, and every
caller that needs it gets its result, including a failure. 'NewerThan' gives the
caller's own set back when the interval does not allow a request yet. The
interval counts from the start of a request, whatever its result is.
-}
requestKeySet ::
  KeySetCache keys -> Text -> UTCTime -> Need keys -> IO (keys, [UnusableKey]) -> IO (Answer keys)
requestKeySet cache uri now need fetch = do
  time <- (`Instant` now) <$> cache.cacheNanoseconds
  join . withEntry cache uri (pure (Requested closed)) $ \entry ->
    case (available time entry, entry.entryFlight) of
      (Just keySet, _) -> pure (entry, pure (Cached keySet))
      (Nothing, Just flight) -> pure (entry, await flight)
      (Nothing, Nothing)
        | NewerThan used interval <- need
        , Just refreshedAt <- entry.entryRefreshedAt
        , timeBetween refreshedAt time < interval ->
            pure (entry, pure (Cached used))
        | otherwise -> do
            let number = entry.entryLastNumber + 1
            flight <- start time number
            pure
              ( entry
                  { entryFlight = Just flight
                  , entryLastNumber = number
                  , entryRefreshedAt = case need of
                      NewerThan _ _ -> Just time
                      FreshWithin _ -> entry.entryRefreshedAt
                  }
              , await flight
              )
  where
    closed = Left (toException ThreadKilled)
    await flight = Requested <$> readMVar flight.flightResult
    available time entry =
      case need of
        FreshWithin maxAge -> freshKeySet time maxAge entry
        NewerThan used _
          | Just keySet <- entry.entryKeySet
          , keySet.cachedNumber > used.cachedNumber ->
              Just keySet
          | otherwise -> Nothing
    -- 'withEntry' masks exceptions, so the new thread always reaches 'publish'.
    start time number = do
      result <- newEmptyMVar
      thread <- forkIOWithUnmask $ \unmask ->
        try (unmask fetch) >>= uninterruptibleMask_ . publish time number result
      pure (Flight thread result)
    publish time number result outcome = do
      published <- withEntry cache uri closed $ \entry ->
        let landed = entry {entryFlight = Nothing}
         in pure $ case (outcome, entry.entryKeySet) of
              (Left err, _) -> (landed, Left err)
              (Right _, Just newer) | newer.cachedNumber > number -> (landed, Right newer)
              (Right (keys, unusable), _) ->
                let keySet = CachedKeySet keys unusable time number
                 in (landed {entryKeySet = Just keySet}, Right keySet)
      putMVar result published
