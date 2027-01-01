{-# OPTIONS_HADDOCK hide #-}

{- |
Module      : Haskavel.OAuth.KeySet
Description : Key set decoding and the cache that limits refreshes.
License     : MIT

Not exposed by the library. "Haskavel.OAuth.Jwks" exports the public part.
The key type is a parameter, because that module defines it.
-}
module Haskavel.OAuth.KeySet (
  UnusableKey (..),
  decodeKeySet,
  CachedKeySet (..),
  KeySetCache,
  MonotonicTime,
  cacheClock,
  keySetAge,
  HasKeySetCache (..),
  newKeySetCache,
  lookupKeySet,
  storeKeySet,
  refreshKeySet,
) where

import Control.Concurrent (forkIOWithUnmask)
import Control.Concurrent.MVar (
  MVar,
  modifyMVar,
  newEmptyMVar,
  newMVar,
  putMVar,
  readMVar,
  takeMVar,
  withMVar,
 )
import Control.Exception (SomeException, mask, onException, throwIO, try)
import Data.Aeson (FromJSON, Value (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime)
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

{- | Decodes an RFC 7517 key set. An entry that does not decode, or that has
duplicate members, is skipped and reported. A set without any usable key is an
error, so that it does not look like an unknown key ID later.
-}
decodeKeySet :: FromJSON key => ByteString -> Either Text ([key], [UnusableKey])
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
    decodeEntry entry = first (UnusableKey (keyIds entry)) (decodeDocument entry)
    keyIds (DocumentObject members) = [kid | ("kid", DocumentScalar (String kid)) <- members]
    keyIds _ = []

data CachedKeySet keys = CachedKeySet
  { cachedKeys :: !keys
  , cachedUnusable :: ![UnusableKey]
  , cachedAt :: !UTCTime
  -- ^ Only for the public functions that take a 'UTCTime'.
  , cachedSince :: !MonotonicTime
  -- ^ When the fetch of this set started.
  , cachedVersion :: !Int
  -- ^ Increases with every stored set, so that a caller can see a newer one.
  }

data Entry keys = Entry
  { entryKeySet :: !(Maybe (CachedKeySet keys))
  , entryRefreshedAt :: !(Maybe MonotonicTime)
  , entryRefreshLock :: !(MVar ())
  }

-- | A reading of a clock that does not change when the system time is corrected.
newtype MonotonicTime = MonotonicTime Word64

elapsedBetween :: MonotonicTime -> MonotonicTime -> NominalDiffTime
elapsedBetween (MonotonicTime from) (MonotonicTime to) =
  fromRational (toRational (toInteger to - toInteger from) / 1_000_000_000)

-- | A process-local cache of key sets, keyed by the provider @jwks_uri@.
data KeySetCache keys = KeySetCache
  { cacheNanoseconds :: !(IO Word64)
  , cacheEntries :: !(MVar (Map Text (Entry keys)))
  }

cacheClock :: KeySetCache keys -> IO MonotonicTime
cacheClock cache = MonotonicTime <$> cache.cacheNanoseconds

-- | The elapsed time since the fetch of a cached set started.
keySetAge :: KeySetCache keys -> CachedKeySet keys -> IO NominalDiffTime
keySetAge cache keySet = elapsedBetween keySet.cachedSince <$> cacheClock cache

{- | Opens a public cache type for the library's own modules, so that the public
type stays abstract and its documentation does not show this module.
-}
class HasKeySetCache keys cache where
  keySetCache :: cache -> KeySetCache keys

-- | Creates an empty cache that reads elapsed nanoseconds from the given action.
newKeySetCache :: IO Word64 -> IO (KeySetCache keys)
newKeySetCache clock = KeySetCache clock <$> newMVar Map.empty

-- | The cached set, whatever its age.
lookupKeySet :: KeySetCache keys -> Text -> IO (Maybe (CachedKeySet keys))
lookupKeySet cache uri =
  withMVar cache.cacheEntries $ \entries -> pure (Map.lookup uri entries >>= (.entryKeySet))

storeKeySet ::
  KeySetCache keys ->
  Text ->
  UTCTime ->
  MonotonicTime ->
  keys ->
  [UnusableKey] ->
  IO (CachedKeySet keys)
storeKeySet cache uri now since keys unusable =
  modifyEntry cache uri $ \entry ->
    let stored =
          CachedKeySet
            { cachedKeys = keys
            , cachedUnusable = unusable
            , cachedAt = now
            , cachedSince = since
            , cachedVersion = maybe 0 ((+ 1) . (.cachedVersion)) entry.entryKeySet
            }
     in (entry {entryKeySet = Just stored}, stored)

modifyEntry :: KeySetCache keys -> Text -> (Entry keys -> (Entry keys, a)) -> IO a
modifyEntry cache uri change = do
  lock <- newMVar ()
  modifyMVar cache.cacheEntries $ \entries ->
    let current = Map.findWithDefault (Entry Nothing Nothing lock) uri entries
        (updated, result) = change current
     in pure (Map.insert uri updated entries, result)

{- | Fetches a newer set than the one the caller used, at most once in the given
interval for each @jwks_uri@. Callers that arrive during a fetch wait for it and
share its result. Within the interval the caller gets the cached set back.

The fetch counts from its start, and it runs in its own thread. A sign-in that is
cancelled during the fetch therefore still uses up the interval, and the callers
that wait still get the new set.
-}
refreshKeySet ::
  KeySetCache keys ->
  Text ->
  NominalDiffTime ->
  -- | The set in which the caller did not find its key
  CachedKeySet keys ->
  -- | Fetches and stores a new set
  IO (Either err (CachedKeySet keys)) ->
  IO (Either err (CachedKeySet keys))
refreshKeySet cache uri interval used fetch = do
  lock <- modifyEntry cache uri (\entry -> (entry, entry.entryRefreshLock))
  mask $ \restore -> do
    takeMVar lock
    decision <-
      (cacheClock cache >>= modifyEntry cache uri . decide) `onException` putMVar lock ()
    case decision of
      Just current -> putMVar lock () >> pure (Right current)
      Nothing -> do
        result <- newEmptyMVar
        -- The new thread releases the lock, not the caller.
        _ <-
          forkIOWithUnmask
            ( \unmask -> do
                outcome <- try @SomeException (unmask fetch)
                putMVar lock ()
                putMVar result outcome
            )
            `onException` putMVar lock ()
        restore (readMVar result) >>= either throwIO pure
  where
    decide time entry
      | Just current <- entry.entryKeySet
      , current.cachedVersion /= used.cachedVersion =
          (entry, Just current)
      | Just refreshedAt <- entry.entryRefreshedAt
      , elapsedBetween refreshedAt time < interval =
          (entry, Just used)
      | otherwise = (entry {entryRefreshedAt = Just time}, Nothing)
