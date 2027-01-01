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
  HasKeySetCache (..),
  newKeySetCache,
  lookupKeySet,
  storeKeySet,
  refreshKeySet,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import Data.Aeson (FromJSON, Value (..))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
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
  , cachedVersion :: !Int
  -- ^ Increases with every stored set, so that a caller can see a newer one.
  }

data Entry keys = Entry
  { entryKeySet :: !(Maybe (CachedKeySet keys))
  , entryRefreshedAt :: !(Maybe UTCTime)
  , entryRefreshLock :: !(MVar ())
  }

-- | A process-local cache of key sets, keyed by the provider @jwks_uri@.
newtype KeySetCache keys = KeySetCache (MVar (Map Text (Entry keys)))

{- | Opens a public cache type for the library's own modules, so that the public
type stays abstract and its documentation does not show this module.
-}
class HasKeySetCache keys cache where
  keySetCache :: cache -> KeySetCache keys

newKeySetCache :: IO (KeySetCache keys)
newKeySetCache = KeySetCache <$> newMVar Map.empty

-- | The cached set, whatever its age.
lookupKeySet :: KeySetCache keys -> Text -> IO (Maybe (CachedKeySet keys))
lookupKeySet (KeySetCache entries) uri =
  withMVar entries $ \cache -> pure (Map.lookup uri cache >>= (.entryKeySet))

storeKeySet ::
  KeySetCache keys -> Text -> UTCTime -> keys -> [UnusableKey] -> IO (CachedKeySet keys)
storeKeySet cache uri now keys unusable =
  modifyEntry cache uri $ \entry ->
    let stored =
          CachedKeySet
            { cachedKeys = keys
            , cachedUnusable = unusable
            , cachedAt = now
            , cachedVersion = maybe 0 ((+ 1) . (.cachedVersion)) entry.entryKeySet
            }
     in (entry {entryKeySet = Just stored}, stored)

modifyEntry :: KeySetCache keys -> Text -> (Entry keys -> (Entry keys, a)) -> IO a
modifyEntry (KeySetCache entries) uri change = do
  lock <- newMVar ()
  modifyMVar entries $ \cache ->
    let current = Map.findWithDefault (Entry Nothing Nothing lock) uri cache
        (updated, result) = change current
     in pure (Map.insert uri updated cache, result)

{- | Fetches a newer set than the one the caller used, at most once in the given
interval for each @jwks_uri@. Callers that arrive during a fetch wait for it and
share its result. Within the interval the caller gets the cached set back.
-}
refreshKeySet ::
  KeySetCache keys ->
  Text ->
  UTCTime ->
  NominalDiffTime ->
  -- | The set in which the caller did not find its key
  CachedKeySet keys ->
  -- | Fetches and stores a new set
  IO (Either err (CachedKeySet keys)) ->
  IO (Either err (CachedKeySet keys))
refreshKeySet cache uri now interval used fetch = do
  lock <- modifyEntry cache uri (\entry -> (entry, entry.entryRefreshLock))
  withMVar lock $ \() -> do
    decision <- modifyEntry cache uri decide
    maybe fetch (pure . Right) decision
  where
    decide entry
      | Just current <- entry.entryKeySet
      , current.cachedVersion /= used.cachedVersion =
          (entry, Just current)
      | Just refreshedAt <- entry.entryRefreshedAt
      , -- A waiting caller can have a slightly older clock reading.
        abs (diffUTCTime now refreshedAt) < interval =
          (entry, Just used)
      | otherwise = (entry {entryRefreshedAt = Just now}, Nothing)
