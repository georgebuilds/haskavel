module Haskavel.CacheSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, readTVarIO)
import Control.Exception (try)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Haskavel.Cache (
  CacheBackendScope (..),
  CacheError (..),
  CacheKey,
  CacheStore (..),
  cacheRememberWith,
  defaultLocalCacheMaxEntries,
  mkCacheKey,
  newLocalMemoryCache,
  unCacheKey,
 )
import Haskavel.Services (Clock (..), LogEntry (..), LogLevel (..), Logger (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)

data SampleDto = SampleDto
  { sampleTitle :: !Text
  , sampleCount :: !Int
  }
  deriving stock (Eq, Show)

instance ToJSON SampleDto where
  toJSON d = object ["count" .= d.sampleCount, "title" .= d.sampleTitle]

instance FromJSON SampleDto where
  parseJSON = withObject "SampleDto" $ \o ->
    SampleDto <$> o .: "title" <*> o .: "count"

mustKey :: Text -> IO CacheKey
mustKey raw =
  case mkCacheKey raw of
    Right k -> pure k
    Left err -> fail ("Expected valid cache key " <> T.unpack raw <> ", got: " <> show err)

spec :: Spec
spec = describe "Haskavel.Cache (CA-01, CA-02, CA-04)" $ do
  it "CA-01: validates CacheKey length, non-empty, no whitespace, and no control characters" $ do
    case mkCacheKey "posts:published:page:1" of
      Right k -> unCacheKey k `shouldBe` "posts:published:page:1"
      Left err -> expectationFailure ("Expected valid key, got: " <> show err)

    case mkCacheKey (T.replicate 250 "a") of
      Right k -> T.length (unCacheKey k) `shouldBe` 250
      Left err -> expectationFailure ("Expected 250-char key to succeed, got: " <> show err)

    mkCacheKey "" `shouldSatisfy` isInvalidKey
    mkCacheKey (T.replicate 251 "a") `shouldSatisfy` isInvalidKey
    mkCacheKey "has space" `shouldSatisfy` isInvalidKey
    mkCacheKey "has\ttab" `shouldSatisfy` isInvalidKey
    mkCacheKey "has\nnewline" `shouldSatisfy` isInvalidKey
    mkCacheKey "has\0nul" `shouldSatisfy` isInvalidKey
    mkCacheKey "has\x7f\&del" `shouldSatisfy` isInvalidKey

  it "CA-02: cacheRememberWith serves hits, self-heals JSON decode mismatches, and expires via Clock" $ do
    let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 0)
    clockVar <- newTVarIO t0
    logsVar <- newTVarIO ([] :: [LogEntry])
    computesVar <- newTVarIO (0 :: Int)
    let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
        advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
        logger =
          Logger
            { minLogLevel = LogDebug
            , writeLog = \entry -> atomically (modifyTVar' logsVar (<> [entry]))
            }
    store <- newLocalMemoryCache clk defaultLocalCacheMaxEntries
    store.cacheScope `shouldBe` LocalProcessOnly
    k <- mustKey "stats/daily/2026-12-05"

    let computeDto = do
          n <- atomically $ do
            modifyTVar' computesVar (+ 1)
            readTVar computesVar
          pure (SampleDto "Daily Digest" n)

    -- Reject non-positive TTL
    badTtl <- try @CacheError (store.cachePut k (toJSON ("x" :: Text)) 0)
    badTtl `shouldBe` Left (CacheInvalidTtl 0)
    badRemember <- try @CacheError (cacheRememberWith store logger k (-5) computeDto)
    badRemember `shouldBe` Left (CacheInvalidTtl (-5))

    -- Miss computes once; second call is a cache hit
    r1 <- cacheRememberWith store logger k 60 computeDto
    r2 <- cacheRememberWith store logger k 60 computeDto
    r1 `shouldBe` SampleDto "Daily Digest" 1
    r2 `shouldBe` SampleDto "Daily Digest" 1
    readTVarIO computesVar >>= (`shouldBe` 1)

    -- Stale JSON schema mismatch triggers delete + LogWarn (without payload bytes) + recompute
    store.cachePut k (object ["secretPayload" .= ("never-log-me" :: Text)]) 60
    r3 <- cacheRememberWith store logger k 60 computeDto
    r3 `shouldBe` SampleDto "Daily Digest" 2
    readTVarIO computesVar >>= (`shouldBe` 2)
    logs <- readTVarIO logsVar
    case filter (\e -> e.logMessage == "cache.decode_miss") logs of
      [warnEntry] -> do
        warnEntry.logLevel `shouldBe` LogWarn
        Map.lookup "key" warnEntry.logFields `shouldBe` Just (toJSON ("stats/daily/2026-12-05" :: Text))
        show warnEntry `shouldSatisfy` (not . ("never-log-me" `isInfixOfStr`))
      other -> expectationFailure ("Expected 1 cache.decode_miss warning, got: " <> show other)

    -- Advancing Clock past TTL expires entry
    advance 60
    store.cacheGet k >>= (`shouldBe` Nothing)
    r4 <- cacheRememberWith store logger k 60 computeDto
    r4 `shouldBe` SampleDto "Daily Digest" 3

  it "CA-04: newLocalMemoryCache enforces bounded eviction and selective cachePruneExpired" $ do
    let t0 = UTCTime (fromGregorian 2026 12 5) (secondsToDiffTime 100)
    clockVar <- newTVarIO t0
    let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
        advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
    store <- newLocalMemoryCache clk 3
    k1 <- mustKey "k1"
    k2 <- mustKey "k2"
    k3 <- mustKey "k3"
    k4 <- mustKey "k4"

    store.cachePut k1 (toJSON (1 :: Int)) 10
    store.cachePut k2 (toJSON (2 :: Int)) 30
    store.cachePut k3 (toJSON (3 :: Int)) 60

    -- Inserting a 4th key at capacity 3 evicts the earliest-expiring entry (k1)
    store.cachePut k4 (toJSON (4 :: Int)) 90
    store.cacheGet k1 >>= (`shouldBe` Nothing)
    store.cacheGet k2 >>= (`shouldBe` Just (toJSON (2 :: Int)))
    store.cacheGet k3 >>= (`shouldBe` Just (toJSON (3 :: Int)))
    store.cacheGet k4 >>= (`shouldBe` Just (toJSON (4 :: Int)))

    -- Advancing by 35s expires only k2; cachePruneExpired deletes 1 row and keeps k3, k4
    advance 35
    pruned <- store.cachePruneExpired
    pruned `shouldBe` 1
    store.cacheGet k2 >>= (`shouldBe` Nothing)
    store.cacheGet k3 >>= (`shouldBe` Just (toJSON (3 :: Int)))
    store.cacheGet k4 >>= (`shouldBe` Just (toJSON (4 :: Int)))
  where
    isInvalidKey (Left (InvalidCacheKey _)) = True
    isInvalidKey _ = False

    isInfixOfStr needle haystack = T.pack needle `T.isInfixOf` T.pack haystack
