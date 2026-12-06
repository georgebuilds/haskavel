module Haskavel.AuthThrottleSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Monad (replicateM_)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, secondsToDiffTime)
import Haskavel.Auth.Throttle (
  LoginThrottle (..),
  ThrottleConfig (..),
  ThrottleDecision (..),
  emailIpThrottleKey,
  inMemoryLoginThrottle,
  inMemoryLoginThrottleBounded,
  ipThrottleKey,
 )
import Haskavel.Services (Clock (..))
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldNotBe, shouldSatisfy)

spec :: Spec
spec = describe "Haskavel.Auth.Throttle (AU-12 unit)" $ do
  it "enforces sliding-window email+IP and IP buckets, clears on success, and expires via Clock" $ do
    let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 0)
    clockVar <- newTVarIO t0
    let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
        advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
        cfg =
          ThrottleConfig
            { maxEmailIpAttempts = 3
            , maxIpAttempts = 5
            , windowSeconds = 600
            }
    throttle <- inMemoryLoginThrottle clk cfg

    -- Keys are SHA-256 hashed and case-insensitive on email
    let k1 = emailIpThrottleKey "Ada@Example.Test" (Just "10.0.0.1")
        k2 = emailIpThrottleKey "ada@example.test" (Just "10.0.0.1")
    k1 `shouldBe` k2
    T.length k1 `shouldBe` 64
    k1 `shouldSatisfy` (not . T.isInfixOf "ada@example.test")
    ipThrottleKey (Just "10.0.0.1") `shouldNotBe` k1

    -- 3 failures block email+IP bucket
    throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
    replicateM_ 3 (throttle.recordLoginAttempt "ada@example.test" (Just "10.0.0.1") False)
    dec1 <- throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1")
    case dec1 of
      ThrottleBlocked retrySecs -> retrySecs `shouldSatisfy` (> 0)
      ThrottleAllowed -> expectationFailure "Expected email+IP throttle block"

    -- Different email from same IP is still allowed until IP ceiling (5) is reached
    throttle.checkLoginThrottle "other@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
    replicateM_ 2 (throttle.recordLoginAttempt "other@example.test" (Just "10.0.0.1") False)
    decIp <- throttle.checkLoginThrottle "third@example.test" (Just "10.0.0.1")
    case decIp of
      ThrottleBlocked retrySecs -> retrySecs `shouldSatisfy` (> 0)
      ThrottleAllowed -> expectationFailure "Expected per-IP throttle block after 5 attempts"

    -- Advancing clock past window lifts the block
    advance 601
    throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
    throttle.checkLoginThrottle "third@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)

    -- Successful login resets email+IP failure streak
    replicateM_ 3 (throttle.recordLoginAttempt "ada@example.test" (Just "10.0.0.2") False)
    throttle.clearLoginFailures "ada@example.test" (Just "10.0.0.2")
    throttle.checkLoginThrottle "ada@example.test" (Just "10.0.0.2") >>= (`shouldBe` ThrottleAllowed)

  it
    "M-08: bounds inMemoryLoginThrottleBounded map size by sweeping expired and evicting stalest buckets"
    $ do
      let t0 = UTCTime (fromGregorian 2026 12 4) (secondsToDiffTime 100)
      clockVar <- newTVarIO t0
      let clk = Clock {nowUtc = readTVarIO clockVar, monotonicNsec = pure 0}
          advance secs = atomically (modifyTVar' clockVar (addUTCTime secs))
          cfg = ThrottleConfig {maxEmailIpAttempts = 1, maxIpAttempts = 10, windowSeconds = 600}
      throttle <- inMemoryLoginThrottleBounded clk cfg 2
      -- Fail user1 at t=0 (creates ek1 + ik1 -> 2 entries)
      throttle.recordLoginAttempt "u1@example.test" (Just "10.0.0.1") False
      advance 10
      -- Fail user2 at t=10 -> evicts stalest buckets from u1 so map never exceeds capacity 2
      throttle.recordLoginAttempt "u2@example.test" (Just "10.0.0.2") False
      throttle.checkLoginThrottle "u1@example.test" (Just "10.0.0.1") >>= (`shouldBe` ThrottleAllowed)
      throttle.checkLoginThrottle "u2@example.test" (Just "10.0.0.2")
        >>= (`shouldSatisfy` (\d -> case d of ThrottleBlocked _ -> True; ThrottleAllowed -> False))
