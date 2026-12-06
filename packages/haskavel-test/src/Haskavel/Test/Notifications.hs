{- |
Module      : Haskavel.Test.Notifications
Description : Capturing notification spy and Hspec assertions for Haskavel.Notifications.
License     : MIT
-}
module Haskavel.Test.Notifications (
  CapturingNotificationSpy (..),
  newCapturingNotificationSpy,
  recordCapturedNotification,
  readCapturedNotifications,
  clearCapturedNotifications,
  withScopedNotificationSpy,
  assertNotificationCount,
  assertNotificationSentTo,
  assertNotificationChannels,
) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (when)
import Data.Int (Int64)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Stack (HasCallStack)
import Haskavel.Notifications (NotificationChannel, NotificationSpec (..))
import Test.Hspec (Expectation, expectationFailure, shouldBe)

newtype CapturingNotificationSpy = CapturingNotificationSpy
  { capturedSpecsVar :: TVar [NotificationSpec]
  }

newCapturingNotificationSpy :: IO CapturingNotificationSpy
newCapturingNotificationSpy = CapturingNotificationSpy <$> newTVarIO []

recordCapturedNotification :: CapturingNotificationSpy -> NotificationSpec -> IO ()
recordCapturedNotification spy spec =
  atomically (modifyTVar' spy.capturedSpecsVar (<> [spec]))

readCapturedNotifications :: CapturingNotificationSpy -> IO [NotificationSpec]
readCapturedNotifications spy = readTVarIO spy.capturedSpecsVar

clearCapturedNotifications :: CapturingNotificationSpy -> IO ()
clearCapturedNotifications spy = atomically (writeTVar spy.capturedSpecsVar [])

withScopedNotificationSpy :: CapturingNotificationSpy -> IO a -> IO a
withScopedNotificationSpy spy = bracket_ (clearCapturedNotifications spy) (clearCapturedNotifications spy)

summarizeSpecs :: [NotificationSpec] -> String
summarizeSpecs [] = "(none)"
summarizeSpecs specs =
  T.unpack
    ( T.intercalate
        "; "
        [ "recipient=" <> T.pack (show s.specRecipientId) <> " type=" <> s.specType
        | s <- specs
        ]
    )

assertNotificationCount :: HasCallStack => Int -> CapturingNotificationSpy -> Expectation
assertNotificationCount expected spy = do
  specs <- readCapturedNotifications spy
  when (length specs /= expected) $
    expectationFailure
      ( "Expected "
          <> show expected
          <> " notification(s), but captured "
          <> show (length specs)
          <> ": "
          <> summarizeSpecs specs
      )

assertNotificationSentTo ::
  HasCallStack =>
  Int64 ->
  Text ->
  CapturingNotificationSpy ->
  IO NotificationSpec
assertNotificationSentTo recipientId notifType spy = do
  specs <- readCapturedNotifications spy
  case filter (\s -> s.specRecipientId == recipientId && s.specType == notifType) specs of
    (s : _) -> pure s
    [] -> do
      let errMsg =
            "Expected notification "
              <> show notifType
              <> " for recipient "
              <> show recipientId
              <> ", but captured: "
              <> summarizeSpecs specs
      expectationFailure errMsg
      fail errMsg

assertNotificationChannels ::
  HasCallStack => [NotificationChannel] -> NotificationSpec -> Expectation
assertNotificationChannels expected spec =
  sort spec.specChannels `shouldBe` sort expected
