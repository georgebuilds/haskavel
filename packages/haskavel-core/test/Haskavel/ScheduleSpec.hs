module Haskavel.ScheduleSpec (spec) where

import Data.IntSet qualified as IntSet
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (
  DayOfWeek (..),
  TimeOfDay (..),
  UTCTime (..),
  dayOfWeek,
  fromGregorian,
  secondsToDiffTime,
  timeToTimeOfDay,
  toGregorian,
 )
import Haskavel.Schedule (
  CronExpr (..),
  CronField (..),
  CronParseError (..),
  OverlapPolicy (..),
  ScheduleError (..),
  ScheduleRunStatus (..),
  ScheduledTask (..),
  emptyScheduleRegistry,
  floorToMinute,
  isDueAt,
  listScheduledTasks,
  parseCronExpr,
  registerScheduledTask,
  renderCronExpr,
  scheduleRunStatusCountsAsCompleted,
  schedulerLeadershipLockClassId,
  schedulerLeadershipLockObjId,
  schedulerOverlapLockClassId,
 )
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Test.QuickCheck (Gen, Property, chooseInt, elements, forAll, listOf1, property, (===))

mkUtc :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
mkUtc y m d hh mm ss =
  UTCTime (fromGregorian y m d) (secondsToDiffTime (fromIntegral (hh * 3600 + mm * 60 + ss)))

mustCron :: Text -> IO CronExpr
mustCron raw =
  case parseCronExpr raw of
    Right c -> pure c
    Left err -> fail ("Expected valid cron " <> T.unpack raw <> ", got: " <> show err)

genUtcTime :: Gen UTCTime
genUtcTime = do
  y <- chooseInt (2024, 2028)
  m <- chooseInt (1, 12)
  let maxDay =
        case m of
          2 -> if y `mod` 4 == 0 then 29 else 28
          4 -> 30
          6 -> 30
          9 -> 30
          11 -> 30
          _ -> 31
  d <- chooseInt (1, maxDay)
  hh <- chooseInt (0, 23)
  mm <- chooseInt (0, 59)
  ss <- chooseInt (0, 59)
  pure (mkUtc (fromIntegral y) m d hh mm ss)

genFieldSpec :: Int -> Int -> Gen Text
genFieldSpec lo hi = do
  mode <- elements ([0, 1, 2, 3, 4] :: [Int])
  case mode of
    0 -> pure "*"
    1 -> do
      step <- chooseInt (1, max 1 (hi - lo))
      pure ("*/" <> T.pack (show step))
    2 -> do
      vals <- listOf1 (chooseInt (lo, hi))
      pure (T.intercalate "," (map (T.pack . show) (take 4 vals)))
    3 -> do
      a <- chooseInt (lo, hi)
      b <- chooseInt (a, hi)
      pure (T.pack (show a) <> "-" <> T.pack (show b))
    _ -> do
      a <- chooseInt (lo, hi)
      b <- chooseInt (a, hi)
      step <- chooseInt (1, max 1 (b - a + 1))
      pure (T.pack (show a) <> "-" <> T.pack (show b) <> "/" <> T.pack (show step))

genValidCronText :: Gen Text
genValidCronText = do
  m <- genFieldSpec 0 59
  h <- genFieldSpec 0 23
  dom <- genFieldSpec 1 31
  mon <- genFieldSpec 1 12
  dow <- genFieldSpec 0 7
  pure (T.unwords [m, h, dom, mon, dow])

propFloorToMinuteIdempotent :: Property
propFloorToMinuteIdempotent =
  forAll genUtcTime $ \ts ->
    let floored = floorToMinute ts
     in floorToMinute floored === floored

propCronMatchesFieldPredicates :: Property
propCronMatchesFieldPredicates =
  forAll genValidCronText $ \cronTxt ->
    forAll genUtcTime $ \ts ->
      case parseCronExpr cronTxt of
        Left err -> error ("Generated invalid cron: " <> T.unpack cronTxt <> " -> " <> show err)
        Right expr ->
          let (_, mon, dom) = toGregorian (utctDay ts)
              tod = timeToTimeOfDay (utctDayTime ts)
              dow =
                case dayOfWeek (utctDay ts) of
                  Sunday -> 0
                  Monday -> 1
                  Tuesday -> 2
                  Wednesday -> 3
                  Thursday -> 4
                  Friday -> 5
                  Saturday -> 6
              domOk = IntSet.member dom expr.cronDaysOfMonth
              dowOk = IntSet.member dow expr.cronDaysOfWeek
              dayOk =
                if not expr.cronDomWildcard && not expr.cronDowWildcard
                  then domOk || dowOk
                  else domOk && dowOk
              expected =
                IntSet.member (todMin tod) expr.cronMinutes
                  && IntSet.member (todHour tod) expr.cronHours
                  && IntSet.member mon expr.cronMonths
                  && dayOk
           in isDueAt expr ts === expected

spec :: Spec
spec = describe "Haskavel.Schedule (CR-01..CR-04 pure unit & QuickCheck)" $ do
  it "locks advisory lock class IDs to Stage 3 Shared Seam Contract constants" $ do
    schedulerLeadershipLockClassId `shouldBe` 1819436653
    schedulerLeadershipLockObjId `shouldBe` 1
    schedulerOverlapLockClassId `shouldBe` 1819436654

  it "CR-01: parses valid 5-field POSIX expressions, steps, ranges, lists, and Sunday 0/7" $ do
    cEvery15 <- mustCron "*/15 * * * *"
    renderCronExpr cEvery15 `shouldBe` "*/15 * * * *"
    cEvery15.cronMinutes `shouldBe` IntSet.fromList [0, 15, 30, 45]
    cEvery15.cronDomWildcard `shouldBe` True
    cEvery15.cronDowWildcard `shouldBe` True

    cRangeStep <- mustCron "5-15/5 9,17 1-3 1,12 5-7"
    cRangeStep.cronMinutes `shouldBe` IntSet.fromList [5, 10, 15]
    cRangeStep.cronHours `shouldBe` IntSet.fromList [9, 17]
    cRangeStep.cronDaysOfMonth `shouldBe` IntSet.fromList [1, 2, 3]
    cRangeStep.cronMonths `shouldBe` IntSet.fromList [1, 12]
    cRangeStep.cronDaysOfWeek `shouldBe` IntSet.fromList [0, 5, 6]
    cRangeStep.cronDomWildcard `shouldBe` False
    cRangeStep.cronDowWildcard `shouldBe` False

    cStartStep <- mustCron "10/20 * * * 7"
    cStartStep.cronMinutes `shouldBe` IntSet.fromList [10, 30, 50]
    cStartStep.cronDaysOfWeek `shouldBe` IntSet.singleton 0

    cSun0 <- mustCron "0 0 * * 0"
    cSun7 <- mustCron "0 0 * * 7"
    cSun0.cronDaysOfWeek `shouldBe` cSun7.cronDaysOfWeek

  it "CR-02: proves UTC minute/hour/leap-day boundaries and POSIX DOM/DOW union vs wildcard rules" $ do
    -- Minute 0/59 and hour 0/23 boundaries
    cEdges <- mustCron "0,59 0,23 * * *"
    isDueAt cEdges (mkUtc 2026 12 5 0 0 0) `shouldBe` True
    isDueAt cEdges (mkUtc 2026 12 5 0 0 59) `shouldBe` True
    isDueAt cEdges (mkUtc 2026 12 5 23 59 30) `shouldBe` True
    isDueAt cEdges (mkUtc 2026 12 5 12 30 0) `shouldBe` False

    -- Leap day Feb 29 (2024 is leap year)
    cLeap <- mustCron "0 9 29 2 *"
    isDueAt cLeap (mkUtc 2024 2 29 9 0 0) `shouldBe` True
    isDueAt cLeap (mkUtc 2024 2 28 9 0 0) `shouldBe` False
    isDueAt cLeap (mkUtc 2026 2 28 9 0 0) `shouldBe` False

    -- POSIX DOM/DOW union when BOTH DOM and DOW are restricted:
    -- 2026-12-05 is Saturday (6); 2026-12-06 is Sunday (0); 2026-12-15 is Tuesday (2).
    cUnion <- mustCron "0 9 15 * 0"
    isDueAt cUnion (mkUtc 2026 12 15 9 0 0) `shouldBe` True -- matches DOM 15
    isDueAt cUnion (mkUtc 2026 12 6 9 0 0) `shouldBe` True -- matches DOW Sunday
    isDueAt cUnion (mkUtc 2026 12 5 9 0 0) `shouldBe` False -- Saturday the 5th matches neither

    -- Wildcard DOM restricts strictly by DOW
    cDowOnly <- mustCron "0 9 * * 0"
    isDueAt cDowOnly (mkUtc 2026 12 6 9 0 0) `shouldBe` True
    isDueAt cDowOnly (mkUtc 2026 12 15 9 0 0) `shouldBe` False

    -- floorToMinute strips seconds
    floorToMinute (mkUtc 2026 12 5 9 15 47) `shouldBe` mkUtc 2026 12 5 9 15 0

  it "CR-03a: QuickCheck proves floorToMinute idempotence across generated UTC timestamps" $
    property propFloorToMinuteIdempotent

  it "CR-03b: QuickCheck proves isDueAt equivalence across generated 5-field POSIX schedules" $
    property propCronMatchesFieldPredicates

  it
    "CR-04: rejects malformed cron expressions with structured CronParseError and validates ScheduleRegistry"
    $ do
      parseCronExpr "* * * *" `shouldBe` Left (CronWrongFieldCount 4)
      parseCronExpr "* * * * * *" `shouldBe` Left (CronWrongFieldCount 6)
      parseCronExpr "" `shouldBe` Left (CronWrongFieldCount 0)
      parseCronExpr "60 * * * *" `shouldSatisfy` isFieldErr CronMinute
      parseCronExpr "* 24 * * *" `shouldSatisfy` isFieldErr CronHour
      parseCronExpr "* * 0 * *" `shouldSatisfy` isFieldErr CronDayOfMonth
      parseCronExpr "* * 32 * *" `shouldSatisfy` isFieldErr CronDayOfMonth
      parseCronExpr "* * * 0 *" `shouldSatisfy` isFieldErr CronMonth
      parseCronExpr "* * * 13 *" `shouldSatisfy` isFieldErr CronMonth
      parseCronExpr "* * * * 8" `shouldSatisfy` isFieldErr CronDayOfWeek
      parseCronExpr "*/0 * * * *" `shouldSatisfy` isFieldErr CronMinute
      parseCronExpr "5-2 * * * *" `shouldSatisfy` isFieldErr CronMinute
      parseCronExpr "1,,2 * * * *" `shouldSatisfy` isFieldErr CronMinute
      parseCronExpr "1, * * * *" `shouldSatisfy` isFieldErr CronMinute
      parseCronExpr "abc * * * *" `shouldSatisfy` isFieldErr CronMinute

      c <- mustCron "* * * * *"
      let mkTask name =
            ScheduledTask
              { taskName = name
              , taskDescription = "test"
              , taskCron = c
              , taskOverlapPolicy = SkipIfRunning
              , taskLeaseSeconds = 60
              , taskAction = const (pure ())
              }
      fmap
        (map (.taskName) . listScheduledTasks)
        (registerScheduledTask (mkTask "") emptyScheduleRegistry)
        `shouldSatisfy` isInvalidName
      fmap
        (map (.taskName) . listScheduledTasks)
        (registerScheduledTask (mkTask "has space") emptyScheduleRegistry)
        `shouldSatisfy` isInvalidName
      case registerScheduledTask (mkTask "task.one") emptyScheduleRegistry of
        Left err -> expectationFailure ("Expected registration to succeed, got: " <> show err)
        Right reg1 -> do
          map (.taskName) (listScheduledTasks reg1) `shouldBe` ["task.one"]
          fmap (map (.taskName) . listScheduledTasks) (registerScheduledTask (mkTask "task.one") reg1)
            `shouldBe` Left (ScheduleDuplicateTask "task.one")

  it "CR-05: admitted background tasks are not counted as completed executions" $ do
    scheduleRunStatusCountsAsCompleted RunStarted `shouldBe` False
    scheduleRunStatusCountsAsCompleted RunSucceeded `shouldBe` True
    scheduleRunStatusCountsAsCompleted (RunFailed "boom") `shouldBe` True
    scheduleRunStatusCountsAsCompleted RunTimedOut `shouldBe` True
    scheduleRunStatusCountsAsCompleted RunSkippedOverlap `shouldBe` False
    scheduleRunStatusCountsAsCompleted RunSkippedAlreadyRan `shouldBe` False
  where
    isFieldErr expected (Left (CronInvalidField f _ _)) = f == expected
    isFieldErr _ _ = False

    isInvalidName (Left (ScheduleInvalidTaskName _)) = True
    isInvalidName _ = False
