module Output.Algorithm.StreakSpec (spec) where

import Test.Hspec
import Data.Time (LocalTime(..), fromGregorian, TimeOfDay(..))
import Output.Algorithm.Streak
    ( calculateStreak
    , isConsecutiveDay
    , StreakResult(..)
    )
import Output.Domain.Activity (ActivityEntry(..), Performance(..), Percentage(..))
import Output.Domain.Types (ExerciseType(Reading))

spec :: Spec
spec = do
    describe "isConsecutiveDay" $ do
        it "returns True for consecutive days" $ do
            isConsecutiveDay (2024, 11, 3) (2024, 11, 2) `shouldBe` True

        it "returns False for non-consecutive days" $ do
            isConsecutiveDay (2024, 11, 3) (2024, 11, 1) `shouldBe` False

        it "handles month boundaries correctly" $ do
            isConsecutiveDay (2024, 12, 1) (2024, 11, 30) `shouldBe` True

        it "handles year boundaries correctly" $ do
            isConsecutiveDay (2025, 1, 1) (2024, 12, 31) `shouldBe` True

    describe "calculateStreak" $ do
        it "returns 0 for empty activity list" $ do
            let now = makeLocalTime 2024 11 2
            calculateStreak now [] `shouldBe` StreakResult 0 False

        it "counts single activity as streak of 1" $ do
            let now = makeLocalTime 2024 11 2
            let activity = makeActivity now
            calculateStreak now [activity] `shouldBe` StreakResult 1 False

        it "counts consecutive daily activities" $ do
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 4)
            let act2 = makeActivity (makeLocalTime 2024 11 3)
            let act3 = makeActivity (makeLocalTime 2024 11 2)
            calculateStreak now [act1, act2, act3] `shouldBe` StreakResult 3 False

        it "bridges a single missed day inside the chain with grace" $ do
            -- Practiced today (11/4) and 11/2, missed 11/3: the grace day
            -- bridges the gap instead of resetting the streak.
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 4)
            let act2 = makeActivity (makeLocalTime 2024 11 2)  -- Gap on 11/3
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 True

        it "ignores duplicate dates" $ do
            let now = makeLocalTime 2024 11 3
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            let act2 = makeActivity (makeLocalTime 2024 11 3)
            let act3 = makeActivity (makeLocalTime 2024 11 2)
            calculateStreak now [act1, act2, act3] `shouldBe` StreakResult 2 False

        it "counts the chain when the newest activity is yesterday (no activity today)" $ do
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            let act2 = makeActivity (makeLocalTime 2024 11 2)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 False

        it "counts a single yesterday-only activity as streak of 1" $ do
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            calculateStreak now [act1] `shouldBe` StreakResult 1 False

        it "resets the streak after two consecutive missed days" $ do
            let now = makeLocalTime 2024 11 6
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            let act2 = makeActivity (makeLocalTime 2024 11 2)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 0 False

        it "counts from yesterday when today and yesterday are present" $ do
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 4)
            let act2 = makeActivity (makeLocalTime 2024 11 3)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 False

    describe "calculateStreak grace day" $ do
        it "preserves the streak across a single missed day, flagged as graced" $ do
            -- Last practice 11/3; today is 11/5, so 11/4 was missed once.
            let now = makeLocalTime 2024 11 5
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            let act2 = makeActivity (makeLocalTime 2024 11 2)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 True

        it "does not use grace when today's activity is present" $ do
            let now = makeLocalTime 2024 11 5
            let act1 = makeActivity (makeLocalTime 2024 11 5)
            let act2 = makeActivity (makeLocalTime 2024 11 4)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 False

        it "does not use grace when yesterday's activity is present" $ do
            let now = makeLocalTime 2024 11 5
            let act1 = makeActivity (makeLocalTime 2024 11 4)
            calculateStreak now [act1] `shouldBe` StreakResult 1 False

        it "bridges a single missed day when the chain ends yesterday" $ do
            -- Practiced 11/3 and 11/1, missed 11/2; today is 11/4 (no practice yet).
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 3)
            let act2 = makeActivity (makeLocalTime 2024 11 1)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 2 True

        it "does not bridge two consecutive missed days" $ do
            -- Practiced 11/4, then 11/1; 11/2 and 11/3 both missed (two-day gap).
            let now = makeLocalTime 2024 11 4
            let act1 = makeActivity (makeLocalTime 2024 11 4)
            let act2 = makeActivity (makeLocalTime 2024 11 1)
            calculateStreak now [act1, act2] `shouldBe` StreakResult 1 False

-- Helper functions
makeLocalTime :: Int -> Int -> Int -> LocalTime
makeLocalTime y m d = LocalTime
    (fromGregorian (fromIntegral y) m d)
    (TimeOfDay 12 0 0)

makeActivity :: LocalTime -> ActivityEntry
makeActivity time = ActivityEntry
    { actDate = time
    , actExerciseType = Reading
    , actVocabularyId = Nothing
    , actPerformance = Performance { perfAccuracy = 80, perfTimeSpent = 60, perfWpm = Nothing }
    , actSuccess = True
    , actNotes = Nothing
    }
