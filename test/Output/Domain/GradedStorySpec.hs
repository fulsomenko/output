{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the graded-story MVP core: the known-vocab seed in the story
-- prompt, the chars/min reading-speed computation, and the reading-event
-- activity entry (duration + char count).
module Output.Domain.GradedStorySpec (spec) where

import Data.Time (LocalTime (..), fromGregorian, TimeOfDay (..))
import qualified Data.Text as T
import Test.Hspec

import Output.Domain.Activity (ActivityEntry (..), Performance (..))
import Output.Domain.GradedStory
import Output.Domain.Types (ExerciseType (..))

spec :: Spec
spec = do
    describe "storyPrompt" $ do
        it "includes every known-vocab word as the seed" $ do
            let p = storyPrompt ["물", "사과", "책"]
            T.unpack p `shouldContain` "물"
            T.unpack p `shouldContain` "사과"
            T.unpack p `shouldContain` "책"

        it "mentions the ~98% coverage target" $
            T.unpack (storyPrompt ["물"]) `shouldContain` "98"

        it "handles an empty known-vocab list" $
            storyPrompt [] `shouldSatisfy` (not . T.null)

    describe "charsPerMin" $ do
        it "is 100 chars/min for 100 chars in 60 seconds" $
            charsPerMin 60 100 `shouldBe` 100

        it "scales with the elapsed time" $ do
            charsPerMin 30 50 `shouldBe` 100    -- 50 chars in half a minute
            charsPerMin 120 240 `shouldBe` 120  -- 240 chars in two minutes

        it "is 0 when no time has elapsed (no division by zero)" $
            charsPerMin 0 100 `shouldBe` 0

        it "is 0 for a negative duration" $
            charsPerMin (-5) 100 `shouldBe` 0

    describe "readingActivityEntry" $ do
        let now   = LocalTime (fromGregorian 2026 2 14) (TimeOfDay 10 30 0)
            entry = readingActivityEntry now 90 180

        it "logs a Reading activity" $
            actExerciseType entry `shouldBe` Reading

        it "records the duration as time spent" $
            perfTimeSpent (actPerformance entry) `shouldBe` 90

        it "records the char count in the notes" $
            case actNotes entry of
                Just n  -> T.unpack n `shouldContain` "180"
                Nothing -> expectationFailure "expected notes with the char count"