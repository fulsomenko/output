{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the activity heatmap: day grouping, count/correct tallies,
-- month-boundary and leap-year handling, the empty state, and intensity.
module Output.Domain.HeatmapSpec (spec) where

import Test.Hspec
import Data.Time (Day, fromGregorian, LocalTime(..), TimeOfDay(..), addDays)
import Data.Maybe (listToMaybe)

import Output.Domain.Heatmap
import Output.Domain.Activity (ActivityEntry(..), Performance(..), Percentage(..))
import Output.Domain.Types (ExerciseType(Reading))

spec :: Spec
spec = do
    describe "heatmapGrid" $ do
        it "is 12 weeks of 7 daily cells" $ do
            let grid = heatmapGrid endDate []
            length grid `shouldBe` 12
            all (\week -> length week == 7) grid `shouldBe` True

        it "groups activities by calendar day" $ do
            let d = fromGregorian 2026 2 10
                acts = [ activityOn d True, activityOn d False
                       , activityOn (addDays 1 d) True ]
                grid = heatmapGrid (addDays 3 d) acts
            hcCount <$> findCell grid d `shouldBe` Just 2
            hcCorrect <$> findCell grid d `shouldBe` Just 1
            hcCount <$> findCell grid (addDays 1 d) `shouldBe` Just 1

        it "counts correct activities separately from the total" $ do
            let d = fromGregorian 2026 2 10
                acts = replicate 3 (activityOn d True) ++ [activityOn d False]
                grid = heatmapGrid d acts
            hcCount <$> findCell grid d `shouldBe` Just 4
            hcCorrect <$> findCell grid d `shouldBe` Just 3

        it "handles month boundaries" $ do
            let jan31 = fromGregorian 2026 1 31
                feb01 = fromGregorian 2026 2 1
                acts = [ activityOn jan31 True, activityOn feb01 True ]
                grid = heatmapGrid feb01 acts
            hcCount <$> findCell grid jan31 `shouldBe` Just 1
            hcCount <$> findCell grid feb01 `shouldBe` Just 1

        it "handles leap years (counts Feb 29)" $ do
            let leapDay = fromGregorian 2024 2 29
                acts = [ activityOn leapDay True ]
                grid = heatmapGrid (fromGregorian 2024 3 5) acts
            hcCount <$> findCell grid leapDay `shouldBe` Just 1

        it "empty state: every cell has zero count" $ do
            let grid = heatmapGrid endDate []
            all (\c -> hcCount c == 0 && hcCorrect c == 0) (concat grid)
                `shouldBe` True

    describe "heatmapIntensity" $ do
        it "is 0 for a day with no activity" $
            heatmapIntensity (HeatmapCell (fromGregorian 2026 1 1) 0 0) `shouldBe` 0

        it "scales with activity count" $ do
            heatmapIntensity (HeatmapCell (fromGregorian 2026 1 1) 1 1) `shouldBe` 1
            heatmapIntensity (HeatmapCell (fromGregorian 2026 1 1) 8 8) `shouldBe` 4

        it "dims when accuracy is low" $ do
            -- 4 activities, 1 correct (< half): dimmed from 3 to 2
            heatmapIntensity (HeatmapCell (fromGregorian 2026 1 1) 4 1) `shouldBe` 2
            -- 4 activities, all correct: 3
            heatmapIntensity (HeatmapCell (fromGregorian 2026 1 1) 4 4) `shouldBe` 3

  where
    endDate = fromGregorian 2026 2 10

    activityOn :: Day -> Bool -> ActivityEntry
    activityOn day success = ActivityEntry
        { actDate          = LocalTime day (TimeOfDay 12 0 0)
        , actExerciseType  = Reading
        , actVocabularyId  = Nothing
        , actPerformance   = Performance
            { perfAccuracy   = Percentage 80
            , perfTimeSpent  = 60
            , perfWpm        = Nothing
            }
        , actSuccess       = success
        , actNotes         = Nothing
        }

    findCell :: [[HeatmapCell]] -> Day -> Maybe HeatmapCell
    findCell grid day =
        listToMaybe [ c | week <- grid, c <- week, hcDate c == day ]