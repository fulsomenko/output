{-# LANGUAGE OverloadedStrings #-}
module Output.Algorithm.SessionPlanSpec (spec) where

import Test.Hspec
import Data.Time (fromGregorian, TimeOfDay(..), LocalTime(..), addDays)
import Data.List (nub)

import Output.Algorithm.SessionPlan
import Output.Domain.Types
    ( VocabularyId(..)
    , VocabularyState(..)
    , MasteryLevel(..)
    , ExerciseType(..)
    )

spec :: Spec
spec = describe "planSession" $ do
    it "returns an empty plan when there are no due cards and no new candidates" $
      planSession cfg [] [] `shouldBe` SessionPlan []

    it "excludes cards that are not due today" $ do
      let due = [state 1 dueDay Mastered]
          notDue = [state 2 (shiftDay 5) Mastered]
      spItems (planSession cfg (due ++ notDue) [])
        `shouldBe` [PlannedItem (VocabularyId 1) DueReview Reading]

    it "orders due cards by due date, then by mastery level" $ do
      let dueToday = state 1 dueDay Learning
          overdue = state 2 (shiftDay (-1)) Learning
          lowerMastery = state 3 dueDay New
          plan = planSession cfg [dueToday, overdue, lowerMastery] []
      map piVocabId (spItems plan)
        `shouldBe` [VocabularyId 2, VocabularyId 3, VocabularyId 1]

    it "caps new cards at 5" $ do
      let candidates = map (VocabularyId . (10 +)) [1 .. 8] :: [VocabularyId]
          plan = planSession cfg [] candidates
      length (spNewItems plan) `shouldBe` 5
      map piVocabId (spNewItems plan)
        `shouldBe` map (VocabularyId . (10 +)) [1 .. 5]

    it "respects the overall session cap across due and new cards" $ do
      let due = map (\n -> state n dueDay Learning) [1 .. 6]
          candidates = map (VocabularyId . (10 +)) [1 .. 5] :: [VocabularyId]
          plan = planSession cfg{ scSessionCap = 8 } due candidates
      length (spItems plan) `shouldBe` 8
      length (spNewItems plan) `shouldBe` 2

    it "prioritises due cards over new cards when the session cap binds" $ do
      let due = [state 1 dueDay Learning]
          candidates = [VocabularyId 2, VocabularyId 3]
          plan = planSession cfg{ scSessionCap = 2 } due candidates
      map piSource (spItems plan) `shouldBe` [DueReview, NewCard]

    it "distributes exercise types round-robin across reading, writing and typing" $ do
      let due = map (\n -> state n dueDay Learning) [1 .. 9]
          plan = planSession cfg{ scSessionCap = 9 } due []
      map piExerciseType (spItems plan)
        `shouldBe` concat (replicate 3 [Reading, Writing, Typing])

    it "does not re-offer a new card that is already due" $ do
      let due = [state 7 dueDay Learning]
          plan = planSession cfg due [VocabularyId 7, VocabularyId 8]
      map piVocabId (spItems plan) `shouldBe` [VocabularyId 7, VocabularyId 8]
      map piSource (spItems plan) `shouldBe` [DueReview, NewCard]

    it "assigns every planned item at most once (no duplicate vocab ids)" $ do
      let due = map (\n -> state n dueDay Learning) [1 .. 4]
          candidates = map (VocabularyId . (10 +)) [1 .. 4] :: [VocabularyId]
          plan = planSession cfg due candidates
      let ids = map piVocabId (spItems plan)
      nub ids `shouldMatchList` ids

 where
  cfg = SessionConfig
      { scToday = dueDay
      , scSessionCap = 10
      , scNewCardCap = 5
      }

  dueDay = LocalTime (fromGregorian 2026 2 10) (TimeOfDay 0 0 0)

  shiftDay n = dueDay { localDay = addDays n (localDay dueDay) }

  state n day mastery = VocabularyState
      { vstVocabId = VocabularyId n
      , vstMasteryLevel = mastery
      , vstLastReviewDate = Just day
      , vstNextReviewDate = day
      , vstReviewCount = 1
      , vstCorrectCount = 1
      , vstIncorrectCount = 0
      , vstEaseFactor = 2.5
      , vstCurrentInterval = 1
      }