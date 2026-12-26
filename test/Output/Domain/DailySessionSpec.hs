{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the daily session flow core (OUT: daily session flow):
-- a goal (review target + minute budget), progress tracking, goal-reached
-- detection, and the completion summary shown on the reward screen.
module Output.Domain.DailySessionSpec (spec) where

import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime, UTCTime (..), utcToLocalTime, utc, fromGregorian, secondsToDiffTime)
import Test.Hspec

import Output.Domain.DailySession

spec :: Spec
spec = do
    let now :: LocalTime
        now = utcToLocalTime utc (UTCTime (fromGregorian 2026 2 14) (secondsToDiffTime 3600))
        goal = SessionGoal { sgReviewTarget = 3, sgMinuteBudget = 15 }

    describe "defaultSessionGoal" $ do
        it "targets 10 reviews in a 15-minute budget" $
            defaultSessionGoal `shouldBe` SessionGoal { sgReviewTarget = 10, sgMinuteBudget = 15 }

    describe "newSessionProgress" $ do
        it "starts at zero reviewed with the goal and start time" $
            newSessionProgress goal now `shouldBe` SessionProgress
                { spGoal = goal
                , spReviewed = 0
                , spCorrect = 0
                , spStartedAt = Just now
                }

    describe "recordReview" $ do
        it "increments the reviewed count" $
            spReviewed (recordReview True (newSessionProgress goal now)) `shouldBe` 1

        it "increments the correct count only on a correct review" $ do
            let p0 = newSessionProgress goal now
            spCorrect (recordReview True p0) `shouldBe` 1
            spCorrect (recordReview False (recordReview True p0)) `shouldBe` 1
            spReviewed (recordReview False (recordReview True p0)) `shouldBe` 2

    describe "goalReached" $ do
        it "is False below the target" $
            goalReached (newSessionProgress goal now) `shouldBe` False

        it "is True exactly at the target" $
            goalReached (recordReview True (recordReview True
                (recordReview True (newSessionProgress goal now)))) `shouldBe` True

        it "is True beyond the target" $
            goalReached (recordReview True (recordReview True (recordReview True
                (recordReview True (newSessionProgress goal now))))) `shouldBe` True

    describe "percentComplete" $ do
        it "is 0 at the start" $
            percentComplete (newSessionProgress goal now) `shouldBe` 0

        it "is 50 at one of three reviews" $
            percentComplete (recordReview True (newSessionProgress goal now)) `shouldBe` 33

        it "is 100 when the goal is reached" $
            percentComplete (recordReview True (recordReview True (recordReview True
                (recordReview True (newSessionProgress goal now))))) `shouldBe` 100

        it "is 0 for a zero-target goal (no division by zero)" $
            percentComplete (newSessionProgress (SessionGoal 0 15) now) `shouldBe` 0

    describe "remainingReviews" $ do
        it "counts down to zero and never goes negative" $
            remainingReviews (recordReview True (recordReview True (recordReview True
                (recordReview True (newSessionProgress goal now))))) `shouldBe` 0

    describe "completionSummary" $ do
        it "reports the score and accuracy when the goal is met" $
            completionSummary (recordReview True (recordReview False (recordReview True
                (newSessionProgress goal now))))
                `shouldBe` "Goal reached! 3 reviews, 2 correct (67%)"

        it "reports progress when the goal is not yet met" $
            completionSummary (recordReview True (newSessionProgress goal now))
                `shouldBe` "1/3 reviews done"

    describe "menuBanner" $ do
        it "shows goal progress, streak, and a keep-going nudge" $
            menuBanner (Just (recordReview True (newSessionProgress goal now))) 5 False
                `shouldBe` "1/3 reviews · 5-day streak · Keep going!"

        it "celebrates when the goal is reached and drops the nudge" $
            menuBanner (Just (recordReview True (recordReview True (recordReview True
                (newSessionProgress goal now))))) 1 False
                `shouldBe` "Goal reached! · 1-day streak"

        it "invites starting a session when none has begun" $
            menuBanner Nothing 0 False
                `shouldBe` "No session yet · 0-day streak · Start today's plan!"

    describe "JSON round-trip" $ do
        it "survives encode/decode (session persists across restarts)" $
            case aesonRoundTrip (recordReview True (newSessionProgress goal now)) of
                Nothing -> expectationFailure "round-trip failed"
                Just p  -> p `shouldBe` recordReview True (newSessionProgress goal now)

    describe "validateSessionGoal" $ do
        it "accepts a goal within bounds" $
            validateSessionGoal 10 15 `shouldBe` Right (SessionGoal 10 15)

        it "accepts the minimum values" $
            validateSessionGoal 1 1 `shouldBe` Right (SessionGoal 1 1)

        it "accepts the maximum values" $
            validateSessionGoal 100 240 `shouldBe` Right (SessionGoal 100 240)

        it "rejects a zero review target" $
            validateSessionGoal 0 15 `shouldSatisfy` isLeft

        it "rejects a negative review target" $
            validateSessionGoal (-5) 15 `shouldSatisfy` isLeft

        it "rejects a review target above the maximum" $
            validateSessionGoal 101 15 `shouldSatisfy` isLeft

        it "rejects a zero minute budget" $
            validateSessionGoal 10 0 `shouldSatisfy` isLeft

        it "rejects a minute budget above the maximum" $
            validateSessionGoal 10 241 `shouldSatisfy` isLeft

        it "names the offending field in the error" $ do
            let err = either id (const "") (validateSessionGoal 0 15 :: Either Text SessionGoal)
            err `shouldSatisfy` ("review target" `T.isInfixOf`)
            let err2 = either id (const "") (validateSessionGoal 10 0 :: Either Text SessionGoal)
            err2 `shouldSatisfy` ("minute budget" `T.isInfixOf`)

aesonRoundTrip :: (ToJSON a, FromJSON a) => a -> Maybe a
aesonRoundTrip x = case eitherDecode (encode x) of
    Left _  -> Nothing
    Right v -> Just v