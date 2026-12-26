{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | Daily session flow core: a goal (review target + minute budget),
-- progress tracking, goal-reached detection, and the completion summary
-- shown on the reward screen. Pure — no IO.
module Output.Domain.DailySession
    ( SessionGoal (..)
    , defaultSessionGoal
    , validateSessionGoal
    , SessionProgress (..)
    , newSessionProgress
    , recordReview
    , goalReached
    , percentComplete
    , remainingReviews
    , completionSummary
    , menuBanner
    ) where

import Data.Aeson
import GHC.Generics (Generic)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime)

-- | What a daily session aims for: a number of reviews and a soft
-- minute budget shown to the learner.
data SessionGoal = SessionGoal
    { sgReviewTarget :: Int   -- ^ reviews to complete (e.g. 10)
    , sgMinuteBudget :: Int   -- ^ soft time budget in minutes (display only)
    } deriving (Show, Eq, Generic)

instance FromJSON SessionGoal
instance ToJSON SessionGoal

-- | The default daily goal: 10 reviews in about 15 minutes.
defaultSessionGoal :: SessionGoal
defaultSessionGoal = SessionGoal
    { sgReviewTarget = 10
    , sgMinuteBudget = 15
    }

-- | Sane bounds for a learner-set goal, used to validate settings input.
minReviewTarget, maxReviewTarget :: Int
minReviewTarget = 1
maxReviewTarget = 100

minMinuteBudget, maxMinuteBudget :: Int
minMinuteBudget = 1
maxMinuteBudget = 240

-- | Validate a learner-set goal (review target + minute budget) before it is
-- persisted. Returns the goal when both values are within bounds, or a
-- human-readable error naming the offending field. Pure — no IO.
validateSessionGoal :: Int -> Int -> Either Text SessionGoal
validateSessionGoal target minutes
    | target < minReviewTarget  = Left "review target must be at least 1"
    | target > maxReviewTarget  = Left "review target must be at most 100"
    | minutes < minMinuteBudget = Left "minute budget must be at least 1"
    | minutes > maxMinuteBudget = Left "minute budget must be at most 240"
    | otherwise                 = Right (SessionGoal target minutes)

-- | Progress towards a goal within one session. Persists across restarts
-- (Aeson instances), so an in-progress session is resumable.
data SessionProgress = SessionProgress
    { spGoal      :: SessionGoal
    , spReviewed  :: Int
    , spCorrect   :: Int
    , spStartedAt :: Maybe LocalTime
    } deriving (Show, Eq, Generic)

instance FromJSON SessionProgress
instance ToJSON SessionProgress

-- | Start a session with the given goal.
newSessionProgress :: SessionGoal -> LocalTime -> SessionProgress
newSessionProgress goal now = SessionProgress
    { spGoal      = goal
    , spReviewed  = 0
    , spCorrect   = 0
    , spStartedAt = Just now
    }

-- | Record one reviewed card; 'True' counts as correct.
recordReview :: Bool -> SessionProgress -> SessionProgress
recordReview correct p = p
    { spReviewed = spReviewed p + 1
    , spCorrect  = spCorrect p + (if correct then 1 else 0)
    }

-- | Whether the review target has been met.
goalReached :: SessionProgress -> Bool
goalReached p = spReviewed p >= sgReviewTarget (spGoal p)

-- | Completion percentage 0-100 (clamped; zero-target goal yields 0).
percentComplete :: SessionProgress -> Int
percentComplete p
    | target <= 0 = 0
    | otherwise   = min 100 (round (100 * fromIntegral (spReviewed p) / fromIntegral target))
  where
    target = sgReviewTarget (spGoal p)

-- | Reviews left to reach the goal (never negative).
remainingReviews :: SessionProgress -> Int
remainingReviews p = max 0 (sgReviewTarget (spGoal p) - spReviewed p)

-- | The completion screen's headline: a celebration when the goal is met,
-- otherwise the current progress.
completionSummary :: SessionProgress -> Text
completionSummary p
    | goalReached p =
        "Goal reached! " <> T.pack (show (spReviewed p)) <> " reviews, "
            <> T.pack (show (spCorrect p)) <> " correct ("
            <> T.pack (show accuracy) <> "%)"
    | otherwise =
        T.pack (show (spReviewed p)) <> "/"
            <> T.pack (show (sgReviewTarget (spGoal p))) <> " reviews done"
  where
    accuracy
        | spReviewed p <= 0 = 0
        | otherwise         = round (100 * fromIntegral (spCorrect p) / fromIntegral (spReviewed p) :: Double)

-- | Main-menu banner: today's goal progress, the current streak, and a short
-- nudge to keep going. Pure so the wording is testable; the TUI just renders
-- the returned line.
menuBanner :: Maybe SessionProgress -> Int -> Bool -> Text
menuBanner msp streak grace = T.strip $ T.intercalate " \183 " $
    [goalFrag, streakFrag] ++ nudgeFrag
  where
    streakFrag = T.pack (show streak) <> "-day streak" <> (if grace then " (grace)" else "")
    goalFrag = case msp of
        Nothing                    -> "No session yet"
        Just sp | goalReached sp   -> "Goal reached!"
                | otherwise        -> T.pack (show (spReviewed sp)) <> "/"
                                        <> T.pack (show (sgReviewTarget (spGoal sp))) <> " reviews"
    nudgeFrag = case msp of
        Nothing                    -> ["Start today's plan!"]
        Just sp | goalReached sp   -> []
                | otherwise        -> ["Keep going!"]