{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Vocabulary rank milestones: ranks are earned at 50/100/250/500/1000 words
-- (counted by mastery level). Pure computation — the TUI counts the mastered
-- words and renders the rank + progress bar; this only computes it. Boundary
-- equality matters: exactly 50 words is rank 1, 49 is rank 0.
module Output.Domain.Ranks
    ( rankThresholds
    , rankNames
    , rankFor
    , rankNameFor
    , RankProgress(..)
    , rankProgress
    , milestoneFor
    , JourneyNext(..)
    , journeyNext
    ) where

import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import GHC.Generics (Generic)

-- | Word-count thresholds that earn a rank.
rankThresholds :: [Int]
rankThresholds = [50, 100, 250, 500, 1000]

-- | Display name for each rank (index = rank; rank 0 is below the first
-- threshold).
rankNames :: [Text]
rankNames = ["Novice", "Beginner", "Elementary", "Intermediate", "Advanced", "Master"]

-- | Current rank from a word count. Rank 0 below the first threshold; rank N
-- when the count reaches the Nth threshold. Boundary equality: exactly 50
-- words is rank 1, 49 is rank 0.
rankFor :: Int -> Int
rankFor count = length (takeWhile (<= count) rankThresholds)

-- | Display name for a rank index (total: out-of-range indices clamp to the
-- last name). @rankNameFor (rankFor n)@ is the rank earned at @n@ words.
rankNameFor :: Int -> Text
rankNameFor r = case drop r rankNames of
    (n:_) -> n
    []    -> "Master"

-- | Rank plus progress toward the next one, for the progress bar.
data RankProgress = RankProgress
    { rpRank    :: Int           -- ^ 0..5
    , rpName    :: Text          -- ^ rank display name
    , rpToNext  :: Maybe Int     -- ^ words until the next rank (Nothing at max)
    , rpPercent :: Int           -- ^ 0-100 within the current band
    } deriving (Show, Eq, Generic)

-- | Progress within the current rank band toward the next threshold.
rankProgress :: Int -> RankProgress
rankProgress count =
    let passed    = takeWhile (<= count) rankThresholds
        rank      = length passed
        bandStart = foldr max 0 passed
        nextTh    = case drop rank rankThresholds of
            (t:_) -> Just t
            []    -> Nothing
        toNext    = fmap (subtract count) nextTh
        percent   = case nextTh of
            Nothing   -> 100
            Just next -> (count - bandStart) * 100 `div` (next - bandStart)
    in RankProgress rank (rankNameFor rank) toNext percent

-- | If the mastered-word count crossed a rank threshold between @before@ and
-- @after@, return the highest threshold crossed (for a congratulation).
-- Nothing when no threshold was crossed.
milestoneFor :: Int -> Int -> Maybe Int
milestoneFor before after =
    listToMaybe [ t | t <- reverse rankThresholds, before < t, t <= after ]

-- | A suggested next step for the journey dashboard.
data JourneyNext
    = NextVocabRank Text Int   -- ^ next rank name + words still to go
    | NextTypingLevel Int      -- ^ lowest incomplete main typing level (1-8)
    | JourneyComplete          -- ^ top rank reached and every typing level done
    deriving (Show, Eq, Generic)

-- | Suggest the next milestone: the nearest unearned vocabulary rank while any
-- remain; otherwise the lowest incomplete main typing level; otherwise complete.
journeyNext :: RankProgress -> Set Int -> JourneyNext
journeyNext rp completed =
    case rpToNext rp of
        Just n  -> NextVocabRank (rankNameFor (rpRank rp + 1)) n
        Nothing -> case filter (\l -> not (Set.member l completed)) [1 .. 8] of
            (l:_) -> NextTypingLevel l
            []    -> JourneyComplete