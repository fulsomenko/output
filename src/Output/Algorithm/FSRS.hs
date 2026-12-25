{-# LANGUAGE DeriveGeneric #-}

-- | FSRS-4.5 spaced repetition algorithm.
--
-- Mirrors the reference implementation (py-fsrs v4.1.2): a decay-based
-- retrievability model with 19 parameters, short-term (same-day) stability
-- handling, and forgetting/recall stability updates. Adapted to the app's
-- day granularity: minute-level learning steps collapse to whole days.
--
-- The pure formulas are exported individually so they can be validated
-- against reference vectors (see test/Output/Algorithm/FSRSSpec.hs).
module Output.Algorithm.FSRS
    ( -- * Algorithm configuration
      FSRSParams(..)
    , defaultFSRSParams
    , FSRS(..)
    , defaultFSRS
      -- * Core formulas (pure; validated against py-fsrs v4.1.2)
    , fsrsDecay
    , fsrsFactor
    , initialStability
    , initialDifficulty
    , retrievability
    , shortTermStability
    , nextDifficulty
    , nextForgettingStability
    , nextRecallStability
    , nextInterval
      -- * Helpers
    , qualityToRating
    ) where

import Data.Time (LocalTime(..), addDays, diffLocalTime)
import GHC.Generics (Generic)

import Output.Domain.Types
    ( VocabularyState(..)
    , newVocabularyState
    )
import Output.Algorithm.SRS
    ( SRSAlgorithm(..)
    , SRSResult(..)
    , Quality(..)
    )
import Output.Algorithm.SpacedRepetition (calculateMasteryLevel)

-- | Tunable FSRS parameters (FSRS-4.5 default weights).
data FSRSParams = FSRSParams
    { fsrsWeights          :: [Double]  -- ^ 19 weights w1..w19 (FSRS-4.5)
    , fsrsDesiredRetention :: Double    -- ^ target recall probability (default 0.9)
    , fsrsMaxInterval      :: Integer   -- ^ interval cap in days
    } deriving (Show, Eq)

-- | FSRS algorithm configuration.
data FSRS = FSRS
    { fsrsParams :: FSRSParams
    } deriving (Show, Eq, Generic)

-- | Reference weights from py-fsrs v4.1.2 (FSRS-4.5 default model).
defaultFSRSParams :: FSRSParams
defaultFSRSParams = FSRSParams
    { fsrsWeights =
        [ 0.40255, 1.18385, 3.173, 15.69105   -- w1-w4: initial stability
        , 7.1949, 0.5345                      -- w5-w6: initial difficulty
        , 1.4604, 0.0046                      -- w7-w8: difficulty update
        , 1.54575, 0.1192, 1.01925            -- w9-w11: recall stability
        , 1.9395, 0.11, 0.29605, 2.2698       -- w12-w15: forgetting stability
        , 0.2315, 2.9898                      -- w16-w17: hard penalty / easy bonus
        , 0.51655, 0.6621                     -- w18-w19: short-term stability
        ]
    , fsrsDesiredRetention = 0.9
    , fsrsMaxInterval = 36500
    }

-- | Default FSRS configuration (FSRS-4.5, desired retention 0.9).
defaultFSRS :: FSRS
defaultFSRS = FSRS defaultFSRSParams

-- | Decay exponent of the retrievability model.
fsrsDecay :: Double
fsrsDecay = -0.5

-- | Factor derived from the decay exponent and desired retention:
-- @0.9 ** (1 / DECAY) - 1@ (= 19/81 for the defaults).
fsrsFactor :: Double
fsrsFactor = 0.9 ** (1 / fsrsDecay) - 1

-- | Map the app's four-quality scale onto FSRS ratings 1-4.
qualityToRating :: Quality -> Int
qualityToRating Again = 1
qualityToRating Hard  = 2
qualityToRating Good  = 3
qualityToRating Easy  = 4

clampDifficulty :: Double -> Double
clampDifficulty d = max 1.0 (min 10.0 d)

-- | Initial stability (days) for a first review with the given rating.
initialStability :: FSRSParams -> Int -> Double
initialStability params rating =
    max (weightAt params (rating - 1)) 0.1

-- | Initial difficulty for a first review with the given rating.
initialDifficulty :: FSRSParams -> Int -> Double
initialDifficulty params rating =
    clampDifficulty (w5 - exp (w6 * fromIntegral (rating - 1)) + 1)
  where
    w5 = weightAt params 4
    w6 = weightAt params 5

-- | Probability of recall after @elapsedDays@ days given stability @s@:
-- @(1 + FACTOR * t / S) ^ DECAY@.
retrievability :: Double -> Double -> Double
retrievability elapsedDays s =
    (1 + fsrsFactor * elapsedDays / s) ** fsrsDecay

-- | Stability after a same-day re-review (short-term path):
-- @S * exp(w18 * (rating - 3 + w19))@.
shortTermStability :: FSRSParams -> Double -> Int -> Double
shortTermStability params s rating =
    s * exp (w18 * (fromIntegral (rating - 3) + w19))
  where
    w18 = weightAt params 17
    w19 = weightAt params 18

-- | Difficulty update after a review: linear step towards the rating,
-- then mean reversion towards the initial Easy difficulty.
nextDifficulty :: FSRSParams -> Double -> Int -> Double
nextDifficulty params d rating =
    clampDifficulty (w8 * a1 + (1 - w8) * a2)
  where
    w7  = weightAt params 6
    w8  = weightAt params 7
    a1  = initialDifficulty params 4
    dd  = -(w7 * fromIntegral (rating - 3))
    damp = (10 - d) * dd / 9
    a2  = d + damp

-- | Stability after a failed recall (Again): the forgetting-stability
-- formula, capped below by the short-term floor.
nextForgettingStability :: FSRSParams -> Double -> Double -> Double -> Double
nextForgettingStability params d s r =
    min longTerm shortTerm
  where
    w12 = weightAt params 11
    w13 = weightAt params 12
    w14 = weightAt params 13
    w15 = weightAt params 14
    w18 = weightAt params 17
    w19 = weightAt params 18
    longTerm =
        w12 * d ** (-w13) * ((s + 1) ** w14 - 1) * exp ((1 - r) * w15)
    shortTerm = s / exp (w18 * w19)

-- | Stability after a successful recall: the recall-stability formula with
-- hard-penalty / easy-bonus modifiers.
nextRecallStability :: FSRSParams -> Double -> Double -> Double -> Int -> Double
nextRecallStability params d s r rating =
    s * (1 + exp w9 * (11 - d) * s ** (-w10) * (exp ((1 - r) * w11) - 1)
            * hardPenalty * easyBonus)
  where
    w9  = weightAt params 8
    w10 = weightAt params 9
    w11 = weightAt params 10
    w16 = weightAt params 15
    w17 = weightAt params 16
    hardPenalty = if rating == 2 then w16 else 1
    easyBonus   = if rating == 4 then w17 else 1

-- | Next review interval in days for a given stability, at the configured
-- desired retention: @(S / FACTOR) * (retention ** (1 / DECAY) - 1)@,
-- clamped to [1, maxInterval].
nextInterval :: FSRSParams -> Double -> Integer
nextInterval params s =
    max 1 (min raw (fsrsMaxInterval params))
  where
    raw = round ((s / fsrsFactor) * ((fsrsDesiredRetention params ** (1 / fsrsDecay)) - 1))

-- | Safe weight accessor; out-of-range indices yield 0 (never hit for the
-- fixed 19-weight vector with valid ratings 1-4).
weightAt :: FSRSParams -> Int -> Double
weightAt params i = case drop i (fsrsWeights params) of
    (w:_) -> w
    []    -> 0

-- | Whole days between two local times (truncated, like Python timedelta.days).
elapsedDays :: LocalTime -> LocalTime -> Int
elapsedDays earlier later =
    truncate (realToFrac (diffLocalTime later earlier) / 86400 :: Double)

addDaysToLocal :: Integer -> LocalTime -> LocalTime
addDaysToLocal days lt = lt { localDay = addDays days (localDay lt) }

-- | FSRS implementation of SRSAlgorithm.
--
-- State carried on 'VocabularyState': stability and difficulty (via the
-- FSRS-specific fields). Ease factor is unused and carried over unchanged.
--
-- Day-granularity adaptations of the reference implementation:
--
-- * Learning/relearning steps (minutes) collapse to whole days: a first
--   review always schedules at least 1 day out; Again always schedules 1 day.
-- * Same-day re-reviews (elapsed &lt; 1 day) use the short-term stability path.
instance SRSAlgorithm FSRS where
    initializeCard _algo vid now = newVocabularyState vid now

    calculateReview algo state quality now =
        let params = fsrsParams algo
            rating = qualityToRating quality
            reviewCount  = vstReviewCount state + 1
            correctCount = if quality >= Hard
                           then vstCorrectCount state + 1
                           else vstCorrectCount state
            correctRate = fromIntegral correctCount / fromIntegral reviewCount
            mastery = calculateMasteryLevel reviewCount correctRate

            (stability', difficulty', interval) =
                case (vstStability state, vstDifficulty state) of
                    (Just s, Just d) ->
                        let days   = elapsedDays (fromMaybeLastReview state now) now
                            r      = retrievability (fromIntegral days) s
                            s'     | days < 1    = shortTermStability params s rating
                                   | quality == Again = nextForgettingStability params d s r
                                   | otherwise   = nextRecallStability params d s r rating
                            d'     = nextDifficulty params d rating
                            iv     | quality == Again = 1
                                   | otherwise   = nextInterval params s'
                        in (s', d', iv)
                    _ ->
                        let s0 = initialStability params rating
                            d0 = initialDifficulty params rating
                        in (s0, d0, nextInterval params s0)
        in SRSResult
            { srsNextReviewDate  = addDaysToLocal interval now
            , srsNewInterval     = interval
            , srsNewEaseFactor   = vstEaseFactor state  -- FSRS does not use EF
            , srsNewMasteryLevel = mastery
            , srsNewStability    = Just stability'
            , srsNewDifficulty   = Just difficulty'
            }

fromMaybeLastReview :: VocabularyState -> LocalTime -> LocalTime
fromMaybeLastReview state fallback =
    maybe fallback id (vstLastReviewDate state)