module Output.Algorithm.SRSContract (srsContractSpec) where

import Test.Hspec
import Data.Time (LocalTime(..), addDays, fromGregorian, TimeOfDay(..))
import Control.Monad (forM_)

import Output.Algorithm.SRS
    ( Quality(..)
    , SRSResult(..)
    , SRSAlgorithm(..)
    )
import Output.Algorithm.SpacedRepetition (applySRSResult)
import Output.Domain.Types
    ( VocabularyId(..)
    , VocabularyState(..)
    , MasteryLevel(..)
    )

contractTime :: LocalTime
contractTime = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 0 0 0)

-- | Add whole days to a LocalTime (time-of-day preserved).
plusDays :: Integer -> LocalTime -> LocalTime
plusDays days lt = lt { localDay = addDays days (localDay lt) }

-- | Chain @n@ Good reviews, advancing time to each scheduled due date,
-- producing an "established" card state for any algorithm.
chainGood :: SRSAlgorithm algo => algo -> Int -> VocabularyState -> LocalTime -> VocabularyState
chainGood algo n st t
    | n <= 0    = st
    | otherwise =
        let r = calculateReview algo st Good t
        in chainGood algo (n - 1) (applySRSResult st Good t r) (srsNextReviewDate r)

-- | Algorithm-agnostic properties every 'SRSAlgorithm' implementation must
-- satisfy. Run against each instance (SM-2, FSRS, ...) from its own spec.
srsContractSpec :: SRSAlgorithm algo => algo -> Spec
srsContractSpec algo = describe "shared SRS contract" $ do
    let freshCard = initializeCard algo (VocabularyId 1) contractTime

    describe "initializeCard" $ do
        it "produces a card due now" $
            vstNextReviewDate freshCard `shouldBe` contractTime
        it "starts with zero interval and counts" $ do
            vstCurrentInterval freshCard `shouldBe` 0
            vstReviewCount freshCard `shouldBe` 0
            vstCorrectCount freshCard `shouldBe` 0
            vstIncorrectCount freshCard `shouldBe` 0
        it "starts with a mastery level" $
            vstMasteryLevel freshCard `shouldBe` New

    describe "first review" $ do
        it "schedules at least one day out for every rating" $
            forM_ [minBound .. maxBound :: Quality] $ \q ->
                srsNewInterval (calculateReview algo freshCard q contractTime)
                    `shouldSatisfy` (>= 1)
        it "sets the next review date to now plus the interval" $
            let r = calculateReview algo freshCard Good contractTime
            in srsNextReviewDate r `shouldBe` plusDays (srsNewInterval r) contractTime
        it "resets to 1 day on Again" $
            srsNewInterval (calculateReview algo freshCard Again contractTime)
                `shouldBe` 1
        it "is deterministic" $
            calculateReview algo freshCard Good contractTime
                `shouldBe` calculateReview algo freshCard Good contractTime

    describe "established card (after three Good reviews)" $ do
        let established = chainGood algo 3 freshCard contractTime
            now = vstNextReviewDate established
            intervalFor q = srsNewInterval (calculateReview algo established q now)
        it "orders intervals strictly: Again < Hard < Good < Easy" $
            let ivls = map intervalFor [Again, Hard, Good, Easy]
            in case ivls of
                 [a, h, g, e] -> (a < h && h < g && g < e) `shouldBe` True
                 _            -> expectationFailure "impossible"
        it "resets to 1 day on Again" $
            intervalFor Again `shouldBe` 1
        it "grows the interval on another Good review" $
            intervalFor Good `shouldSatisfy` (> vstCurrentInterval established)

    describe "mastery progression" $
        it "reports Mastered after three correct reviews" $
            vstMasteryLevel (chainGood algo 3 freshCard contractTime)
                `shouldBe` Mastered