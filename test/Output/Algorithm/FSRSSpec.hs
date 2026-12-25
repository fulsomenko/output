module Output.Algorithm.FSRSSpec (spec) where

import Test.Hspec
import Data.Time (LocalTime(..), fromGregorian, TimeOfDay(..))
import Data.Aeson (Value(..), decode, eitherDecode, encode, toJSON)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM

import Output.Algorithm.FSRS
import Output.Algorithm.SRS (SRSAlgorithm(..), SRSResult(..), Quality(..))
import Output.Algorithm.SRSContract (srsContractSpec)
import Output.Algorithm.SpacedRepetition (applySRSResult)
import Output.Domain.Types
    ( VocabularyId(..)
    , VocabularyState(..)
    , newVocabularyState
    )

spec :: Spec
spec = do
    srsContractSpec defaultFSRS

    describe "qualityToRating" $ do
        it "maps Again to 1" $ qualityToRating Again `shouldBe` 1
        it "maps Hard to 2" $ qualityToRating Hard `shouldBe` 2
        it "maps Good to 3" $ qualityToRating Good `shouldBe` 3
        it "maps Easy to 4" $ qualityToRating Easy `shouldBe` 4

    describe "FSRS-4.5 reference vectors (py-fsrs v4.1.2)" $ do
        let p = defaultFSRSParams

        describe "initialStability" $ do
            it "matches w1-w4 for ratings 1-4" $
                zipWith nearTo
                    (map (initialStability p) [1 .. 4])
                    [0.402550, 1.183850, 3.173000, 15.691050]
                    `shouldBe` [True, True, True, True]

        describe "initialDifficulty" $ do
            it "matches the exponential formula for ratings 1-4" $
                zipWith nearTo
                    (map (initialDifficulty p) [1 .. 4])
                    [7.194900, 6.488305, 5.282434, 3.224502]
                    `shouldBe` [True, True, True, True]

        describe "retrievability" $ do
            it "is 1.0 at t=0" $
                retrievability 0 5 `shouldSatisfy` nearTo 1.0
            it "is the desired retention at t=S" $ do
                retrievability 5 5 `shouldSatisfy` nearTo 0.900000
                retrievability 30 30 `shouldSatisfy` nearTo 0.900000
            it "decays with elapsed days" $ do
                retrievability 10 5 `shouldSatisfy` nearTo 0.825029
                retrievability 1 10 `shouldSatisfy` nearTo 0.988474
                retrievability 90 30 `shouldSatisfy` nearTo 0.766131

        describe "nextInterval" $ do
            it "matches round(stability) at 90% retention" $
                map (nextInterval p) [0.5, 1, 3.173, 10, 30, 100]
                    `shouldBe` [1, 1, 3, 10, 30, 100]

        describe "shortTermStability" $ do
            it "matches the same-day re-review formula" $
                zipWith nearTo
                    (map (shortTermStability p 5) [1 .. 4])
                    [2.505143, 4.199207, 7.038856, 11.798774]
                    `shouldBe` [True, True, True, True]

        describe "nextDifficulty" $ do
            it "matches the damped mean-reversion formula" $
                zipWith nearTo
                    [ nextDifficulty p d r | (d, r) <- [(5,1), (5,2), (5,3), (5,4), (1,4), (10,1)] ]
                    [6.607035, 5.799434, 4.991833, 4.184232, 1.000000, 9.968833]
                    `shouldBe` replicate 6 True
            it "clamps the lower bound when the raw value goes negative" $
                -- raw D'(1, Again) is negative; the clamp pulls it back to 1
                nextDifficulty p 1 4 `shouldSatisfy` nearTo 1.0
            it "moves difficulty up on Again and down on Easy" $ do
                nextDifficulty p 5 1 `shouldSatisfy` (> nextDifficulty p 5 3)
                nextDifficulty p 5 4 `shouldSatisfy` (< nextDifficulty p 5 3)

        describe "nextForgettingStability" $ do
            it "matches the reference values" $
                zipWith nearTo
                    [ nextForgettingStability p d s (retrievability t s)
                    | (d, s, t) <- [(5,10,10), (5,10,30), (7,30,45), (3,20,5)] ]
                    [2.107696, 2.856085, 3.794285, 2.679823]
                    `shouldBe` replicate 4 True

        describe "nextRecallStability" $ do
            it "matches the reference values" $
                zipWith nearTo
                    [ nextRecallStability p d s (retrievability t s) r
                    | (d, s, t, r) <- [ (5,10,10,2), (5,10,10,3), (5,10,10,4)
                                      , (7,30,45,3), (7,30,45,4) ] ]
                    [15.313912, 32.954264, 78.628658, 87.535795, 202.020520]
                    `shouldBe` replicate 5 True

    describe "review scheduling (day granularity)" $ do
        let t0 = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 12 0 0)
            fresh = initializeCard defaultFSRS (VocabularyId 1) t0

        it "first Good review schedules 3 days out with S0/D0" $ do
            let r = calculateReview defaultFSRS fresh Good t0
            srsNewInterval r `shouldBe` 3
            srsNewStability r `shouldSatisfy` maybe False (nearTo 3.173)
            srsNewDifficulty r `shouldSatisfy` maybe False (nearTo 5.282434)
            srsNextReviewDate r `shouldBe` LocalTime (fromGregorian 2026 1 4) (TimeOfDay 12 0 0)

        it "first Again review schedules 1 day out" $
            srsNewInterval (calculateReview defaultFSRS fresh Again t0) `shouldBe` 1

        it "chains three Good reviews to intervals 3, 11, 35" $
            chainIntervals defaultFSRS fresh t0 3 `shouldBe` [3, 11, 35]

        it "Again on an established card resets to 1 day" $ do
            let established = chainState defaultFSRS fresh t0 3
                now = vstNextReviewDate established
            srsNewInterval (calculateReview defaultFSRS established Again now) `shouldBe` 1

    describe "VocabularyState JSON compatibility" $ do
        let t0 = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 0 0 0)
            -- An old state file: same encoding minus the FSRS keys.
            oldStateJson =
                let Object kv = toJSON (newVocabularyState (VocabularyId 1) t0)
                    dropped = KM.filterWithKey
                        (\k _ -> K.toString k `notElem` ["vstStability", "vstDifficulty"]) kv
                in encode (Object dropped)

        it "decodes old state files without FSRS keys" $
            case eitherDecode oldStateJson :: Either String VocabularyState of
                Left e        -> expectationFailure e
                Right st -> do
                    vstStability st `shouldBe` Nothing
                    vstDifficulty st `shouldBe` Nothing

        it "round-trips states with FSRS fields" $ do
            let reviewed = applySRSResult (newVocabularyState (VocabularyId 7) t0)
                         Good t0
                         (calculateReview defaultFSRS (newVocabularyState (VocabularyId 7) t0) Good t0)
            vstStability reviewed `shouldSatisfy` (/= Nothing)
            decode (encode reviewed) `shouldBe` Just reviewed

-- | Chain reviews, advancing time to each scheduled due date; collect intervals.
chainIntervals :: SRSAlgorithm algo => algo -> VocabularyState -> LocalTime -> Int -> [Integer]
chainIntervals _ _ _ 0 = []
chainIntervals algo st t n =
    let r = calculateReview algo st Good t
    in srsNewInterval r : chainIntervals algo (applySRSResult st Good t r) (srsNextReviewDate r) (n - 1)

-- | Chain Good reviews to an established state.
chainState :: SRSAlgorithm algo => algo -> VocabularyState -> LocalTime -> Int -> VocabularyState
chainState algo st t0 n = go n st t0
  where
    go 0 s _ = s
    go k s t =
        let r = calculateReview algo s Good t
        in go (k - 1) (applySRSResult s Good t r) (srsNextReviewDate r)

nearTo :: Double -> Double -> Bool
nearTo a b = abs (a - b) < 1e-5