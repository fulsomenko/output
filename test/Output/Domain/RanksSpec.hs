{-# LANGUAGE OverloadedStrings #-}

-- | Specs for vocabulary ranks: threshold boundaries (exactly 50 is rank 1),
-- progress within a band, the max rank, rank names, and milestone crossing.
module Output.Domain.RanksSpec (spec) where

import Test.Hspec

import Output.Domain.Ranks

spec :: Spec
spec = do
    describe "rankFor" $ do
        it "is rank 0 below the first threshold" $ do
            rankFor 0 `shouldBe` 0
            rankFor 49 `shouldBe` 0

        it "reaches rank 1 at exactly 50 (boundary equality)" $ do
            rankFor 50 `shouldBe` 1
            rankFor 99 `shouldBe` 1

        it "reaches rank 2 at exactly 100" $
            rankFor 100 `shouldBe` 2

        it "reaches rank 5 at 1000 and stays there" $ do
            rankFor 1000 `shouldBe` 5
            rankFor 5000 `shouldBe` 5

    describe "rankProgress" $ do
        it "shows 0% just after reaching a rank" $
            rpPercent (rankProgress 100) `shouldBe` 0

        it "shows progress within the band" $ do
            -- rank 1 band [50, 100): at 75, halfway; 25 words to go
            rpPercent (rankProgress 75) `shouldBe` 50
            rpToNext (rankProgress 75) `shouldBe` Just 25

        it "is 100% with no next rank at the top" $ do
            let p = rankProgress 1000
            rpPercent p `shouldBe` 100
            rpToNext p `shouldBe` Nothing
            rpRank p `shouldBe` 5

        it "names the current rank" $
            rpName (rankProgress 60) `shouldBe` "Beginner"

    describe "milestoneFor" $ do
        it "is Nothing when no threshold is crossed" $
            milestoneFor 60 70 `shouldBe` Nothing

        it "reports the threshold crossed" $
            milestoneFor 49 50 `shouldBe` Just 50

        it "reports the highest threshold crossed in one jump" $
            milestoneFor 40 120 `shouldBe` Just 100

        it "is Nothing when staying below the first threshold" $
            milestoneFor 0 30 `shouldBe` Nothing