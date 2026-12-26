{-# LANGUAGE OverloadedStrings #-}

-- | Smoke spec for the typing-vocabulary seed data (OUT-68/69): every level in
-- the progression must have words to type, and the level-unlock gate behaves
-- (level 1 always open, higher levels locked until stats are earned). Reads the
-- real @data/typing-vocab/@ seed so a missing or emptied level is caught.
module Output.Domain.TypingVocabSpec (spec) where

import Test.Hspec
import qualified Data.Map as Map
import Data.Map (Map)

import Output.Domain.TypingWord (TypingWord (..), loadAllTypingWords)
import Output.Domain.TypingLevel (isLevelUnlocked)

-- | Every level the loader walks: level-1 sub-levels 11-19, then main 2-8.
allProgressionLevels :: [Int]
allProgressionLevels = [11 .. 19] ++ [2 .. 8]

spec :: Spec
spec = do
    describe "typing-vocab seed data" $ do
        it "loads at least one word for every level in the progression" $ do
            ws <- loadAllTypingWords "data"
            let byLevel = countByLevel ws
                emptyLevels = filter (\l -> Map.findWithDefault 0 l byLevel == 0) allProgressionLevels
            emptyLevels `shouldBe` []

        it "is a real seed, not a stub (>= 100 words overall)" $ do
            ws <- loadAllTypingWords "data"
            length ws `shouldSatisfy` (>= 100)

    describe "level unlock" $ do
        it "level 1 is always unlocked, even with no stats" $
            isLevelUnlocked 1 Nothing `shouldBe` True

        it "higher levels are locked without stats" $
            isLevelUnlocked 2 Nothing `shouldBe` False

  where
    countByLevel :: [TypingWord] -> Map Int Int
    countByLevel = foldr (\w m -> Map.insertWith (+) (twLevel w) 1 m) Map.empty