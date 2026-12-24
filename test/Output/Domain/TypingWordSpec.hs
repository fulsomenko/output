{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the seeded typing vocabulary in data/typing-vocab/.
-- The loader must find and parse the seeded files for levels 1-3
-- (sub-levels 11-19, main levels 2 and 3).
module Output.Domain.TypingWordSpec (spec) where

import Test.Hspec

import Output.Domain.TypingWord
    ( loadTypingWords
    , loadAllTypingWords
    , TypingWord(..)
    )

spec :: Spec
spec = do
    describe "seeded typing vocab (data/typing-vocab)" $ do
        it "level 11 (finger drills) loads repeated-jamo drills" $ do
            ws <- loadTypingWords "data" 11
            length ws `shouldSatisfy` (>= 8)
            mapM_ (\w -> twJamo w `shouldSatisfy` (not . null)) ws

        it "level 12 (CV syllables) loads single CV syllables" $ do
            ws <- loadTypingWords "data" 12
            length ws `shouldSatisfy` (>= 8)
            mapM_ (\w -> twJamo w `shouldSatisfy` (not . null)) ws

        it "level 13 (CV pairs) loads two-syllable words" $ do
            ws <- loadTypingWords "data" 13
            length ws `shouldSatisfy` (>= 5)

        it "level 14 (CVC ㄴ) loads" $ do
            ws <- loadTypingWords "data" 14
            length ws `shouldSatisfy` (>= 3)

        it "level 15 (CVC ㅁ) loads" $ do
            ws <- loadTypingWords "data" 15
            length ws `shouldSatisfy` (>= 3)

        it "level 16 (CVC ㅇ) loads" $ do
            ws <- loadTypingWords "data" 16
            length ws `shouldSatisfy` (>= 3)

        it "level 17 (CVC ㄹ) loads" $ do
            ws <- loadTypingWords "data" 17
            length ws `shouldSatisfy` (>= 3)

        it "level 18 (CVC mixed) loads" $ do
            ws <- loadTypingWords "data" 18
            length ws `shouldSatisfy` (>= 3)

        it "level 19 (home row words) loads" $ do
            ws <- loadTypingWords "data" 19
            length ws `shouldSatisfy` (>= 3)

        it "level 2 (simple syllables) loads" $ do
            ws <- loadTypingWords "data" 2
            length ws `shouldSatisfy` (>= 5)

        it "level 3 (top row) loads" $ do
            ws <- loadTypingWords "data" 3
            length ws `shouldSatisfy` (>= 3)

        it "loadAllTypingWords finds the seeded files" $ do
            ws <- loadAllTypingWords "data"
            length ws `shouldSatisfy` (>= 30)

        it "every seeded word decomposes to non-empty jamo with a key set" $ do
            ws <- loadAllTypingWords "data"
            mapM_ (\w -> do
                twJamo w `shouldSatisfy` (not . null)
                twKeysUsed w `shouldSatisfy` (not . null)) ws