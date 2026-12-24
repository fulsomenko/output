{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the extractor EXAMPLE field: the conversation sentence is
-- parsed into ewExample (present/missing/blank — never dropping the word)
-- and saved onto the card's exampleSentences.
module Output.LLM.ExtractorSpec (spec) where

import Test.Hspec
import qualified Data.Text as T

import Output.LLM.Extractor (ExtractedWord(..), parseExtraction)
import Output.Repository.LearnedWords (extractedToCard)
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "parseExtraction with EXAMPLE" $ do
        it "parses the conversation sentence into ewExample when present" $
            case parseExtraction blockWithExample of
                [w] -> ewExample w `shouldBe` Just "나는 사과를 먹었다"
                other -> expectationFailure ("expected 1 word, got " <> show (length other))

        it "keeps the word with ewExample = Nothing when EXAMPLE is missing" $
            case parseExtraction blockNoExample of
                [w] -> do
                    ewExample w `shouldBe` Nothing
                    ewKorean w `shouldBe` "사과"   -- not dropped
                other -> expectationFailure ("expected 1 word, got " <> show (length other))

        it "keeps the word with ewExample = Nothing when EXAMPLE is blank" $
            case parseExtraction blockBlankExample of
                [w] -> ewExample w `shouldBe` Nothing
                other -> expectationFailure ("expected 1 word, got " <> show (length other))

    describe "extractedToCard with example" $ do
        it "saves the conversation sentence as the card's example" $
            exampleSentences (extractedToCard (VocabularyId 100001) One withExample)
                `shouldBe` ["나는 사과를 먹었다"]

        it "leaves exampleSentences empty when there is no example" $
            exampleSentences (extractedToCard (VocabularyId 100001) One noExample)
                `shouldBe` []

  where
    withExample = ExtractedWord
        { ewKorean      = "사과"
        , ewWordClass   = Noun
        , ewTranslation = "apple"
        , ewContext     = "a new fruit word"
        , ewStudentKnew = False
        , ewExample     = Just "나는 사과를 먹었다"
        }

    noExample = withExample { ewExample = Nothing }

    blockWithExample = T.unlines
        [ "WORD: 사과", "CLASS: Noun", "MEANING: apple"
        , "CONTEXT: a new fruit word", "KNEW: no"
        , "EXAMPLE: 나는 사과를 먹었다" ]

    blockNoExample = T.unlines
        [ "WORD: 사과", "CLASS: Noun", "MEANING: apple"
        , "CONTEXT: a new fruit word", "KNEW: no" ]

    blockBlankExample = T.unlines
        [ "WORD: 사과", "CLASS: Noun", "MEANING: apple"
        , "CONTEXT: a new fruit word", "KNEW: no"
        , "EXAMPLE:" ]