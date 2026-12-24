{-# LANGUAGE OverloadedStrings #-}

-- | Specs for grammar pattern cards: cloze review (pattern blanked inside an
-- example), the structured TeachGrammar parser (>=1 card per lesson), SRS
-- scheduling, and JSON persistence round-trip.
module Output.Domain.GrammarCardSpec (spec) where

import Test.Hspec
import qualified Data.Text as T
import qualified Data.Aeson as Aeson
import Data.Maybe (isJust)
import Data.Time (LocalTime(..), fromGregorian, TimeOfDay(..))

import Output.Domain.GrammarCard
import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.Types (VocabularyId(..))
import Output.Algorithm.SRS (Quality(..), SRSAlgorithm(..), SRSResult(..))
import Output.Algorithm.SpacedRepetition (defaultSM2)

spec :: Spec
spec = do
    describe "grammarReviewPrompt" $ do
        it "blanks the pattern inside an example sentence" $
            case grammarReviewPrompt sampleCard of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> epQuestion p `shouldBe` "오늘 ___?"

        it "expects the pattern as the answer and keys to the card id" $
            case grammarReviewPrompt sampleCard of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> do
                    epExpectedAnswer p `shouldBe` "어디 가세요"
                    epVocabId p `shouldBe` VocabularyId 200001

        it "is Nothing when no example contains the pattern" $
            grammarReviewPrompt noMatchCard `shouldBe` Nothing

    describe "parseGrammarPatterns" $ do
        it "produces at least one reviewable card per lesson block" $
            case parseGrammarPatterns structuredLesson of
                (c:_) -> grammarReviewPrompt c `shouldSatisfy` isJust
                []    -> expectationFailure "expected a card"

        it "parses the pattern, explanation, and examples" $
            case parseGrammarPatterns structuredLesson of
                (c:_) -> do
                    gcPattern c `shouldBe` "어디 가세요"
                    gcExamples c `shouldSatisfy` (not . null)
                [] -> expectationFailure "expected a card"

        it "returns no cards for empty output" $
            parseGrammarPatterns "" `shouldBe` []

    describe "scheduling like a vocabulary card" $ do
        it "the grammar card id goes through the SRS algorithm" $ do
            let state0 = initializeCard defaultSM2 (VocabularyId 200001) now
                result = calculateReview defaultSM2 state0 Good now
            srsNewInterval result `shouldBe` 1

    describe "persistence (JSON round-trip)" $ do
        it "round-trips a grammar card through JSON" $
            (Aeson.decode (Aeson.encode sampleCard) :: Maybe GrammarCard)
                `shouldBe` Just sampleCard

  where
    now = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 10 0 0)

    sampleCard = GrammarCard
        { gcId          = VocabularyId 200001
        , gcPattern     = "어디 가세요"
        , gcExplanation = "Polite way to ask where someone is going."
        , gcExamples    = ["오늘 어디 가세요?", "주말에 어디 가세요?"]
        }

    noMatchCard = GrammarCard
        { gcId          = VocabularyId 200002
        , gcPattern     = "없음패턴"
        , gcExplanation = "no example matches"
        , gcExamples    = ["오늘 어디 가세요?"]
        }

    structuredLesson = T.unlines
        [ "PATTERN: 어디 가세요"
        , "EXPLANATION: Polite way to ask where someone is going."
        , "EXAMPLE: 오늘 어디 가세요?"
        , "EXAMPLE: 주말에 어디 가세요?"
        ]