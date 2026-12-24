{-# LANGUAGE OverloadedStrings #-}

-- | Specs for definition-recall drills: prompt built from the card's
-- Korean definition, graceful skipping of cards without one, and exact
-- match grading via checkAnswer.
module Output.Domain.DefinitionRecallSpec (spec) where

import Test.Hspec
import Data.Text (Text)

import Output.Domain.DefinitionRecall
import Output.Domain.Exercise (ExercisePrompt(..), checkAnswer)
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    , ExerciseType(..)
    )

spec :: Spec
spec = do
    describe "definitionRecallPrompt" $ do
        it "builds a prompt from the card's Korean definition" $ do
            case definitionRecallPrompt enrichedCard of
                Nothing -> expectationFailure "expected a prompt"
                Just prompt -> do
                    epQuestion prompt `shouldBe` "줄기나 가지가 목질로 된 여러해살이 식물."
                    epExpectedAnswer prompt `shouldBe` "나무"
                    epExerciseType prompt `shouldBe` DefinitionRecall
                    epVocabId prompt `shouldBe` VocabularyId 100001
                    epAlternatives prompt `shouldBe` []

        it "returns Nothing for a card without a definition" $ do
            definitionRecallPrompt hollowCard `shouldBe` Nothing

        it "treats a whitespace-only definition as absent" $ do
            definitionRecallPrompt blankCard `shouldBe` Nothing

    describe "definitionRecallPrompts" $ do
        it "skips cards without definitions gracefully" $ do
            let prompts = definitionRecallPrompts [hollowCard, enrichedCard, blankCard]
            length prompts `shouldBe` 1
            epQuestion (head prompts) `shouldBe` "줄기나 가지가 목질로 된 여러해살이 식물."

        it "returns an empty list when no card has a definition" $ do
            definitionRecallPrompts [hollowCard, blankCard] `shouldBe` []

    describe "grading (via checkAnswer)" $ do
        let prompt = case definitionRecallPrompt enrichedCard of
                Just p  -> p
                Nothing -> error "fixture"

        it "grades an exact match correct" $ do
            checkAnswer prompt "나무" `shouldBe` True

        it "grades a near miss wrong" $ do
            checkAnswer prompt "물" `shouldBe` False

        it "normalizes surrounding whitespace when grading" $ do
            checkAnswer prompt "  나무 " `shouldBe` True

  where
    enrichedCard = cardWith "나무" (Just "줄기나 가지가 목질로 된 여러해살이 식물.")
    hollowCard   = cardWith "바위" Nothing
    blankCard    = cardWith "산" (Just "   ")

    cardWith :: Text -> Maybe Text -> VocabularyCard
    cardWith k def = VocabularyCard
        { vocabId            = VocabularyId 100001
        , wordClass          = Noun
        , korean             = k
        , romanization       = "namu"
        , english            = ["tree"]
        , topicLevel         = One
        , exampleSentences   = []
        , exampleTranslations = []
        , vcKoreanDefinition = def
        , vcWordGrade        = Nothing
        , vcPronunciation    = Nothing
        }