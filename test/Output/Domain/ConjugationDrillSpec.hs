{-# LANGUAGE OverloadedStrings #-}

-- | Specs for conjugation drills: stem + tense prompt conversion, exact-match
-- grading, and the SRS update on the lemma card (correct -> Good, incorrect
-- -> Again), all with fixture-generated items (no live LLM).
module Output.Domain.ConjugationDrillSpec (spec) where

import Test.Hspec
import qualified Data.Text as T
import Data.Time (LocalTime(..), fromGregorian, TimeOfDay(..))

import Output.Domain.ConjugationDrill
import Output.Domain.Exercise (ExercisePrompt(..), checkAnswer)
import Output.Domain.ExerciseContract
    ( Exercise(..), ConjugationExercise(..), Tense(..), PromptAnswer(..) )
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    , ExerciseType(..)
    , VocabularyState(..)
    )
import Output.Algorithm.SRS (Quality(..), SRSAlgorithm(..), SRSResult(..))
import Output.Algorithm.SpacedRepetition (defaultSM2, applySRSResult)

spec :: Spec
spec = do
    describe "conjugationQuestion" $ do
        it "shows the stem and the target tense" $
            conjugationQuestion (conj "보" Past "봤어") `shouldSatisfy`
                (\q -> T.isInfixOf "보" q && T.isInfixOf "past" q)

    describe "conjugationToPrompt" $ do
        it "keys the prompt to the lemma card so SRS updates it" $
            case conjugationToPrompt lemmaCard (Conjugation (conj "보" Past "봤어")) of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> epVocabId p `shouldBe` VocabularyId 100001

        it "expects the conjugated form as the answer" $
            case conjugationToPrompt lemmaCard (Conjugation (conj "보" Past "봤어")) of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> epExpectedAnswer p `shouldBe` "봤어"

        it "is Nothing for non-conjugation exercises" $
            conjugationToPrompt lemmaCard (Translation (PromptAnswer "see" "보다" Nothing))
                `shouldBe` Nothing

    describe "conjugationPrompts" $ do
        it "keeps only conjugation exercises from the paired list" $ do
            let pairs = [ (lemmaCard, Conjugation (conj "보" Past "봤어"))
                        , (lemmaCard, Translation (PromptAnswer "see" "보다" Nothing)) ]
            length (conjugationPrompts pairs) `shouldBe` 1

    describe "grading (via checkAnswer)" $ do
        let Just prompt = conjugationToPrompt lemmaCard (Conjugation (conj "보" Past "봤어"))

        it "grades the exact conjugated form correct" $
            checkAnswer prompt "봤어" `shouldBe` True

        it "grades a near miss wrong" $
            checkAnswer prompt "보았어" `shouldBe` False

        it "normalizes surrounding whitespace" $
            checkAnswer prompt " 봤어 " `shouldBe` True

    describe "SRS update on the lemma" $ do
        it "records a correct conjugation as a successful review (Good)" $ do
            let result = calculateReview defaultSM2 state0 Good now
                newState = applySRSResult state0 Good now result
            vstReviewCount newState  `shouldBe` 1
            vstCorrectCount newState `shouldBe` 1
            srsNewInterval result    `shouldBe` 1

        it "records an incorrect conjugation as a failed review (Again)" $ do
            let result = calculateReview defaultSM2 state0 Again now
                newState = applySRSResult state0 Again now result
            vstReviewCount newState  `shouldBe` 1
            vstCorrectCount newState `shouldBe` 0
            srsNewInterval result    `shouldBe` 1

  where
    now = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 10 0 0)
    vid = VocabularyId 100001
    state0 = initializeCard defaultSM2 vid now
    lemmaCard = card vid "보다"

    conj stem tense answer = ConjugationExercise
        { ceStem = stem, ceTense = tense, ceAnswer = answer, ceHint = Nothing }

    card vid' k = VocabularyCard
        { vocabId             = vid'
        , wordClass           = Verb
        , korean              = k
        , romanization        = ""
        , english             = []
        , topicLevel          = One
        , exampleSentences    = []
        , exampleTranslations = []
        , vcKoreanDefinition  = Nothing
        , vcWordGrade         = Nothing
        , vcPronunciation     = Nothing
        }