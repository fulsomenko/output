{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the cloze dialogue consumer: converting generated cloze
-- exercises into drill prompts (blank marker preserved, SRS keyed by the
-- matched card), exact-match grading via checkAnswer, and SRS mapping.
module Output.Domain.ClozeDrillSpec (spec) where

import Test.Hspec
import qualified Data.Text as T

import Output.Domain.ClozeDrill
import Output.Domain.Exercise (ExercisePrompt(..), checkAnswer)
import Output.Domain.ExerciseContract (Exercise(..), PromptAnswer(..))
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    , ExerciseType(..)
    )

spec :: Spec
spec = do
    describe "clozeToPrompt" $ do
        it "renders the dialogue sentence with its blank marker as the question" $ do
            case clozeToPrompt cardNamu clozeNamu of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> epQuestion p `shouldBe` "___가 매우 높다"

        it "keys the prompt to the matched card so SRS updates it" $ do
            case clozeToPrompt cardNamu clozeNamu of
                Nothing -> expectationFailure "expected a prompt"
                Just p  -> do
                    epVocabId p `shouldBe` VocabularyId 100001
                    epExerciseType p `shouldBe` Writing

        it "is Nothing when the cloze answer is not the card's headword" $
            clozeToPrompt cardNamu (cloze "___를 사랑해" "가") `shouldBe` Nothing

        it "is Nothing for non-cloze exercises" $
            clozeToPrompt cardNamu (Translation (PromptAnswer "tree" "나무" Nothing))
                `shouldBe` Nothing

    describe "clozePrompts" $ do
        it "keeps only cloze items whose blanked word is a known headword" $ do
            let exs = [ clozeNamu
                      , cloze "___를 사랑해" "가"
                      , Translation (PromptAnswer "tree" "나무" Nothing) ]
                prompts = clozePrompts [cardNamu, cardGa] exs
            length prompts `shouldBe` 2

        it "skips particles/endings and unknown words (no matching card)" $ do
            let exs = [ cloze "나는 학교에 간___" "를" ]  -- particle, no card
            clozePrompts [cardNamu] exs `shouldBe` []

    describe "grading (via checkAnswer)" $ do
        let Just prompt = clozeToPrompt cardNamu clozeNamu

        it "grades the exact blanked word correct" $
            checkAnswer prompt "나무" `shouldBe` True

        it "grades a near miss wrong" $
            checkAnswer prompt "물" `shouldBe` False

        it "normalizes surrounding whitespace" $
            checkAnswer prompt " 나무 " `shouldBe` True

  where
    cloze :: String -> String -> Exercise
    cloze p a = Cloze (PromptAnswer (pack p) (pack a) Nothing)

    clozeNamu = cloze "___가 매우 높다" "나무"

    cardNamu = card (VocabularyId 100001) "나무"
    cardGa   = card (VocabularyId 100002) "가"

    card vid k = VocabularyCard
        { vocabId             = vid
        , wordClass           = Noun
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

    pack = T.pack