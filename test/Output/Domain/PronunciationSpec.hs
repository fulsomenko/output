{-# LANGUAGE OverloadedStrings #-}

-- | Specs for pronunciation-aware reading annotations: a pure, display-only
-- projection from cached vocab cards to [..] annotations. No network.
module Output.Domain.PronunciationSpec (spec) where

import Test.Hspec
import qualified Data.Map as Map
import Data.Text (Text)

import Output.Domain.Pronunciation
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "pronunciationTable" $ do
        it "maps headwords to their cached pronunciations" $ do
            pronunciationTable [card "나무" (Just "나무")] `shouldBe`
                Map.fromList [("나무", "나무")]

        it "skips cards without a pronunciation" $ do
            pronunciationTable [card "산" Nothing] `shouldBe` Map.empty

        it "skips cards with a blank pronunciation" $ do
            pronunciationTable [card "산" (Just "   ")] `shouldBe` Map.empty

    describe "annotatePronunciation" $ do
        let table = Map.fromList
                [ ("나무", "나무")
                , ("학교", "학교")   -- 경음화
                , ("산",   "산")
                ]

        it "annotates a known word as word[pronunciation]" $ do
            annotatePronunciation table "나무" `shouldBe` "나무[나무]"

        it "renders nothing for words without a cached pronunciation" $ do
            annotatePronunciation table "물" `shouldBe` "물"

        it "leaves text unchanged when the table is empty" $ do
            annotatePronunciation Map.empty "나무 학교" `shouldBe` "나무 학교"

        it "keeps trailing punctuation outside the annotation" $ do
            annotatePronunciation table "나무." `shouldBe` "나무[나무]."

        it "annotates multiple tokens in a sentence" $ do
            annotatePronunciation table "나무와 학교" `shouldBe` "나무와 학교[학교]"

  where
    card :: Text -> Maybe Text -> VocabularyCard
    card k pron = VocabularyCard
        { vocabId             = VocabularyId 100001
        , wordClass           = Noun
        , korean              = k
        , romanization        = "x"
        , english             = []
        , topicLevel          = One
        , exampleSentences    = []
        , exampleTranslations = []
        , vcKoreanDefinition  = Nothing
        , vcWordGrade         = Nothing
        , vcPronunciation     = pron
        }