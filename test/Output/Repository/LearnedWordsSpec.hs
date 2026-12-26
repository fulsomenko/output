{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the shared learned-word save logic: ID assignment and
-- deduplication ('insertLearnedCard'), pure card construction from LLM
-- extraction ('extractedToCard'), and KRDICT enrichment merging
-- ('enrichCardWith').
module Output.Repository.LearnedWordsSpec (spec) where

import Test.Hspec

import Output.Repository.LearnedWords (insertLearnedCard, extractedToCard, newExtractedWords)
import Output.Dict.Krdict (enrichCardWith, KrdictWord(..), KrdictSense(..))
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )
import Output.LLM.Extractor (ExtractedWord(..))

spec :: Spec
spec = do
    describe "insertLearnedCard" $ do
        it "assigns ID 100001 to the first learned card" $ do
            case insertLearnedCard [] (baseCard (VocabularyId 0)) of
                Nothing -> expectationFailure "expected insertion"
                Just (newCard, updated) -> do
                    vocabId newCard `shouldBe` VocabularyId 100001
                    length updated `shouldBe` 1

        it "assigns one more than the highest existing ID" $ do
            let existing = [baseCard (VocabularyId 100001), baseCard (VocabularyId 100042)]
            case insertLearnedCard existing (cardWithKorean (VocabularyId 0) "사과") of
                Nothing -> expectationFailure "expected insertion"
                Just (newCard, _) -> vocabId newCard `shouldBe` VocabularyId 100043

        it "rejects a card whose headword is already learned (dedup)" $ do
            let existing = [cardWithKorean (VocabularyId 100001) "나무"]
            insertLearnedCard existing (baseCard (VocabularyId 0)) `shouldBe` Nothing

        it "appends without touching existing cards" $ do
            let existing = [cardWithKorean (VocabularyId 100001) "나무"]
            case insertLearnedCard existing (cardWithKorean (VocabularyId 0) "사과") of
                Nothing -> expectationFailure "expected insertion"
                Just (_, updated) -> do
                    length updated `shouldBe` 2
                    head updated `shouldBe` existing !! 0

    describe "enrichCardWith" $ do
        it "fills definition, grade and pronunciation from a rich KRDICT word" $ do
            let card = enrichCardWith (Just richWord) (baseCard (VocabularyId 1))
            vcKoreanDefinition card `shouldBe` Just "줄기나 가지가 목질로 된 여러해살이 식물."
            vcWordGrade card `shouldBe` Just "초급"
            vcPronunciation card `shouldBe` Just "나무"

        it "leaves fields Nothing for a sparse KRDICT word (empty strings, no senses)" $ do
            let sparse = richWord { kwPronunciation = "", kwWordGrade = "", kwSenses = [] }
            let card = enrichCardWith (Just sparse) (baseCard (VocabularyId 1))
            vcKoreanDefinition card `shouldBe` Nothing
            vcWordGrade card `shouldBe` Nothing
            vcPronunciation card `shouldBe` Nothing

        it "leaves the card unchanged when no KRDICT word is available" $ do
            let card = baseCard (VocabularyId 1)
            enrichCardWith Nothing card `shouldBe` card

    describe "extractedToCard" $ do
        it "carries the English gloss and the conversation sentence as the example" $ do
            let card = extractedToCard (VocabularyId 100001) One sampleExtracted
            korean card `shouldBe` "사과"
            english card `shouldBe` ["apple"]
            exampleSentences card `shouldBe` ["나는 사과를 먹었다"]
            wordClass card `shouldBe` Noun

        it "leaves enrichment fields Nothing (filled later via KRDICT)" $ do
            let card = extractedToCard (VocabularyId 100001) One sampleExtracted
            vcKoreanDefinition card `shouldBe` Nothing
            vcWordGrade card `shouldBe` Nothing
            vcPronunciation card `shouldBe` Nothing

        it "stamps the romanization with Revised Romanization of the headword" $ do
            let card = extractedToCard (VocabularyId 100001) One sampleExtracted
            romanization card `shouldBe` "sagwa"

    describe "newExtractedWords (dedup against existing pool)" $ do
        it "filters words already in the pool (by Korean headword)" $
            newExtractedWords [cardForK "사과"] [ewFor "사과", ewFor "바나나"]
                `shouldBe` [ewFor "바나나"]

        it "dedupes within a single batch" $
            newExtractedWords [] [ewFor "사과", ewFor "사과"]
                `shouldBe` [ewFor "사과"]

        it "does not re-save a word across turns (fake repo simulation)" $ do
            let pool0 = [] :: [VocabularyCard]
                turn1 = newExtractedWords pool0 [ewFor "사과"]
            turn1 `shouldBe` [ewFor "사과"]
            let pool1 = pool0 ++ map cardForK (map ewKorean turn1)
                turn2 = newExtractedWords pool1 [ewFor "사과"]
            turn2 `shouldBe` []

        it "yields nothing new when every word is already known" $
            newExtractedWords [cardForK "사과", cardForK "바나나"]
                [ewFor "사과", ewFor "바나나"] `shouldBe` []

  where
    ewFor k = ExtractedWord
        { ewKorean      = k
        , ewWordClass   = Noun
        , ewTranslation = "t"
        , ewContext     = "c"
        , ewStudentKnew = False
        , ewExample     = Nothing
        }

    cardForK k = (baseCard (VocabularyId 1)) { korean = k }

    cardWithKorean vid k = (baseCard vid) { korean = k }

    baseCard vid = VocabularyCard
        { vocabId             = vid
        , wordClass           = Noun
        , korean              = "나무"
        , romanization        = ""
        , english             = ["tree"]
        , topicLevel          = One
        , exampleSentences    = []
        , exampleTranslations = []
        , vcKoreanDefinition  = Nothing
        , vcWordGrade         = Nothing
        , vcPronunciation     = Nothing
        }

    richWord = KrdictWord
        { kwTargetCode    = 100
        , kwWord          = "나무"
        , kwPronunciation = "나무"
        , kwWordGrade     = "초급"
        , kwPos           = "명사"
        , kwLink          = ""
        , kwSenses        = [KrdictSense 1 "줄기나 가지가 목질로 된 여러해살이 식물." []]
        }

    sampleExtracted = ExtractedWord
        { ewKorean      = "사과"
        , ewWordClass   = Noun
        , ewTranslation = "apple"
        , ewContext     = "과일 이야기에서 나온 단어"
        , ewStudentKnew = False
        , ewExample     = Just "나는 사과를 먹었다"
        }