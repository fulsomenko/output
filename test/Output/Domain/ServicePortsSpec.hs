{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the service ports (DictionaryService, GeneratorService) and
-- their in-memory fakes — the Domain-level analogue of the Repository
-- Memory pattern.
module Output.Domain.ServicePortsSpec (spec) where

import Test.Hspec
import Data.IORef (readIORef)
import qualified Data.Map.Strict as Map

import Output.Domain.ServicePorts
import Output.Domain.FakeServices
import Output.Domain.ExerciseContract (Exercise(..), PromptAnswer(..))
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "FakeDictionary" $ do
        it "returns cached entries for a known headword" $ do
            store <- newFakeDictStore sampleTable
            result <- runFakeDictionary (dictLookup "나무") store
            result `shouldBe` Right [sampleEntry]

        it "returns DictionaryNotFound for an unknown headword" $ do
            store <- newFakeDictStore sampleTable
            result <- runFakeDictionary (dictLookup "없는단어") store
            result `shouldBe` Left (DictionaryNotFound "없는단어")

        it "records lookup calls" $ do
            store <- newFakeDictStore sampleTable
            _ <- runFakeDictionary (dictLookup "나무") store
            _ <- runFakeDictionary (dictLookup "사과") store
            calls <- readIORef (fdsCalls store)
            calls `shouldBe` ["사과", "나무"]

        it "enriches a card with missing fields from the table" $ do
            store <- newFakeDictStore sampleTable
            let hollow = sampleCard { vcKoreanDefinition = Nothing
                                    , vcWordGrade = Nothing
                                    , vcPronunciation = Nothing }
            enriched <- runFakeDictionary (dictEnrichCard hollow) store
            vcKoreanDefinition enriched `shouldBe` Just "줄기나 가지가 목질로 된 여러해살이 식물."
            vcWordGrade enriched `shouldBe` Just "초급"
            vcPronunciation enriched `shouldBe` Just "나무"

        it "keeps card fields that are already set when enriching" $ do
            store <- newFakeDictStore sampleTable
            let card = sampleCard { vcWordGrade = Just "고급" }
            enriched <- runFakeDictionary (dictEnrichCard card) store
            vcWordGrade enriched `shouldBe` Just "고급"  -- not overwritten

        it "leaves the card unchanged when the dictionary has no entry" $ do
            store <- newFakeDictStore sampleTable
            let card = sampleCard { korean = "없는단어" }
            enriched <- runFakeDictionary (dictEnrichCard card) store
            enriched `shouldBe` card

    describe "FakeGenerator" $ do
        it "generates one translation exercise per word, capped at the count" $ do
            result <- runFakeGenerator $ generateExercises
                sampleSeed { gsCount = 2 }
            result `shouldBe`
                Right [ Translation (PromptAnswer "tree" "나무" Nothing)
                      , Translation (PromptAnswer "apple" "사과" Nothing) ]

        it "returns GenerationNoWords for an empty seed" $ do
            result <- runFakeGenerator $ generateExercises
                sampleSeed { gsWords = [] }
            result `shouldBe` Left GenerationNoWords

        it "caps output at gsCount" $ do
            result <- runFakeGenerator $ generateExercises
                sampleSeed { gsCount = 1 }
            case result of
                Right exs -> length exs `shouldBe` 1
                Left err -> expectationFailure ("unexpected: " <> show err)

  where
    sampleEntry = DictEntry
        { deHeadword      = "나무"
        , deDefinition    = Just "줄기나 가지가 목질로 된 여러해살이 식물."
        , deGrade         = Just "초급"
        , dePronunciation = Just "나무"
        , deTranslations  = ["tree"]
        }

    sampleTable = Map.singleton "나무" [sampleEntry]

    sampleCard = VocabularyCard
        { vocabId             = VocabularyId 100001
        , wordClass           = Noun
        , korean              = "나무"
        , romanization        = "namu"
        , english             = ["tree"]
        , topicLevel          = One
        , exampleSentences    = []
        , exampleTranslations = []
        , vcKoreanDefinition  = Just "줄기나 가지가 목질로 된 여러해살이 식물."
        , vcWordGrade         = Just "초급"
        , vcPronunciation     = Just "나무"
        }

    sampleSeed = GeneratorSeed
        { gsWords = [ sampleCard
                    , sampleCard { vocabId = VocabularyId 100002
                                 , korean = "사과", english = ["apple"] } ]
        , gsCount = 5
        }