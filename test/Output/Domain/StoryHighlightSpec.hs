{-# LANGUAGE OverloadedStrings #-}

-- | Specs for story highlighting + inline save (OUT-35): segmenting a story
-- into known/unknown word segments against the learner's pool, finding the
-- story sentence a word was read in (the example sentence for the saved
-- card), and attaching that sentence to a card.
module Output.Domain.StoryHighlightSpec (spec) where

import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Hspec

import Output.Domain.StoryHighlight
import Output.Domain.Types (VocabularyCard (..), VocabularyId (..), TOPIK_Level (..), WordClass (..))

spec :: Spec
spec = do
    let known = Set.fromList ["물", "사과", "책"]
        sampleCard = VocabularyCard
            { vocabId = VocabularyId 0
            , wordClass = Noun
            , korean = "물"
            , romanization = ""
            , english = []
            , topicLevel = One
            , exampleSentences = []
            , exampleTranslations = []
            , vcKoreanDefinition = Nothing
            , vcWordGrade = Nothing
            , vcPronunciation = Nothing
            }

    describe "segmentStory" $ do
        it "marks known words and leaves unknown words unknown" $
            segmentStory known "물과 사과"
                `shouldBe` [ StorySegment "물과" False
                           , StorySegment "사과" True
                           ]

        it "matches a known word even with trailing punctuation" $
            segmentStory known "물."
                `shouldBe` [ StorySegment "물." True ]

        it "keeps every word of the story (nothing dropped)" $
            map segWord (segmentStory known "물 과 사과 .")
                `shouldBe` ["물", "과", "사과", "."]

        it "handles an empty story" $
            segmentStory known "" `shouldBe` []

        it "treats everything as unknown with an empty known set" $
            segmentStory Set.empty "물 사과"
                `shouldBe` [ StorySegment "물" False, StorySegment "사과" False ]

    describe "storySentenceFor" $ do
        it "finds the sentence containing the word" $
            storySentenceFor "물과 사과가 있다. 책은적이다. 물이다." "책"
                `shouldBe` Just "책은적이다."

        it "returns the first sentence when the word occurs twice" $
            storySentenceFor "물이다. 물이다." "물"
                `shouldBe` Just "물이다."

        it "returns Nothing when the word is not in the story" $
            storySentenceFor "물이다." "사과" `shouldBe` Nothing

        it "ignores surrounding whitespace" $
            storySentenceFor "물이다.  사과가 있다." "사과"
                `shouldBe` Just "사과가 있다."

    describe "unknownWords" $ do
        it "lists headwords of unknown segments, punctuation stripped" $
            unknownWords [ StorySegment "물과." False
                         , StorySegment "사과" True
                         , StorySegment "책!" False
                         ]
                `shouldBe` ["물과", "책"]

        it "drops punctuation-only segments" $
            unknownWords [ StorySegment "." False, StorySegment "물" False ]
                `shouldBe` ["물"]

        it "returns an empty list when everything is known" $
            unknownWords [ StorySegment "물" True ] `shouldBe` []

    describe "withStoryExample" $ do
        it "sets the story sentence as the example sentence" $
            exampleSentences (withStoryExample "물이다." sampleCard)
                `shouldBe` ["물이다."]

        it "does not duplicate an existing identical example" $
            exampleSentences (withStoryExample "물이다." (sampleCard { exampleSentences = ["물이다."] }))
                `shouldBe` ["물이다."]

        it "keeps other examples and appends the story sentence" $
            exampleSentences (withStoryExample "물이다." (sampleCard { exampleSentences = ["기존 문장"] }))
                `shouldBe` ["기존 문장", "물이다."]