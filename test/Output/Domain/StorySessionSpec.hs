{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the story-screen session core (OUT-36): char counting,
-- timer duration, reading-record construction on exit, the trend line
-- rendered on the story screen, and the persisted story library
-- (store & retrieve story text; JSON round-trips across restarts).
module Output.Domain.StorySessionSpec (spec) where

import Data.Aeson (decode, encode)
import Data.Time (LocalTime (..), fromGregorian, TimeOfDay (..))
import Test.Hspec

import Output.Domain.Reading (ReadingRecord (..), ReadingTrend (..), StoryId (..))
import Output.Domain.StorySession

spec :: Spec
spec = do
    let at h m s = LocalTime (fromGregorian 2026 3 1) (TimeOfDay h m s)
        storyId = StoryId "story-1"
        storyText = "물과 사과와 책"   -- 6 non-space chars
        spacedText = "물 과  사과"      -- 4 non-space chars, extra spaces

    describe "storyCharCount" $ do
        it "counts non-space characters" $
            storyCharCount storyText `shouldBe` 6

        it "ignores extra whitespace" $
            storyCharCount spacedText `shouldBe` 4

        it "is 0 for empty text" $
            storyCharCount "" `shouldBe` 0

    describe "elapsedReadingSecs" $ do
        it "is the whole seconds between start and end" $
            elapsedReadingSecs (at 10 0 0) (at 10 2 30) `shouldBe` 150

        it "is 0 when end equals start" $
            elapsedReadingSecs (at 10 0 0) (at 10 0 0) `shouldBe` 0

        it "is clamped to 0 for an end before the start" $
            elapsedReadingSecs (at 10 0 0) (at 9 59 0) `shouldBe` 0

    describe "finishReading" $ do
        let record = finishReading storyId (at 10 0 0) (at 10 2 0) storyText

        it "logs the story id" $
            rrStoryId record `shouldBe` storyId

        it "timestamps the record at the end of the reading" $
            rrReadAt record `shouldBe` at 10 2 0

        it "records the elapsed duration" $
            rrDurationSecs record `shouldBe` 120

        it "records the story's char count" $
            rrCharCount record `shouldBe` 6

    describe "trendLine" $ do
        it "shows first vs latest with a positive delta" $
            trendLine ReadingTrend
                { rtFirstCharsPerMin  = 100
                , rtLatestCharsPerMin = 144
                , rtDeltaCharsPerMin  = 44
                } `shouldBe` "100 → 144 chars/min (+44)"

        it "shows a negative delta for a slower latest read" $
            trendLine ReadingTrend
                { rtFirstCharsPerMin  = 150
                , rtLatestCharsPerMin = 60
                , rtDeltaCharsPerMin  = (-90)
                } `shouldBe` "150 → 60 chars/min (-90)"

        it "shows no change for a flat trend" $
            trendLine ReadingTrend
                { rtFirstCharsPerMin  = 120
                , rtLatestCharsPerMin = 120
                , rtDeltaCharsPerMin  = 0
                } `shouldBe` "120 → 120 chars/min (0)"

        it "rounds fractional speeds to whole chars/min" $
            trendLine ReadingTrend
                { rtFirstCharsPerMin  = 100.4
                , rtLatestCharsPerMin = 144.6
                , rtDeltaCharsPerMin  = 44.2
                } `shouldBe` "100 → 145 chars/min (+44)"

    describe "StoryLibrary (persisted story text)" $ do
        let story = PersistedStory
                { psStoryId   = storyId
                , psText      = storyText
                , psCreatedAt = at 9 0 0
                }
            lib0 = emptyStoryLibrary
            lib1 = saveStory story lib0

        it "looks up a saved story" $
            lookupStory storyId lib1 `shouldBe` Just story

        it "returns Nothing for an unknown story" $
            lookupStory (StoryId "nope") lib1 `shouldBe` Nothing

        it "overwrites a story saved under the same id" $
            lookupStory storyId (saveStory story { psText = "새 이야기" } lib1)
                `shouldBe` Just story { psText = "새 이야기" }

        it "round-trips through JSON (survives restart)" $
            decode (encode lib1) `shouldBe` Just lib1