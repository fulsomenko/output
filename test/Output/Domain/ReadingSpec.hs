{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the repeated-reading core (OUT-32): an append-only log of
-- per-story reading records (store & retrieve) and the pure first-vs-latest
-- chars/min trend computation shown on the story screen.
module Output.Domain.ReadingSpec (spec) where

import Data.Time (LocalTime (..), fromGregorian, TimeOfDay (..))
import Test.Hspec

import Output.Domain.Reading

spec :: Spec
spec = do
    let at h m = LocalTime (fromGregorian 2026 3 1) (TimeOfDay h m 0)
        rec storyId when dur chars = ReadingRecord
            { rrStoryId      = storyId
            , rrReadAt       = when
            , rrDurationSecs = dur
            , rrCharCount    = chars
            }
        s1 = StoryId "story-1"
        s2 = StoryId "story-2"

    describe "recordReading / readingsFor (store & retrieve)" $ do
        it "retrieves the first reading from an empty log" $
            readingsFor s1 (recordReading (rec s1 (at 9 0) 60 100) emptyReadings)
                `shouldBe` [rec s1 (at 9 0) 60 100]

        it "keeps every reading per story in insertion order" $
            readingsFor s1 (foldl (\l r -> recordReading r l) emptyReadings
                [ rec s1 (at 9 0) 60 100
                , rec s1 (at 10 0) 50 110
                , rec s1 (at 11 0) 40 120
                ])
                `shouldBe` [ rec s1 (at 9 0) 60 100
                           , rec s1 (at 10 0) 50 110
                           , rec s1 (at 11 0) 40 120
                           ]

        it "isolates readings per story" $ do
            let log0 = recordReading (rec s2 (at 9 0) 30 50)
                     $ recordReading (rec s1 (at 8 0) 60 100) emptyReadings
            readingsFor s1 log0 `shouldBe` [rec s1 (at 8 0) 60 100]
            readingsFor s2 log0 `shouldBe` [rec s2 (at 9 0) 30 50]

        it "returns nothing for a story never read" $
            readingsFor s2 emptyReadings `shouldBe` []

    describe "readingTrend (first vs latest chars/min)" $ do
        it "is Nothing for an empty history" $
            readingTrend [] `shouldBe` Nothing

        it "is flat (delta 0) for a single reading" $ do
            case readingTrend [rec s1 (at 9 0) 60 100] of
                Just t  -> do
                    rtFirstCharsPerMin t `shouldBe` 100
                    rtLatestCharsPerMin t `shouldBe` 100
                    rtDeltaCharsPerMin t `shouldBe` 0
                Nothing -> expectationFailure "expected a trend for one reading"

        it "compares the first reading with the latest reading" $ do
            let history = [ rec s1 (at 9 0)  60 100   -- 100 chars/min
                          , rec s1 (at 10 0) 55 110   -- 120 chars/min (middle, ignored)
                          , rec s1 (at 11 0) 50 120   -- 144 chars/min
                          ]
            case readingTrend history of
                Just t  -> do
                    rtFirstCharsPerMin t `shouldBe` 100
                    rtLatestCharsPerMin t `shouldBe` 144
                    rtDeltaCharsPerMin t `shouldBe` 44
                Nothing -> expectationFailure "expected a trend"

        it "has a negative delta when the latest read is slower" $
            case readingTrend [ rec s1 (at 9 0) 60 150   -- 150 chars/min
                              , rec s1 (at 10 0) 90 90 ] -- 60 chars/min
            of
                Just t  -> rtDeltaCharsPerMin t `shouldBe` (-90)
                Nothing -> expectationFailure "expected a trend"

        it "orders by read time, not insertion order" $
            case readingTrend [ rec s1 (at 11 0) 50 120   -- inserted first
                              , rec s1 (at 9 0)  60 100 ] -- inserted last
            of
                Just t  -> do
                    rtFirstCharsPerMin t `shouldBe` 100
                    rtLatestCharsPerMin t `shouldBe` 144
                Nothing -> expectationFailure "expected a trend"