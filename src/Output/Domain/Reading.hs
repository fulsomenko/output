{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Repeated-reading core (OUT-32): an append-only log of per-story reading
-- records (store & retrieve) and the pure first-vs-latest chars/min trend
-- shown on the story screen. Pure — no IO.
module Output.Domain.Reading
    ( StoryId (..)
    , ReadingRecord (..)
    , ReadingTrend (..)
    , StoryReadings (..)
    , emptyReadings
    , recordReading
    , readingsFor
    , readingTrend
    ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (LocalTime)
import GHC.Generics (Generic)

import Output.Domain.GradedStory (charsPerMin)

-- | Identifier of a persisted story (story text is keyed by this).
newtype StoryId = StoryId Text
    deriving (Eq, Ord, Show, Generic)

instance FromJSON StoryId
instance ToJSON StoryId
instance FromJSONKey StoryId
instance ToJSONKey StoryId

-- | One reading event of a story: when, how long, how many characters.
data ReadingRecord = ReadingRecord
    { rrStoryId      :: StoryId
    , rrReadAt       :: LocalTime
    , rrDurationSecs :: Int
    , rrCharCount    :: Int
    } deriving (Eq, Show, Generic)

instance FromJSON ReadingRecord
instance ToJSON ReadingRecord

-- | Chars/min derived from a single reading record.
recordCharsPerMin :: ReadingRecord -> Double
recordCharsPerMin r = charsPerMin (fromIntegral (rrDurationSecs r)) (rrCharCount r)

-- | First-vs-latest reading-speed trend for one story.
data ReadingTrend = ReadingTrend
    { rtFirstCharsPerMin  :: Double
    , rtLatestCharsPerMin :: Double
    , rtDeltaCharsPerMin  :: Double   -- ^ latest minus first; positive = faster
    } deriving (Eq, Show, Generic)

instance FromJSON ReadingTrend
instance ToJSON ReadingTrend

-- | Append-only log of readings, grouped by story.
newtype StoryReadings = StoryReadings
    { unStoryReadings :: Map StoryId [ReadingRecord] }
    deriving (Eq, Show, Generic)

instance FromJSON StoryReadings
instance ToJSON StoryReadings

emptyReadings :: StoryReadings
emptyReadings = StoryReadings Map.empty

-- | Append a reading to the log (newest at the tail of its story's list).
recordReading :: ReadingRecord -> StoryReadings -> StoryReadings
recordReading r (StoryReadings m) =
    StoryReadings $ Map.alter (\xs -> Just (maybe [] id xs ++ [r])) (rrStoryId r) m

-- | All readings for a story, in insertion order.
readingsFor :: StoryId -> StoryReadings -> [ReadingRecord]
readingsFor sid (StoryReadings m) = Map.findWithDefault [] sid m

-- | First-vs-latest chars/min trend across a story's reading history.
-- Ordered by read time (ties keep insertion order). 'Nothing' only for an
-- empty history; a single reading yields a flat trend (delta 0).
readingTrend :: [ReadingRecord] -> Maybe ReadingTrend
readingTrend rs = do
    ne <- nonEmptySorted
    let firstR  = NE.head ne
        latestR = NE.last ne
        f = recordCharsPerMin firstR
        l = recordCharsPerMin latestR
    Just ReadingTrend
        { rtFirstCharsPerMin  = f
        , rtLatestCharsPerMin = l
        , rtDeltaCharsPerMin  = l - f
        }
  where
    nonEmptySorted = case sortOn rrReadAt rs of
        []     -> Nothing
        (x:xs) -> Just (x :| xs)