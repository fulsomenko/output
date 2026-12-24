{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Story-screen session core (OUT-36): char counting for a story, the
-- timer duration between reading start and end, construction of a
-- 'ReadingRecord' when a reading finishes, the trend line rendered on the
-- story screen, and the persisted story library (story text survives
-- restarts via its JSON instances). Pure — no IO.
module Output.Domain.StorySession
    ( storyCharCount
    , elapsedReadingSecs
    , finishReading
    , trendLine
    , PersistedStory (..)
    , StoryLibrary (..)
    , emptyStoryLibrary
    , saveStory
    , lookupStory
    ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isSpace)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime, NominalDiffTime, diffLocalTime)
import GHC.Generics (Generic)

import Output.Domain.Reading (ReadingRecord (..), ReadingTrend (..), StoryId (..))

-- | Number of characters the learner reads: all non-space characters.
storyCharCount :: Text -> Int
storyCharCount = T.length . T.filter (not . isSpace)

-- | Whole seconds between reading start and end, clamped to >= 0.
elapsedReadingSecs :: LocalTime -> LocalTime -> Int
elapsedReadingSecs start end
    | d <= 0    = 0
    | otherwise = floor d
  where
    d :: NominalDiffTime
    d = diffLocalTime end start

-- | Build the reading record logged when a story reading finishes:
-- timestamped at the end, duration from the timer, chars from the story.
finishReading :: StoryId -> LocalTime -> LocalTime -> Text -> ReadingRecord
finishReading sid start end text = ReadingRecord
    { rrStoryId      = sid
    , rrReadAt       = end
    , rrDurationSecs = elapsedReadingSecs start end
    , rrCharCount    = storyCharCount text
    }

-- | The trend line shown on the story screen: first vs latest chars/min.
trendLine :: ReadingTrend -> Text
trendLine t = T.pack (show f) <> " → " <> T.pack (show l)
    <> " chars/min (" <> sign <> T.pack (show (abs d)) <> ")"
  where
    f = round (rtFirstCharsPerMin t)
    l = round (rtLatestCharsPerMin t)
    d = round (rtDeltaCharsPerMin t)
    sign | d > 0    = "+"
         | d < 0    = "-"
         | otherwise = ""

-- | A story's text as persisted for re-reads.
data PersistedStory = PersistedStory
    { psStoryId   :: StoryId
    , psText      :: Text
    , psCreatedAt :: LocalTime
    } deriving (Eq, Show, Generic)

instance FromJSON PersistedStory
instance ToJSON PersistedStory

-- | All persisted stories, keyed by id.
newtype StoryLibrary = StoryLibrary
    { unStoryLibrary :: Map StoryId PersistedStory }
    deriving (Eq, Show, Generic)

instance FromJSON StoryLibrary
instance ToJSON StoryLibrary

emptyStoryLibrary :: StoryLibrary
emptyStoryLibrary = StoryLibrary Map.empty

-- | Save (or overwrite) a story in the library.
saveStory :: PersistedStory -> StoryLibrary -> StoryLibrary
saveStory s (StoryLibrary m) = StoryLibrary (Map.insert (psStoryId s) s m)

-- | Look up a story's text by id.
lookupStory :: StoryId -> StoryLibrary -> Maybe PersistedStory
lookupStory sid (StoryLibrary m) = Map.lookup sid m