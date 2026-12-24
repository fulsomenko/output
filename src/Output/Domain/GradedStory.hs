{-# LANGUAGE OverloadedStrings #-}

-- | Graded story MVP core: the known-vocab seed for the story prompt, the
-- chars/min reading-speed computation, and the reading-event activity entry.
-- Pure — no IO.
module Output.Domain.GradedStory
    ( storyPrompt
    , charsPerMin
    , readingActivityEntry
    ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime)

import Output.Domain.Activity (ActivityEntry (..), Percentage (..), newPerformance)
import Output.Domain.Types (ExerciseType (..))

-- | Assemble the story-generation prompt, seeded with the learner's known
-- vocabulary so the story stays comprehensible (~98% coverage target).
storyPrompt :: [Text] -> Text
storyPrompt knownWords = T.unlines
    [ "Write a short Korean story (about 6-10 sentences) for a language learner."
    , "The learner already knows these words — weave them in naturally:"
    , T.intercalate ", " knownWords
    , "Aim for ~98% of the story's words to come from this list or be very common."
    , "Keep sentences simple and natural. Do not add romanization."
    ]

-- | Reading speed in characters per minute: @charsPerMin elapsedSecs charCount@.
-- Returns 0 when no time has elapsed (or the duration is negative) so we never
-- divide by zero.
charsPerMin :: Double -> Int -> Double
charsPerMin elapsedSecs charCount
    | elapsedSecs <= 0 = 0
    | otherwise        = fromIntegral charCount * 60 / elapsedSecs

-- | Build the activity entry that logs a reading session: the duration in
-- seconds and the number of characters read (with the computed chars/min).
readingActivityEntry :: LocalTime -> Int -> Int -> ActivityEntry
readingActivityEntry now durationSecs charCount = ActivityEntry
    { actDate         = now
    , actExerciseType = Reading
    , actVocabularyId = Nothing
    , actPerformance  = newPerformance (Percentage 100) durationSecs Nothing
    , actSuccess      = True
    , actNotes        = Just $
        "Read " <> T.pack (show charCount)
        <> " chars (" <> T.pack (show (round (charsPerMin (fromIntegral durationSecs) charCount) :: Int))
        <> " chars/min)"
    }