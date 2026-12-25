{-# LANGUAGE OverloadedStrings #-}

-- | Pure review-submission core for the HTTP API (OUT-34): parse a review
-- request and apply one SRS review to a vocabulary state, producing the new
-- state and the activity-log entry. No IO — the handlers in
-- "Output.API.Server" stay thin by delegating here.
module Output.API.Review
    ( ReviewRequest (..)
    , parseReviewRequest
    , reviewSubmission
    ) where

import Data.Aeson (Value, withObject, (.:))
import Data.Aeson.Types (Parser, parseMaybe, parseFail)
import Data.Time (LocalTime)

import Output.Algorithm.SRS (Quality (..), SRSAlgorithm (calculateReview), ratingToQuality)
import Output.Algorithm.SpacedRepetition (applySRSResult, defaultSM2)
import Output.Domain.Activity (ActivityEntry (..), Percentage (..), newPerformance)
import Output.Domain.Types
    ( ExerciseType (..)
    , VocabularyId (..)
    , VocabularyState (..)
    )

-- | A submitted review: which card, and the 1-4 self-rating.
data ReviewRequest = ReviewRequest
    { rrVocabId :: Int   -- ^ vocabulary id
    , rrRating  :: Int   -- ^ 1=Again, 2=Hard, 3=Good, 4=Easy
    } deriving (Show, Eq)

-- | Parse a review request from JSON; rejects ratings outside 1-4 and
-- missing fields.
parseReviewRequest :: Value -> Maybe ReviewRequest
parseReviewRequest = parseMaybe $ withObject "ReviewRequest" $ \o -> do
    vid    <- o .: "vocabId"
    rating <- o .: "rating"
    if rating >= 1 && rating <= 4
        then pure ReviewRequest { rrVocabId = vid, rrRating = rating }
        else parseFail "rating must be 1-4"

-- | Apply one SRS review: update the state via SM-2 and build the matching
-- activity entry. The API does not know the exercise modality, so reviews
-- are logged as Reading activities with a note.
reviewSubmission :: LocalTime -> VocabularyState -> Int -> (VocabularyState, ActivityEntry)
reviewSubmission now state rating = (newState, entry)
  where
    quality  = ratingToQuality rating
    result   = calculateReview defaultSM2 state quality now
    newState = applySRSResult state quality now result
    entry = ActivityEntry
        { actDate         = now
        , actExerciseType = Reading
        , actVocabularyId = Just (vstVocabId state)
        , actPerformance  = newPerformance
            (Percentage (if quality >= Good then 100 else 0)) 0 Nothing
        , actSuccess      = quality >= Good
        , actNotes        = Just "API review"
        }