{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Pure daily session planning: given a config, the vocabulary states and
-- the candidate ids for new cards, decide what today's session contains.
-- Due cards come first (earliest due, lowest mastery), new cards fill the
-- remainder up to a cap, and exercise types are distributed round-robin
-- across Reading / Writing / Typing. No IO, no TUI knowledge.
module Output.Algorithm.SessionPlan
    ( SessionConfig(..)
    , defaultSessionCap
    , defaultNewCardCap
    , SessionPlan(..)
    , PlannedItem(..)
    , ItemSource(..)
    , planSession
    , spDueItems
    , spNewItems
    , planToPrompts
    , aboutToForget
    ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.List (sortBy)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import Data.Time (LocalTime)
import GHC.Generics (Generic)

import Output.Domain.Exercise (ExercisePrompt, generateExercisePrompt)
import Output.Domain.Types
    ( ExerciseType(..)
    , MasteryLevel(..)
    , VocabularyCard(..)
    , VocabularyId(..)
    , VocabularyState(..)
    )

-- | Maximum number of items in a session (due + new combined).
defaultSessionCap :: Int
defaultSessionCap = 10

-- | Maximum number of new (not yet learned) cards in a session.
defaultNewCardCap :: Int
defaultNewCardCap = 5

-- | Everything the daily selection policy needs to know.
data SessionConfig = SessionConfig
    { scToday      :: LocalTime  -- ^ today; a card is due when its next review date is on or before this
    , scSessionCap :: Int  -- ^ overall cap for the session
    , scNewCardCap :: Int  -- ^ cap on new cards within the session
    } deriving (Show, Eq, Generic)

instance FromJSON SessionConfig
instance ToJSON SessionConfig

-- | Where a planned card comes from.
data ItemSource
    = DueReview  -- ^ the card is due for SRS review
    | NewCard    -- ^ the card has not been learned yet
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance FromJSON ItemSource
instance ToJSON ItemSource

-- | One card scheduled for the session, with the exercise type to drill it with.
data PlannedItem = PlannedItem
    { piVocabId      :: VocabularyId
    , piSource       :: ItemSource
    , piExerciseType :: ExerciseType
    } deriving (Show, Eq, Generic)

instance FromJSON PlannedItem
instance ToJSON PlannedItem

-- | The day's plan, ordered: due cards first (earliest due, lowest mastery),
-- then new cards.
newtype SessionPlan = SessionPlan
    { spItems :: [PlannedItem]
    } deriving (Show, Eq, Generic)

instance FromJSON SessionPlan
instance ToJSON SessionPlan

-- | Due items only.
spDueItems :: SessionPlan -> [PlannedItem]
spDueItems = filter ((== DueReview) . piSource) . spItems

-- | New-card items only.
spNewItems :: SessionPlan -> [PlannedItem]
spNewItems = filter ((== NewCard) . piSource) . spItems

-- | Build the daily session plan.
planSession :: SessionConfig -> [VocabularyState] -> [VocabularyId] -> SessionPlan
planSession cfg states newCandidates =
    let dueIds   = take (scSessionCap cfg) (map vstVocabId (sortDue states (scToday cfg)))
        remaining = max 0 (scSessionCap cfg - length dueIds)
        newIds   = take (min (scNewCardCap cfg) remaining)
                 $ filter (`notElem` dueIds) newCandidates
        ordered  = [ (vid, DueReview) | vid <- dueIds ]
                ++ [ (vid, NewCard)   | vid <- newIds ]
        items    = [ PlannedItem vid src (exerciseAt i)
                  | (i, (vid, src)) <- zip [0 ..] ordered ]
    in SessionPlan items

-- | Concretize a plan into drillable exercise prompts, preserving plan
-- order. Cards missing from the map are skipped. This is the thin bridge the
-- TUI uses: all selection happens in 'planSession'; this only maps planned
-- items to prompts (no selection logic here).
planToPrompts :: SessionPlan -> Map VocabularyId VocabularyCard -> [ExercisePrompt]
planToPrompts plan cardMap = mapMaybe toPrompt (spItems plan)
  where
    toPrompt item = generateExercisePrompt (piExerciseType item) <$>
                    Map.lookup (piVocabId item) cardMap

-- | Words the student was about to forget: cards due for review (next review
-- date on or before @now@) that were NOT covered by the session just ended,
-- ordered by how soon they lapse (earliest next review date first). Empty
-- when every due card was covered. This makes the invisible SRS mechanism
-- tangible: the session covered up to its cap, and these are the due cards
-- that slipped through.
aboutToForget :: LocalTime -> [VocabularyState] -> [VocabularyId] -> [VocabularyState]
aboutToForget now states coveredIds =
    sortBy (comparing vstNextReviewDate)
        [ s | s <- states
            , vstNextReviewDate s <= now
            , not (elem (vstVocabId s) coveredIds) ]

-- | Cards that are due today, ordered by due date, then by mastery
-- (lowest first), then by id for stability.
sortDue :: [VocabularyState] -> LocalTime -> [VocabularyState]
sortDue states today =
    sortBy (comparing (\s -> (vstNextReviewDate s, masteryRank (vstMasteryLevel s), vstVocabId s)))
         (filter ((<= today) . vstNextReviewDate) states)

-- | Rank for sorting: lower is more urgent.
masteryRank :: MasteryLevel -> Int
masteryRank New          = 0
masteryRank Learning     = 1
masteryRank Intermediate = 2
masteryRank Mastered     = 3

-- | Round-robin exercise type assignment so reading, writing and typing
-- stay balanced within a session.
exerciseAt :: Int -> ExerciseType
exerciseAt i = toEnum (i `mod` 3)