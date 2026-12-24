-- | The first consumer of the LLM Generator: cloze dialogue exercises.
-- A cloze item blanks a particle/ending/vocabulary in a dialogue sentence;
-- this converts generated cloze exercises into drill prompts the existing
-- drill UI renders and grades. The blanked-out word must be a known card's
-- headword, so each item is keyed to that card and its SRS state is updated
-- when the item is answered. Particles/endings/unknown words (no matching
-- card) are skipped.
module Output.Domain.ClozeDrill
    ( clozeToPrompt
    , clozePrompts
    ) where

import Data.Maybe (mapMaybe)

import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.ExerciseContract (Exercise(..), PromptAnswer(..))
import Output.Domain.Types (ExerciseType(..), VocabularyCard(..))

-- | Convert a generated cloze exercise to a drill ExercisePrompt. The
-- blanked-out word (the cloze answer) must be the headword of the given
-- card; the prompt carries that card's vocabId, so answering the item
-- updates that card's SRS state. 'Nothing' for non-cloze exercises or when
-- the answer doesn't match the card's headword.
clozeToPrompt :: VocabularyCard -> Exercise -> Maybe ExercisePrompt
clozeToPrompt card (Cloze pa)
    | paAnswer pa == korean card = Just ExercisePrompt
        { epVocabId           = vocabId card
        , epExerciseType      = Writing   -- typed answer, graded by checkAnswer
        , epQuestion          = paPrompt pa   -- dialogue sentence with blank marker
        , epExpectedAnswer    = paAnswer pa
        , epHint              = paHint pa
        , epAlternatives      = []
        , epExampleSentences  = []
        , epExampleTranslations = []
        }
clozeToPrompt _ _ = Nothing

-- | Convert generated exercises to drill prompts, keeping only cloze items
-- whose blanked-out word is a known card's headword. Particles/endings and
-- unknown words (no matching card) and non-cloze exercises are skipped.
clozePrompts :: [VocabularyCard] -> [Exercise] -> [ExercisePrompt]
clozePrompts cards = mapMaybe convert
  where
    convert (Cloze pa) = case filter (\c -> korean c == paAnswer pa) cards of
        (c:_) -> clozeToPrompt c (Cloze pa)
        []    -> Nothing
    convert _ = Nothing