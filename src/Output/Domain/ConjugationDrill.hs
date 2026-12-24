{-# LANGUAGE OverloadedStrings #-}

-- | Conjugation drills: the Generator supplies a stem + tense (and
-- optionally policity) prompt plus an answer key; the user types the
-- conjugated form, graded by exact match. Checking is deterministic core
-- code — the LLM only supplies content. Each item is keyed to the lemma
-- card, so answering updates the lemma's SRS state.
--
-- Unlike cloze items, the typed answer is a conjugated form (e.g. 봤어),
-- not a headword, so the lemma association is supplied by the caller rather
-- than matched against card headwords.
module Output.Domain.ConjugationDrill
    ( conjugationQuestion
    , conjugationToPrompt
    , conjugationPrompts
    ) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.ExerciseContract
    ( Exercise(..), ConjugationExercise(..), Tense(..) )
import Output.Domain.Types (ExerciseType(..), VocabularyCard(..))

-- | Build the stem + tense question shown to the user; the user types the
-- conjugated form. Deterministic.
conjugationQuestion :: ConjugationExercise -> Text
conjugationQuestion ce =
    T.strip (ceStem ce) <> " (" <> tenseLabel (ceTense ce) <> ")"
  where
    tenseLabel Past    = "past"
    tenseLabel Present = "present"
    tenseLabel Future  = "future"

-- | Convert a generated conjugation exercise to a drill prompt. The question
-- is the stem + tense prompt; the expected answer is the conjugated form
-- (graded by exact match via checkAnswer). The prompt is keyed to the lemma
-- card's vocabId, so answering updates the lemma's SRS state. 'Nothing' for
-- non-conjugation exercises.
conjugationToPrompt :: VocabularyCard -> Exercise -> Maybe ExercisePrompt
conjugationToPrompt card (Conjugation ce) = Just ExercisePrompt
    { epVocabId           = vocabId card
    , epExerciseType      = Writing   -- typed answer, graded by checkAnswer
    , epQuestion          = conjugationQuestion ce
    , epExpectedAnswer    = ceAnswer ce
    , epHint              = ceHint ce
    , epAlternatives      = []
    , epExampleSentences  = []
    , epExampleTranslations = []
    }
conjugationToPrompt _ _ = Nothing

-- | Batch conversion: each exercise is paired with its lemma card (the
-- caller supplies the association, since a conjugated form does not match a
-- headword). Non-conjugation exercises are skipped.
conjugationPrompts :: [(VocabularyCard, Exercise)] -> [ExercisePrompt]
conjugationPrompts pairs = mapMaybe (\(card, ex) -> conjugationToPrompt card ex) pairs