-- | Definition-recall drills: the prompt shows the card's Korean
-- definition (monolingual comprehensible input as the test) and the user
-- types the headword. Only offered for cards with a populated Korean
-- definition; cards without one are skipped gracefully.
module Output.Domain.DefinitionRecall
    ( definitionRecallPrompt
    , definitionRecallPrompts
    ) where

import Data.Maybe (mapMaybe)
import qualified Data.Text as T

import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.Types (ExerciseType(..), VocabularyCard(..))

-- | Build a definition-recall prompt from a card. 'Nothing' when the card
-- has no usable Korean definition — callers skip such cards gracefully.
definitionRecallPrompt :: VocabularyCard -> Maybe ExercisePrompt
definitionRecallPrompt card = do
    definition <- vcKoreanDefinition card
    if T.null (T.strip definition)
        then Nothing
        else Just ExercisePrompt
            { epVocabId = vocabId card
            , epExerciseType = DefinitionRecall
            , epQuestion = definition
            , epExpectedAnswer = korean card
            , epHint = Nothing
            , epAlternatives = []
            , epExampleSentences = exampleSentences card
            , epExampleTranslations = exampleTranslations card
            }

-- | Filter cards to those with a usable Korean definition and build
-- prompts. Cards without definitions are skipped, never crash.
definitionRecallPrompts :: [VocabularyCard] -> [ExercisePrompt]
definitionRecallPrompts = mapMaybe definitionRecallPrompt