{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Grammar pattern cards: grammar belongs in the SRS pool too (noticing +
-- spaced encounter). A grammar card carries a pattern, an explanation, and
-- example sentences; review clozes the pattern inside one of its examples.
-- The TeachGrammar task emits structured patterns (parsed by
-- 'parseGrammarPatterns') instead of only chat prose.
module Output.Domain.GrammarCard
    ( GrammarCard(..)
    , grammarReviewPrompt
    , parseGrammarPatterns
    ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.Types (ExerciseType(..), VocabularyId(..))

-- | A grammar pattern card. The id shares the vocabulary ID space so the
-- card schedules and persists exactly like a vocabulary card.
data GrammarCard = GrammarCard
    { gcId          :: VocabularyId  -- ^ SRS key (same ID space as vocabulary)
    , gcPattern     :: Text          -- ^ the grammar pattern (e.g. 어디 가세요)
    , gcExplanation :: Text          -- ^ what it means / when to use it
    , gcExamples    :: [Text]        -- ^ example sentences (target: three)
    } deriving (Show, Eq, Generic)

instance FromJSON GrammarCard
instance ToJSON GrammarCard

-- | Build a cloze review prompt: an example sentence with the grammar pattern
-- blanked out; the user types the pattern (graded by exact match via
-- checkAnswer). The prompt is keyed to the card's id, so answering it updates
-- that card's SRS state. 'Nothing' when no example contains the pattern
-- (nothing to blank).
grammarReviewPrompt :: GrammarCard -> Maybe ExercisePrompt
grammarReviewPrompt gc =
    case [ ex | ex <- gcExamples gc, T.isInfixOf (gcPattern gc) ex ] of
        (ex:_) -> Just ExercisePrompt
            { epVocabId           = gcId gc
            , epExerciseType      = Writing   -- typed answer
            , epQuestion          = T.replace (gcPattern gc) "___" ex
            , epExpectedAnswer    = gcPattern gc
            , epHint              = Just (gcExplanation gc)
            , epAlternatives      = []
            , epExampleSentences  = gcExamples gc
            , epExampleTranslations = []
            }
        [] -> Nothing

-- | Parse structured grammar patterns from a TeachGrammar output block. Each
-- block looks like:
--
-- > PATTERN: 어디 가세요
-- > EXPLANATION: Polite way to ask where someone is going.
-- > EXAMPLE: 오늘 어디 가세요?
-- > EXAMPLE: 주말에 어디 가세요?
--
-- producing at least one card per well-formed block. IDs are placeholders
-- (VocabularyId 0); the save path assigns real ones, as with vocabulary.
parseGrammarPatterns :: Text -> [GrammarCard]
parseGrammarPatterns txt
    | T.null (T.strip txt) = []
    | otherwise = mapMaybe parseBlock blocks
  where
    blocks = filter (not . T.null . T.strip) $ T.splitOn "\n\n" (T.strip txt)
    parseBlock block =
        let ls    = map T.strip (T.lines block)
            field p = T.strip . T.drop (T.length p) <$>
                      listToMaybe (filter (T.isPrefixOf p) ls)
            examples = map (T.strip . T.drop (T.length "EXAMPLE:")) $
                       filter (T.isPrefixOf "EXAMPLE:") ls
        in case (field "PATTERN:", field "EXPLANATION:") of
            (Just pat, Just expl)
                | not (T.null pat), not (null examples) ->
                    Just GrammarCard
                        { gcId          = VocabularyId 0
                        , gcPattern     = pat
                        , gcExplanation = expl
                        , gcExamples    = examples
                        }
            _ -> Nothing