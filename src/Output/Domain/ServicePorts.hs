{-# LANGUAGE DeriveGeneric #-}

-- | Pure service ports so adapters are pluggable and testable: the
-- Domain-level analogue of the Repository typeclass pattern. Adapters
-- (KRDICT today, Ollama later, in-memory fakes in specs) implement the
-- ports; call sites depend on the port, never on a concrete backend.
module Output.Domain.ServicePorts
    ( DictionaryError(..)
    , DictEntry(..)
    , DictionaryService(..)
    , GeneratorSeed(..)
    , GenerationError(..)
    , GeneratorService(..)
    ) where

import Data.Text (Text)
import GHC.Generics (Generic)

import Output.Domain.ExerciseContract (Exercise)
import Output.Domain.Types (VocabularyCard)

-- | Errors a dictionary backend can hit.
data DictionaryError
    = DictionaryNotFound Text      -- ^ the dictionary has no entry for the headword
    | DictionaryUnavailable Text   -- ^ transport, configuration, or parse failure
    deriving (Show, Eq)

-- | One dictionary entry for a headword — a domain-level projection of
-- whatever a backend (KRDICT today) returns.
data DictEntry = DictEntry
    { deHeadword      :: Text
    , deDefinition    :: Maybe Text   -- ^ verified Korean definition
    , deGrade         :: Maybe Text   -- ^ proficiency grade (초급/중급/고급)
    , dePronunciation :: Maybe Text   -- ^ Korean pronunciation
    , deTranslations  :: [Text]       -- ^ glosses in the learner's language
    } deriving (Show, Eq, Generic)

-- | Port: look up and enrich words. The monad is left open — IO today,
-- pure or test monads in specs. No IO constraint beyond the caller's monad.
class Monad m => DictionaryService m where
    -- | Look up a headword.
    dictLookup :: Text -> m (Either DictionaryError [DictEntry])

    -- | Fill missing enrichment fields on a card from the dictionary.
    -- Fields already set on the card are preserved; an unknown headword
    -- leaves the card unchanged.
    dictEnrichCard :: VocabularyCard -> m VocabularyCard

-- | What a generator should produce.
data GeneratorSeed = GeneratorSeed
    { gsWords :: [VocabularyCard]  -- ^ source vocabulary
    , gsCount :: Int               -- ^ maximum number of exercises
    } deriving (Show, Eq)

-- | Errors a generator backend can hit.
data GenerationError
    = GenerationNoWords             -- ^ the seed contained no words
    | GenerationBackend Text        -- ^ backend (e.g. Ollama) failure
    deriving (Show, Eq)

-- | Port: produce exercises from a seed spec. Exercises returned here must
-- satisfy the Exercise contract (parse/validate downstream — never
-- self-graded). The caller's monad is open.
class Monad m => GeneratorService m where
    generateExercises :: GeneratorSeed -> m (Either GenerationError [Exercise])