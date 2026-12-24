{-# LANGUAGE DeriveFunctor #-}

-- | In-memory fakes for the service ports — the Domain-level analogue of
-- 'Output.Repository.Memory'. Usable in specs without network access.
module Output.Domain.FakeServices
    ( FakeDictStore(..)
    , newFakeDictStore
    , FakeDictionary(..)
    , runFakeDictionary
    , FakeGenerator(..)
    , runFakeGenerator
    ) where

import Control.Applicative ((<|>))
import Data.IORef (IORef, newIORef, modifyIORef')
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Output.Domain.ServicePorts
import Output.Domain.ExerciseContract (Exercise(..), PromptAnswer(..))
import Output.Domain.Types (VocabularyCard(..))

-- | State for the fake dictionary: a fixed lookup table plus a log of
-- looked-up headwords (mirrors MemoryRepository's IORef store).
data FakeDictStore = FakeDictStore
    { fdsTable :: Map Text [DictEntry]
    , fdsCalls :: IORef [Text]
    }

newFakeDictStore :: Map Text [DictEntry] -> IO FakeDictStore
newFakeDictStore table = FakeDictStore table <$> newIORef []

-- | In-memory 'DictionaryService'. Runs in the 'FakeDictionary' monad over
-- a 'FakeDictStore'; use 'runFakeDictionary' in specs.
newtype FakeDictionary a = FakeDictionary
    { unFakeDictionary :: FakeDictStore -> IO a }

instance Functor FakeDictionary where
    fmap f (FakeDictionary g) = FakeDictionary (fmap f . g)

instance Applicative FakeDictionary where
    pure x = FakeDictionary (const (pure x))
    FakeDictionary f <*> FakeDictionary a = FakeDictionary $ \store -> do
        fn <- f store
        val <- a store
        pure (fn val)

instance Monad FakeDictionary where
    FakeDictionary m >>= f = FakeDictionary $ \store ->
        m store >>= \v -> unFakeDictionary (f v) store

runFakeDictionary :: FakeDictionary a -> FakeDictStore -> IO a
runFakeDictionary = unFakeDictionary

instance DictionaryService FakeDictionary where
    dictLookup word = FakeDictionary $ \store -> do
        modifyIORef' (fdsCalls store) (word :)
        pure $ case Map.lookup word (fdsTable store) of
            Just entries -> Right entries
            Nothing      -> Left (DictionaryNotFound word)

    dictEnrichCard card = FakeDictionary $ \store ->
        pure $ case Map.lookup (korean card) (fdsTable store) >>= listToMaybe of
            Just entry -> card
                { vcKoreanDefinition = vcKoreanDefinition card <|> deDefinition entry
                , vcWordGrade        = vcWordGrade card        <|> deGrade entry
                , vcPronunciation    = vcPronunciation card    <|> dePronunciation entry
                }
            Nothing -> card

-- | In-memory 'GeneratorService': one translation exercise per seed word
-- (prompt = English gloss, answer = headword), capped at the seed count.
newtype FakeGenerator a = FakeGenerator
    { unFakeGenerator :: IO a }

instance Functor FakeGenerator where
    fmap f (FakeGenerator g) = FakeGenerator (fmap f g)

instance Applicative FakeGenerator where
    pure = FakeGenerator . pure
    FakeGenerator f <*> FakeGenerator a = FakeGenerator (f <*> a)

instance Monad FakeGenerator where
    FakeGenerator m >>= f = FakeGenerator (m >>= unFakeGenerator . f)

runFakeGenerator :: FakeGenerator a -> IO a
runFakeGenerator = unFakeGenerator

instance GeneratorService FakeGenerator where
    generateExercises seed = FakeGenerator $ pure $ case gsWords seed of
        [] -> Left GenerationNoWords
        ws -> Right $ take (gsCount seed)
            [ Translation (PromptAnswer gloss k Nothing)
            | VocabularyCard { korean = k, english = es } <- ws
            , let gloss = maybe k id (listToMaybe es)
            ]