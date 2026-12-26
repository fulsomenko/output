{-# LANGUAGE OverloadedStrings #-}

-- | Shared learned-word persistence: dedup by Korean headword, ID assignment,
-- and file writing — used by both save paths (KRDICT lookup and LLM
-- extraction). Lives here, outside both 'Output.Dict.Krdict' and
-- 'Output.Repository.Json', so neither depends on the other.
module Output.Repository.LearnedWords
    ( saveLearnedWord
    , saveKrdictWord
    , saveKrdictWordWithExample
    , saveLearnedCardRaw
    , insertLearnedCard
    , extractedToCard
    , newExtractedWords
    ) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing)

import Output.Domain.Types
    ( TOPIK_Level
    , VocabularyCard(..)
    , VocabularyId(..)
    )
import Output.Dict.Krdict (KrdictWord, buildCard, enrichCardWith)
import Output.Domain.Romanization (romanizeWord)
import Output.Domain.StoryHighlight (withStoryExample)
import Output.LLM.Extractor (ExtractedWord(..))
import Output.Repository.Json (loadLearnedWords)

-- | Filter extracted words against the existing pool (by Korean headword),
-- returning only words not already present, deduped within the batch. Pure —
-- the caller uses this to skip redundant KRDICT enrichment and state writes
-- for words already learned (no duplicate saves across turns).
newExtractedWords :: [VocabularyCard] -> [ExtractedWord] -> [ExtractedWord]
newExtractedWords pool extracted =
    filter (\ew -> ewKorean ew `notElem` poolNames) (dedupBatch extracted)
  where
    poolNames = map korean pool
    dedupBatch = go []
    go _ [] = []
    go seen (ew:rest)
        | ewKorean ew `elem` seen = go seen rest
        | otherwise               = ew : go (ewKorean ew : seen) rest

-- | Pure dedup and ID assignment: give the card one more than the highest
-- existing learned-word ID (floor 100000, so learned words start at 100001)
-- and append it — unless its Korean headword is already present.
insertLearnedCard :: [VocabularyCard] -> VocabularyCard -> Maybe (VocabularyCard, [VocabularyCard])
insertLearnedCard existing card
    | korean card `elem` map korean existing = Nothing
    | otherwise =
        let existingIds = map (\c -> let VocabularyId n = vocabId c in n) existing
            maxId  = foldr max 100000 existingIds
            nextId = VocabularyId (maxId + 1)
            placed = card { vocabId = nextId }
        in Just (placed, existing ++ [placed])

-- | Load, dedup and persist one learned card. Returns 'Nothing' when the
-- headword is already present.
saveLearnedCardRaw :: VocabularyCard -> IO (Maybe VocabularyCard)
saveLearnedCardRaw card = do
    existing <- loadLearnedWords
    case insertLearnedCard existing card of
        Nothing -> pure Nothing
        Just (newCard, updated) -> do
            createDirectoryIfMissing True "data/user-data"
            BL.writeFile "data/user-data/learned-words.json" (encode updated)
            pure (Just newCard)

-- | Pure card construction from an LLM-extracted word. Romanization is stamped
-- from the headword (Revised Romanization); the KRDICT-side enrichment fields
-- stay Nothing and 'enrichCardWith' fills them when available. The ID is
-- a placeholder — 'insertLearnedCard' assigns the real one.
extractedToCard :: VocabularyId -> TOPIK_Level -> ExtractedWord -> VocabularyCard
extractedToCard vid level ew = VocabularyCard
    { vocabId             = vid
    , wordClass           = ewWordClass ew
    , korean              = ewKorean ew
    , romanization        = romanizeWord (ewKorean ew)
    , english             = [ewTranslation ew]
    , topicLevel          = level
    , exampleSentences    = maybe [] (:[]) (ewExample ew)
    , exampleTranslations = []
    , vcKoreanDefinition  = Nothing
    , vcWordGrade         = Nothing
    , vcPronunciation     = Nothing
    }

-- | Save a word extracted from an LLM lesson, enriched from KRDICT when a
-- word entry is available (sparse/absent entries leave fields Nothing).
saveLearnedWord :: TOPIK_Level -> ExtractedWord -> Maybe KrdictWord -> IO (Maybe VocabularyCard)
saveLearnedWord level ew mkw =
    saveLearnedCardRaw (enrichCardWith mkw (extractedToCard (VocabularyId 0) level ew))

-- | Merge a KRDICT word into the learned-word store. Dedup by Korean
-- headword and ID assignment are shared with 'saveLearnedWord'.
--
-- Returns 'Nothing' if the word is already present, or 'Just' the freshly
-- saved (enriched) card.
saveKrdictWord :: TOPIK_Level -> KrdictWord -> IO (Maybe VocabularyCard)
saveKrdictWord level w =
    -- buildCard's ID is a placeholder; saveLearnedCardRaw assigns the real one.
    saveLearnedCardRaw (buildCard (VocabularyId 0) level w)

-- | Like 'saveKrdictWord', but attaches a story sentence as the card's
-- example sentence (OUT-35: inline save from the story screen).
saveKrdictWordWithExample :: TOPIK_Level -> Maybe Text -> KrdictWord -> IO (Maybe VocabularyCard)
saveKrdictWordWithExample level mkExample w =
    let card = buildCard (VocabularyId 0) level w
        card' = maybe card (\ex -> withStoryExample ex card) mkExample
    in saveLearnedCardRaw card'