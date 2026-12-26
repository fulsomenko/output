{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | Pure core for importing a curated slice of the combined NIKL+TOPIK
-- wordlist (results.tsv) into 'VocabularyCard's. Parses a TSV line, curates
-- (keeps beginner rows with a real definition, strips homograph
-- disambiguators, dedupes by cleaned word), and maps each to a card with
-- derived romanization and a Korean definition from the source explanation.
--
-- English glosses are intentionally left empty (the source has none); they
-- arrive later via KRDICT enrichment on acquire, so imported cards start
-- "hollow" by design.
module Output.Domain.VocabImport
    ( ImportRow(..)
    , parseImportRow
    , cleanWord
    , wordClassFromPos
    , topicLevelFromTopik
    , toVocabularyCard
    , curateImportRows
    , importBaseId
    , encodeCardsPretty
    , renderCardsBlock
    , spliceCardsIntoArray
    ) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isDigit, isSpace)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import GHC.Generics (Generic)

import Output.Domain.Romanization (romanizeWord)
import Output.Domain.Types (VocabularyCard(..), WordClass(..), TOPIK_Level(..), VocabularyId(..))

-- | One parsed results.tsv line (header excluded).
data ImportRow = ImportRow
    { irRank        :: Text  -- ^ NIKL rank; empty for TOPIK-only words
    , irWord        :: Text  -- ^ Korean word; homographs carry a numeric suffix
    , irPos         :: Text  -- ^ part of speech (명사/동사/...)
    , irHanja       :: Text  -- ^ hanja, when present
    , irExplanation :: Text  -- ^ merged Korean definition/example phrase
    , irNiklLevel   :: Text  -- ^ NIKL grade A/B/C; empty when not in NIKL
    , irTopikLevel  :: Text  -- ^ TOPIK level 초급/중급; empty when not in TOPIK
    } deriving (Show, Eq, Generic)

-- | Parse a tab-separated results.tsv line into an 'ImportRow'. Tolerates a
-- trailing carriage return (the source file is CRLF). Returns 'Nothing' for a
-- line that is not exactly seven columns.
parseImportRow :: Text -> Maybe ImportRow
parseImportRow line =
    let fs = T.splitOn "\t" (T.replace "\r" "" line)
    in case fs of
        [rank, word, pos, hanja, expl, nikl, topik] ->
            Just (ImportRow rank word pos hanja expl nikl topik)
        _ -> Nothing

-- | Strip a trailing homograph disambiguator: "가격03" -> "가격". An all-digit
-- token reduces to empty (callers filter those out).
cleanWord :: Text -> Text
cleanWord t = T.reverse (T.dropWhile isDigit (T.reverse t))

-- | Map a Korean part-of-speech label to a 'WordClass'. Unrecognised labels
-- fall back to 'Unknown'.
wordClassFromPos :: Text -> WordClass
wordClassFromPos pos = case pos of
    "명사"   -> Noun
    "동사"   -> Verb
    "형용사" -> Adjective
    "부사"   -> Adverb
    "관형사" -> Determiner
    "감탄사" -> Interjection
    "조사"   -> Particle
    "접사"   -> BoundMorpheme
    _        -> Unknown

-- | Map a TOPIK level label to a 'TOPIK_Level'. Beginner (초급) and absent
-- levels map to 'One'; intermediate (중급) to 'Three'.
topicLevelFromTopik :: Text -> TOPIK_Level
topicLevelFromTopik t = case t of
    "중급" -> Three
    _      -> One

-- | Build a 'VocabularyCard' from a parsed row, assigning the given id.
-- Romanization is derived (never hand-written); the English gloss is left
-- empty so the card is enriched later.
toVocabularyCard :: Int -> ImportRow -> VocabularyCard
toVocabularyCard cardId row = VocabularyCard
    { vocabId             = VocabularyId cardId
    , wordClass           = wordClassFromPos (irPos row)
    , korean              = korean'
    , romanization        = romanizeWord korean'
    , english             = []
    , topicLevel          = topicLevelFromTopik (irTopikLevel row)
    , exampleSentences    = []
    , exampleTranslations = []
    , vcKoreanDefinition  = definition
    , vcWordGrade         = Nothing
    , vcPronunciation     = Nothing
    }
  where
    korean'    = cleanWord (irWord row)
    definition = if T.null (T.strip (irExplanation row))
                   then Nothing
                   else Just (irExplanation row)

-- | First vocabId used for imported cards. The seed pool occupies 1-193 and
-- KRDICT-learned words 100001+, so 1000+ is a safe, dedicated range.
importBaseId :: Int
importBaseId = 1000

-- | Curate parsed rows into (card, row) pairs: keep beginner rows with a
-- nonempty definition and a nonempty cleaned word, dedupe by cleaned word
-- (keeping the first), then assign sequential ids from 'importBaseId'.
curateImportRows :: [ImportRow] -> [(VocabularyCard, ImportRow)]
curateImportRows rows =
    zipWith (\i row -> (toVocabularyCard i row, row)) [importBaseId ..] deduped
  where
    eligible = filter keep rows
    deduped  = dedupByCleanedWord eligible
    keep r = irTopikLevel r == "초급"
              && not (T.null (T.strip (irExplanation r)))
              && not (T.null (cleanWord (irWord r)))

-- | Keep the first row per cleaned word, preserving order.
dedupByCleanedWord :: [ImportRow] -> [ImportRow]
dedupByCleanedWord = go Set.empty
  where
    go _ [] = []
    go seen (r:rs)
        | Set.member w seen = go seen rs
        | otherwise         = r : go (Set.insert w seen) rs
      where
        w = cleanWord (irWord r)

-- | Pretty-print a list of cards as a 2-space-indented JSON array, matching
-- the hand-curated seed file format. 'Data.Aeson.encodePretty' lives in the
-- separate aeson-pretty package (not a dependency), so this reproduces the
-- layout by hand: two spaces per level, one key per line, arrays of scalars
-- inline. Pure — the IO layer just writes the resulting ByteString.
encodeCardsPretty :: [VocabularyCard] -> BL.ByteString
encodeCardsPretty cards = TLE.encodeUtf8 (buildJson cards)

-- | Render cards as a 2-space-indented JSON array matching the seed files.
-- Every value goes through aeson 'encode' (so enums, ids and escaping are
-- correct) then decoded as UTF-8; assembled as lazy Text, encoded once at the end.
buildJson :: [VocabularyCard] -> TL.Text
buildJson []    = "[]"
buildJson cards = "[\n" <> TL.intercalate ",\n" (map cardJson cards) <> "\n]\n"

cardJson :: VocabularyCard -> TL.Text
cardJson c =
    "  {\n"
    <> TL.intercalate ",\n" (filter (not . TL.null) fields)
    <> "\n  }"
  where
    fields =
        [ kv "vocabId" (encode (vocabId c))
        , kv "wordClass" (encode (wordClass c))
        , kv "korean" (encode (korean c))
        , kv "romanization" (encode (romanization c))
        , arr "english" (english c)
        , kv "topicLevel" (encode (topicLevel c))
        , arr "exampleSentences" (exampleSentences c)
        , arr "exampleTranslations" (exampleTranslations c)
        , maybeKv "vcKoreanDefinition" (vcKoreanDefinition c)
        , maybeKv "vcWordGrade" (vcWordGrade c)
        , maybeKv "vcPronunciation" (vcPronunciation c)
        ]
    kv k v = "    \"" <> k <> "\": " <> TLE.decodeUtf8 v
    arr k xs =
        case xs of
            [] -> "    \"" <> k <> "\": []"
            _  -> "    \"" <> k <> "\": [" <> TL.intercalate ", " (map (TLE.decodeUtf8 . encode) xs) <> "]"
    maybeKv k mv = case mv of
        Nothing -> TL.empty
        Just v  -> "    \"" <> k <> "\": " <> TLE.decodeUtf8 (encode v)

-- | Render the imported cards as the pretty-printed body of a JSON array (no
-- surrounding brackets), matching the seed file's two-space indentation.
renderCardsBlock :: [VocabularyCard] -> TL.Text
renderCardsBlock [] = TL.empty
renderCardsBlock cards = TL.intercalate ",\n" (map cardJson cards)

-- | Splice pretty-printed cards into an existing JSON array's text without
-- re-serialising the existing (curated) elements. An empty or absent array
-- becomes a fresh array; otherwise the new cards are appended before the
-- closing bracket. Pure — the IO layer just writes the result.
spliceCardsIntoArray :: TL.Text -> [VocabularyCard] -> TL.Text
spliceCardsIntoArray existing [] = existing
spliceCardsIntoArray existing cards
    | TL.null (TL.strip existing) || TL.strip existing == "[]" =
        "[\n" <> renderCardsBlock cards <> "\n]\n"
    | TL.isSuffixOf "]" stripped =
        let body = TL.dropWhileEnd isSpace (TL.init stripped)
        in body <> ",\n" <> renderCardsBlock cards <> "\n]\n"
    | otherwise = existing
  where
    stripped = TL.dropWhileEnd isSpace existing