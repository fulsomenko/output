{-# LANGUAGE OverloadedStrings #-}

-- | Revised Romanization of Korean (RR), per the National Institute of Korean
-- Language standard (Wikipedia: \"Revised Romanization of Korean\").
--
-- Pure, offline. Two entry points:
--
-- * 'romanizeSyllable' romanizes a single composed Hangul syllable in
--   isolation (the final consonant neutralizes word-finally).
-- * 'romanizeWord' romanizes a whole word, applying the phonological rules RR
--   reflects: final-consonant neutralization, resyllabification before an
--   ㅇ-initial syllable, nasal assimilation, and ㅎ-assimilation.
--
-- Non-Hangul characters (spaces, punctuation, latin) pass through unchanged and
-- break resyllabification (they are word boundaries).
module Output.Domain.Romanization
    ( romanizeSyllable
    , romanizeWord
    , regenerateRomanization
    , replaceRomanizationValues
    , needsRomanization
    , ensureRomanization
    ) where

import Data.Char (ord)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as M

import Output.Domain.Types (VocabularyCard(..))

-- | Romanize a single composed Hangul syllable (U+AC00..U+D7A3) in isolation.
-- The final consonant (batchim) neutralizes to its word-final value. Non-Hangul
-- input is returned unchanged.
romanizeSyllable :: Text -> Text
romanizeSyllable t = case T.unpack t of
    [c] | isSyllable c -> T.pack (syllableRR c)
    _                  -> t

-- | Romanize a whole word. The text is split into runs of composed Hangul
-- syllables; each run is romanized with the phonological rules RR reflects (see
-- module header). Non-Hangul characters pass through unchanged.
romanizeWord :: Text -> Text
romanizeWord = T.pack . flushRun [] . T.unpack
  where
    -- Accumulate a run of syllables; a non-syllable flushes the run and passes
    -- through, so resyllabification never crosses a word boundary.
    flushRun :: String -> String -> String
    flushRun buf [] = romanizeRun buf
    flushRun buf (c:cs)
        | isSyllable c = flushRun (c:buf) cs
        | otherwise    = romanizeRun buf ++ (c : flushRun [] cs)

    romanizeRun :: String -> String
    romanizeRun buf = romanizeDecomposed (map decompose (reverse buf))

-- | Is @c@ a precomposed Hangul syllable?
isSyllable :: Char -> Bool
isSyllable c = ord c >= 0xAC00 && ord c <= 0xD7A3

-- ---------------------------------------------------------------------------
-- Jamo tables (index -> character), matching Output.Domain.Jamo ordering.
-- ---------------------------------------------------------------------------

initials :: String
initials = "ㄱㄲㄴㄷㄸㄹㅁㅂㅃㅅㅆㅇㅈㅉㅊㅋㅌㅍㅎ"

medials :: String
medials = "ㅏㅐㅑㅒㅓㅔㅕㅖㅗㅘㅙㅚㅛㅜㅝㅞㅟㅠㅡㅢㅣ"

finals :: String
finals = " ㄱㄲㄳㄴㄵㄶㄷㄹㄺㄻㄼㄽㄾㄿㅀㅁㅂㅄㅅㅆㅇㅈㅊㅋㅌㅍㅎ"

-- | Total index into a string; returns ' ' (space) past the end. For valid
-- syllables the index is always in range, so the fallback never fires.
idxAt :: String -> Int -> Char
idxAt xs i = case drop i xs of
    (x:_) -> x
    []    -> ' '

-- | Decompose a composed syllable into (initial, medial, final) characters.
-- The final is @' '@ (space) when there is no batchim.
decompose :: Char -> (Char, Char, Char)
decompose c
    | not (isSyllable c) = (' ', ' ', ' ')
    | otherwise =
        let n   = ord c - 0xAC00
            ini = idxAt initials (n `div` 588)
            med = idxAt medials ((n `mod` 588) `div` 28)
            fin = idxAt finals   (n `mod` 28)
        in (ini, med, fin)

-- ---------------------------------------------------------------------------
-- Romanization tables
-- ---------------------------------------------------------------------------

-- | Initial consonant -> romanization. ㅇ (silent initial) maps to "".
initialRR :: M.Map Char String
initialRR = M.fromList
    [ ('ㄱ',"g"), ('ㄲ',"kk"), ('ㄴ',"n"), ('ㄷ',"d"), ('ㄸ',"tt")
    , ('ㄹ',"r"), ('ㅁ',"m"), ('ㅂ',"b"), ('ㅃ',"pp"), ('ㅅ',"s")
    , ('ㅆ',"ss"), ('ㅇ',""), ('ㅈ',"j"), ('ㅉ',"jj"), ('ㅊ',"ch")
    , ('ㅋ',"k"), ('ㅌ',"t"), ('ㅍ',"p"), ('ㅎ',"h") ]

-- | Vowel (medial) -> romanization.
vowelRR :: M.Map Char String
vowelRR = M.fromList
    [ ('ㅏ',"a"), ('ㅐ',"ae"), ('ㅑ',"ya"), ('ㅒ',"yae"), ('ㅓ',"eo")
    , ('ㅔ',"e"), ('ㅕ',"yeo"), ('ㅖ',"ye"), ('ㅗ',"o"), ('ㅘ',"wa")
    , ('ㅙ',"wae"), ('ㅚ',"oe"), ('ㅛ',"yo"), ('ㅜ',"u"), ('ㅝ',"wo")
    , ('ㅞ',"we"), ('ㅟ',"wi"), ('ㅠ',"yu"), ('ㅡ',"eu"), ('ㅢ',"ui")
    , ('ㅣ',"i") ]

-- | Final consonant (batchim) -> word-final romanization. The seven surviving
-- values are k, n, t, l, m, p, ng. Compound finals neutralize to their dominant
-- sound.
finalRR :: M.Map Char String
finalRR = M.fromList
    [ ('ㄱ',"k"), ('ㄲ',"k"), ('ㄳ',"k"), ('ㄴ',"n"), ('ㄵ',"n"), ('ㄶ',"n")
    , ('ㄷ',"t"), ('ㄹ',"l"), ('ㄺ',"k"), ('ㄻ',"l"), ('ㄼ',"p"), ('ㄽ',"l")
    , ('ㄾ',"l"), ('ㄿ',"p"), ('ㅀ',"l"), ('ㅁ',"m"), ('ㅂ',"p"), ('ㅄ',"p")
    , ('ㅅ',"t"), ('ㅆ',"t"), ('ㅇ',"ng"), ('ㅈ',"t"), ('ㅊ',"t"), ('ㅋ',"k")
    , ('ㅌ',"t"), ('ㅍ',"p"), ('ㅎ',"t") ]

-- | Nasal assimilation: a final ㄱ\/ㄷ\/ㅂ before ㄴ\/ㅁ becomes a nasal.
nasalAssim :: M.Map Char String
nasalAssim = M.fromList
    [ ('ㄱ',"ng"), ('ㄲ',"ng"), ('ㄳ',"ng"), ('ㄺ',"ng")
    , ('ㄷ',"n"), ('ㅂ',"m"), ('ㅍ',"m"), ('ㅄ',"m") ]

-- | Look up a char in a map, falling back to "" (total, no partiality).
lookupOr :: String -> M.Map Char String -> Char -> String
lookupOr def m k = M.findWithDefault def k m

-- | Romanize one composed syllable in isolation (final neutralizes).
syllableRR :: Char -> String
syllableRR c
    | not (isSyllable c) = []
    | otherwise =
        let (ini, med, fin) = decompose c
        in lookupOr "" initialRR ini
           ++ lookupOr "" vowelRR med
           ++ (if fin == ' ' then "" else lookupOr "" finalRR fin)

-- ---------------------------------------------------------------------------
-- Word-level romanization with phonological rules
-- ---------------------------------------------------------------------------

-- | Consonants that trigger ㅎ-assimilation when adjacent to ㅎ.
haPartners :: String
haPartners = "ㄱㄲㄷㄸㅂㅃㅈㅉ"

-- | The aspirated consonant produced when ㄱ\/ㄷ\/ㅂ\/ㅈ is adjacent to ㅎ.
aspChar :: Char -> Char
aspChar 'ㄱ' = 'ㅋ'; aspChar 'ㄲ' = 'ㅋ'
aspChar 'ㄷ' = 'ㅌ'; aspChar 'ㄸ' = 'ㅌ'
aspChar 'ㅂ' = 'ㅍ'; aspChar 'ㅃ' = 'ㅍ'
aspChar 'ㅈ' = 'ㅊ'; aspChar 'ㅉ' = 'ㅊ'
aspChar c    = c

-- | Does ㅎ-assimilation apply between a final @f@ and a next initial @ni@?
haRule :: Char -> Char -> Bool
haRule f ni
    | f == 'ㅎ'  = ni `elem` haPartners
    | ni == 'ㅎ' = f `elem` haPartners
    | otherwise  = False

-- | The aspirated initial the next syllable takes under ㅎ-assimilation: the
-- partner is whichever of @f@\/@ni@ is not ㅎ.
haAspChar :: Char -> Char -> Char
haAspChar f ni
    | f == 'ㅎ'  = aspChar ni
    | otherwise = aspChar f

-- | Romanize a decomposed syllable list, applying resyllabification, nasal and
-- ㅎ-assimilation across syllable boundaries.
--
-- For a final @f@ followed by a syllable with initial @ni@:
--
-- 1. ㅎ-assimilation: @f@\/@ni@ is ㅎ adjacent to ㄱ\/ㄷ\/ㅂ\/ㅈ -> the partner
--    aspirates (ㅋ\/ㅌ\/ㅍ\/ㅊ) and becomes the next syllable's initial; the
--    current final drops.
-- 2. ㅇ final: always neutralizes to \"ng\" (never resyllabifies or assimilates).
-- 3. Resyllabification: @ni@ is ㅇ (and @f@ \/= ㅇ) -> @f@ moves to the next
--    syllable as a plain initial (g\/d\/b\/r\/n\/m\/s...).
-- 4. Nasal assimilation: @ni@ is ㄴ\/ㅁ and @f@ is ㄱ\/ㄷ\/ㅂ -> @f@ becomes a
--    nasal (ng\/n\/m).
-- 5. Otherwise the final neutralizes to its word-final value.
romanizeDecomposed :: [(Char, Char, Char)] -> String
romanizeDecomposed = go Nothing
  where
    go _ [] = []
    go override ((ini, med, fin) : rest) =
        let effIni = fromMaybe ini override
            base = lookupOr "" initialRR effIni ++ lookupOr "" vowelRR med
            (finOut, nextOverride) = case rest of
                [] -> (finalOut fin, Nothing)
                ((ni, _, _) : _)
                    | fin == ' '    -> ("", Nothing)
                    | fin == 'ㅇ'   -> (lookupOr "" finalRR 'ㅇ', Nothing)
                    | haRule fin ni -> ("", Just (haAspChar fin ni))
                    | ni == 'ㅇ'    -> ("", Just fin)
                    | ni `elem` ("ㄴㅁ" :: String), Just r <- M.lookup fin nasalAssim -> (r, Nothing)
                    | otherwise     -> (lookupOr "" finalRR fin, Nothing)
        in base ++ finOut ++ go nextOverride rest

    finalOut :: Char -> String
    finalOut fin
        | fin == ' ' = ""
        | otherwise  = lookupOr "" finalRR fin

-- | Replace a card's romanization with the correct Revised Romanization of its
-- Korean headword. Used to regenerate the seed vocabulary, whose romanization
-- fields are ~45% wrong (the seed data predates correct RR).
regenerateRomanization :: VocabularyCard -> VocabularyCard
regenerateRomanization card = card { romanization = romanizeWord (korean card) }

-- | Whether a card's romanization is missing (empty or whitespace only).
needsRomanization :: VocabularyCard -> Bool
needsRomanization card = T.null (T.strip (romanization card))

-- | Fill a card's romanization when it is missing, deriving it from the
-- headword. A non-empty value is preserved as-is even if wrong — use
-- 'regenerateRomanization' to correct those. Used when acquired words and
-- legacy saves enter the pool without a romanization.
ensureRomanization :: VocabularyCard -> VocabularyCard
ensureRomanization card
    | needsRomanization card = card { romanization = romanizeWord (korean card) }
    | otherwise              = card

-- | Rewrite the romanization field of every vocab card in a pretty-printed
-- JSON array, positionally: the i-th card's value is replaced with the i-th
-- input. Every other byte is preserved, so the curated seed formatting
-- survives. Returns the rewritten document and how many values actually
-- changed. Used by the seed-regeneration migration.
replaceRomanizationValues :: [Text] -> Text -> (Text, Int)
replaceRomanizationValues newRoms raw =
    let (outLines, n) = go newRoms (T.lines raw)
    in (T.unlines outLines, n)
  where
    romKey = "\"romanization\": \""
    go [] ls = (ls, 0)
    go _ [] = ([], 0)
    go (r:rs) (l:ls)
        | romKey `T.isInfixOf` l =
            let newLine   = setValue l r
                (rest, n) = go rs ls
            in (newLine : rest, if newLine /= l then n + 1 else n)
        | otherwise =
            let (rest, n) = go (r:rs) ls
            in (l : rest, n)
    setValue line newR =
        let (before, after) = T.breakOn romKey line
            (_, suffix) = T.break (== '"') (T.drop (T.length romKey) after)
        in before <> romKey <> newR <> suffix