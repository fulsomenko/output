{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the pure vocab-import core: TSV row parsing (CRLF-tolerant),
-- homograph-suffix stripping, POS -> WordClass mapping, TOPIK level mapping,
-- row -> VocabularyCard mapping (derived romanization, hollow English), and
-- curation (beginner-only, deduped by cleaned word).
module Output.Domain.VocabImportSpec (spec) where

import Test.Hspec
import Data.Aeson (eitherDecode)
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE

import Output.Domain.VocabImport
import Output.Domain.Types

spec :: Spec
spec = do
    describe "parseImportRow" $ do
        it "parses a well-formed 7-column line" $
            parseImportRow "1195\t가게\t명사\t\t에 가다\tA\t초급"
                `shouldBe` Just (ImportRow "1195" "가게" "명사" "" "에 가다" "A" "초급")

        it "tolerates a trailing carriage return (CRLF source)" $
            parseImportRow "1195\t가게\t명사\t\t에 가다\tA\t초급\r"
                `shouldBe` Just (ImportRow "1195" "가게" "명사" "" "에 가다" "A" "초급")

        it "rejects a line that is not 7 columns" $
            parseImportRow "too\tfew\tcolumns" `shouldBe` Nothing

    describe "cleanWord" $ do
        it "strips a trailing homograph disambiguator" $
            cleanWord "가격03" `shouldBe` "가격"

        it "leaves a word without digits unchanged" $
            cleanWord "가게" `shouldBe` "가게"

        it "reduces an all-digit token to empty" $
            cleanWord "03" `shouldBe` ""

    describe "wordClassFromPos" $ do
        it "maps the common parts of speech" $ do
            wordClassFromPos "명사"   `shouldBe` Noun
            wordClassFromPos "동사"   `shouldBe` Verb
            wordClassFromPos "형용사" `shouldBe` Adjective
            wordClassFromPos "부사"   `shouldBe` Adverb
            wordClassFromPos "관형사" `shouldBe` Determiner
            wordClassFromPos "감탄사" `shouldBe` Interjection
            wordClassFromPos "조사"   `shouldBe` Particle
            wordClassFromPos "접사"   `shouldBe` BoundMorpheme

        it "falls back to Unknown for an unmapped POS" $
            wordClassFromPos "수사" `shouldBe` Unknown

    describe "topicLevelFromTopik" $ do
        it "maps beginner (초급) to One" $
            topicLevelFromTopik "초급" `shouldBe` One

        it "maps intermediate (중급) to Three" $
            topicLevelFromTopik "중급" `shouldBe` Three

        it "defaults to One when the TOPIK level is absent" $
            topicLevelFromTopik "" `shouldBe` One

    describe "toVocabularyCard" $ do
        let row = ImportRow "1195" "가게03" "명사" "" "에 가다" "A" "초급"
        it "assigns the given id, strips the suffix, and derives romanization" $
            vocabId (toVocabularyCard 1000 row) `shouldBe` VocabularyId 1000
        it "cleans the homograph suffix from the headword" $
            korean (toVocabularyCard 1000 row) `shouldBe` "가게"
        it "leaves the English gloss empty (hollow, enriched later)" $
            english (toVocabularyCard 1000 row) `shouldBe` []
        it "carries the source explanation as the Korean definition" $
            vcKoreanDefinition (toVocabularyCard 1000 row) `shouldBe` Just "에 가다"
        it "maps the part of speech to a word class" $
            wordClass (toVocabularyCard 1000 row) `shouldBe` Noun
        it "maps the TOPIK level" $
            topicLevel (toVocabularyCard 1000 row) `shouldBe` One

    describe "curateImportRows" $ do
        let rows =
                [ ImportRow "" "-가13" "접사" "" "전문가" "" "중급"   -- not 초급 -> excluded
                , ImportRow "1" "가게03" "명사" "" "에 가다" "A" "초급"  -- kept (first for "가게")
                , ImportRow "2" "가게04" "명사" "" "다른 뜻" "B" "초급"  -- dup cleaned word -> excluded
                , ImportRow "3" "价格03" "명사" "" "" "A" "초급"        -- empty explanation -> excluded
                , ImportRow "4" "가다01" "동사" "" "학교에" "A" "초급"  -- kept
                ]
        it "keeps beginner rows with a nonempty explanation, deduped by cleaned word" $
            map (irWord . snd) (curateImportRows rows) `shouldBe` ["가게03", "가다01"]

        it "assigns sequential ids from the base" $
            map (vocabId . fst) (curateImportRows rows) `shouldBe` [VocabularyId 1000, VocabularyId 1001]

    describe "encodeCardsPretty" $ do
        let card = toVocabularyCard 1000 (ImportRow "1" "가게03" "명사" "" "에 가다" "A" "초급")
            out  = BLC.unpack (encodeCardsPretty [card])
        it "round-trips through aeson decode to the original card" $
            (eitherDecode (encodeCardsPretty [card]) :: Either String [VocabularyCard])
                `shouldBe` Right [card]
        it "emits a 2-space-indented array header" $
            take 6 out `shouldBe` "[\n  {\n"
        it "encodes the vocabId as a bare number" $
            out `shouldContain` "\"vocabId\": 1000,"
        it "encodes an empty english array inline" $
            out `shouldContain` "\"english\": [],"
        it "omits absent Maybe fields entirely" $
            out `shouldNotContain` "vcWordGrade"

    describe "renderCardsBlock" $ do
        let card = toVocabularyCard 1000 (ImportRow "1" "가게03" "명사" "" "에 가다" "A" "초급")
        it "is empty for no cards" $
            TL.null (renderCardsBlock []) `shouldBe` True
        it "renders a card body starting with the two-space brace" $
            TL.unpack (renderCardsBlock [card]) `shouldStartWith` "  {\n"
        it "joins multiple cards with a comma separator" $
            TL.unpack (renderCardsBlock [card, card]) `shouldContain` "  },\n  {\n"

    describe "spliceCardsIntoArray" $ do
        let seedCard = toVocabularyCard 1 (ImportRow "1" "나01" "명사" "" "身体" "A" "초급")
            newCard  = toVocabularyCard 1000 (ImportRow "2" "가게03" "명사" "" "에 가다" "A" "초급")
            existing = TLE.decodeUtf8 (encodeCardsPretty [seedCard])
            spliced  = spliceCardsIntoArray existing [newCard]
        it "leaves the text unchanged for an empty card list" $
            spliceCardsIntoArray existing [] `shouldBe` existing
        it "creates a fresh array when the existing array is empty" $
            TL.unpack (spliceCardsIntoArray "[]\n" [newCard]) `shouldContain` "\"vocabId\": 1000"
        it "preserves the existing curated text verbatim" $
            TL.unpack spliced `shouldContain` "\"vocabId\": 1,"
        it "decodes to the existing cards followed by the new ones" $
            (eitherDecode (TLE.encodeUtf8 spliced) :: Either String [VocabularyCard])
                `shouldBe` Right [seedCard, newCard]
