{-# LANGUAGE OverloadedStrings #-}
module Output.Domain.RomanizationSpec (spec) where

import Test.Hspec (Spec, describe, it, shouldBe)
import Data.Text (Text)

import qualified Data.Text as T
import Output.Domain.Romanization (romanizeSyllable, romanizeWord, regenerateRomanization, replaceRomanizationValues, ensureRomanization)
import Output.Domain.Types (VocabularyCard(..), VocabularyId(..), WordClass(..), TOPIK_Level(..))

-- | Minimal card for testing 'regenerateRomanization': only the headword and
-- its (possibly wrong) romanization matter.
mkCard :: Text -> Text -> VocabularyCard
mkCard k r = VocabularyCard
    { vocabId = VocabularyId 1
    , wordClass = Noun
    , korean = k
    , romanization = r
    , english = []
    , topicLevel = One
    , exampleSentences = []
    , exampleTranslations = []
    , vcKoreanDefinition = Nothing
    , vcWordGrade = Nothing
    , vcPronunciation = Nothing
    }

spec :: Spec
spec = describe "Romanization" $ do

  describe "romanizeSyllable — initials" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeSyllable h `shouldBe` r)
      [ ("가","ga"), ("나","na"), ("다","da"), ("라","ra"), ("마","ma")
      , ("바","ba"), ("사","sa"), ("아","a"), ("자","ja"), ("차","cha")
      , ("카","ka"), ("타","ta"), ("파","pa"), ("하","ha")
      , ("까","kka"), ("빠","ppa"), ("싸","ssa"), ("짜","jja"), ("따","tta") ]

  describe "romanizeSyllable — vowels" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeSyllable h `shouldBe` r)
      [ ("아","a"), ("야","ya"), ("어","eo"), ("여","yeo"), ("요","yo")
      , ("우","u"), ("워","wo"), ("웨","we"), ("의","ui"), ("유","yu")
      , ("으","eu"), ("이","i"), ("과","gwa"), ("회","hoe"), ("퇴","toe") ]

  describe "romanizeSyllable — finals neutralize word-finally" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeSyllable h `shouldBe` r)
      [ ("악","ak"), ("안","an"), ("옷","ot"), ("업","eop"), ("림","rim")
      , ("알","al"), ("강","gang"), ("셋","set"), ("섯","seot") ]

  describe "romanizeWord — seed words that are correct RR" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeWord h `shouldBe` r)
      [ ("안녕하세요","annyeonghaseyo")
      , ("물","mul"), ("밥","bap"), ("학교","hakgyo"), ("친구","chingu")
      , ("가족","gajok"), ("책","chaek"), ("먹다","meokda"), ("감사합니다","gamsahamnida") ]

  describe "romanizeWord — resyllabification (final + ㅇ-initial)" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeWord h `shouldBe` r)
      [ ("문어","muneo")        -- ㄴ resyllabifies: 문+어 -> [무너]
      , ("오징어","ojingeo")    -- ㅇ final -> ng, no resyllab
      , ("계란말이","gyeranmari") -- ㄹ resyllabifies as r
      , ("영양","yeongyang")    -- ㅇ final -> ng
      , ("한국어","hangugeo")   -- 국 ㄱ final resyllabifies to 어
      , ("한국","hanguk") ]     -- word-final ㄱ -> k

  describe "romanizeWord — nasal assimilation (ㄱ/ㄷ/ㅂ + ㄴ/ㅁ)" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeWord h `shouldBe` r)
      [ ("감사합니다","gamsahamnida")  -- 합+니 -> [함니] (ㅂ->m)
      , ("국물","gungmul") ]           -- 국 ㄱ + 물 ㅁ -> [궁물] (ㄱ->ng)

  describe "romanizeWord ㅎ-assimilation (ㅎ + ㄱ/ㄷ/ㅂ/ㅈ)" $ do
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeWord h `shouldBe` r)
      [ ("좋다","jota")     -- 좋 ㅎ + 다 ㄷ -> [조타]
      , ("좋고","joko")     -- 좋 ㅎ + 고 ㄱ -> [조코]
      , ("놓다","nota")     -- 놓 ㅎ + 다 ㄷ -> [노타]
      , ("낳지","nachi")    -- 낳 ㅎ + 지 ㅈ -> [나치]
      , ("잡혀","japyeo") ] -- 잡 ㅂ + 혀 ㅎ -> [자퍼]

  describe "romanizeWord — seed words that are WRONG (correct RR differs)" $ do
    -- These document that the module produces correct RR, not the seed's errors.
    mapM_ (\(h, r) -> it (show h ++ " -> " ++ show r) $ romanizeWord h `shouldBe` r)
      [ ("고기","gogi")     -- seed says "godi" (wrong)
      , ("포도","podo")     -- seed says "popo" (wrong)
      , ("시장","sijang")   -- seed says "siyang" (wrong)
      , ("사과","sagwa")    -- seed says "saga" (wrong)
      , ("김치","gimchi")   -- seed says "kimchi" (non-RR)
      , ("빵","ppang") ]    -- seed says "pyang" (wrong)

  describe "romanizeWord — edge cases" $ do
    it "empty word -> empty" $ romanizeWord "" `shouldBe` ("" :: Text)
    it "non-Hangul passes through" $ romanizeWord "abc" `shouldBe` "abc"
    it "single syllable equals romanizeSyllable" $
      romanizeWord "한" `shouldBe` romanizeSyllable "한"

  describe "regenerateRomanization" $ do
    it "fixes a wrong seed romanization (고기: godi -> gogi)" $
      romanization (regenerateRomanization (mkCard "고기" "godi")) `shouldBe` ("gogi" :: Text)
    it "leaves a correct romanization unchanged (물: mul -> mul)" $
      romanization (regenerateRomanization (mkCard "물" "mul")) `shouldBe` ("mul" :: Text)
    it "fixes a compound-final word (닭고기: dakgodi -> dakgogi)" $
      romanization (regenerateRomanization (mkCard "닭고기" "dakgodi")) `shouldBe` ("dakgogi" :: Text)

  describe "ensureRomanization" $ do
    it "fills an empty romanization from the headword" $
      romanization (ensureRomanization (mkCard "물" "")) `shouldBe` ("mul" :: Text)

    it "leaves a non-empty romanization untouched, even if wrong" $
      romanization (ensureRomanization (mkCard "고기" "godi")) `shouldBe` ("godi" :: Text)

  describe "replaceRomanizationValues" $ do
    it "replaces the romanization value and counts the change" $ do
        let doc = T.unlines [ "[", "  {", "    \"romanization\": \"godi\"", "  }", "]" ]
            (out, n) = replaceRomanizationValues ["gogi"] doc
        n `shouldBe` (1 :: Int)
        out `shouldBe` T.unlines [ "[", "  {", "    \"romanization\": \"gogi\"", "  }", "]" ]

    it "reports 0 changes when the value already matches" $ do
        let doc = T.unlines [ "[", "  {", "    \"romanization\": \"gogi\"", "  }", "]" ]
            (out, n) = replaceRomanizationValues ["gogi"] doc
        n `shouldBe` (0 :: Int)
        out `shouldBe` doc

    it "preserves non-romanization lines and replaces positionally" $ do
        let doc = T.unlines
                [ "[", "    \"korean\": \"mul\",", "    \"romanization\": \"mul\"", "]" ]
            (out, n) = replaceRomanizationValues ["mul2"] doc
        n `shouldBe` (1 :: Int)
        out `shouldBe` T.unlines
                [ "[", "    \"korean\": \"mul\",", "    \"romanization\": \"mul2\"", "]" ]