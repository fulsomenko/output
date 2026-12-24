{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the hollow-card enrichment backfill: pure needsEnrichment /
-- fillMissing, and enrichFold exercised with an injected fake fetch (no
-- network).
module Output.Repository.EnrichWordsSpec (spec) where

import Test.Hspec
import Data.IORef (newIORef, readIORef, modifyIORef')
import Data.Text (Text)
import qualified Data.Text as T

import Output.Repository.EnrichWords
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )
import Output.Dict.Krdict (KrdictWord(..), KrdictSense(..), KrdictTranslation(..))

spec :: Spec
spec = do
    describe "needsEnrichment" $ do
        it "is True when the English gloss is missing" $
            needsEnrichment hollowCard `shouldBe` True

        it "is True when the Korean definition is missing" $
            needsEnrichment ((baseCard "나무") { english = ["tree"] }) `shouldBe` True

        it "is False when both gloss and definition are present" $
            needsEnrichment fullCard `shouldBe` False

        it "treats a blank Korean definition as missing" $
            needsEnrichment ((baseCard "나무") { english = ["tree"], vcKoreanDefinition = Just "  " })
                `shouldBe` True

    describe "fillMissing" $ do
        it "fills a missing gloss from KRDICT english translations" $
            vcEnglish (fillMissing hollowCard sampleKrdict) `shouldSatisfy` (elem "tree")

        it "fills a missing Korean definition" $
            vcKoreanDefinition (fillMissing hollowCard sampleKrdict) `shouldBe` Just "정의"

        it "preserves fields already present on the card" $ do
            let card = (baseCard "나무") { english = ["oak"], vcKoreanDefinition = Just "기존 정의" }
                filled = fillMissing card sampleKrdict
            english filled `shouldBe` ["oak"]
            vcKoreanDefinition filled `shouldBe` Just "기존 정의"

    describe "enrichFold (injected fetch)" $ do
        it "enriches a hollow card when fetch returns data" $ do
            outcomes <- enrichFold (const (pure (Right (Just sampleKrdict)))) [hollowCard]
            outcomes `shouldBe` [Enriched (fillMissing hollowCard sampleKrdict)]

        it "skips a hollow card when fetch returns Nothing" $ do
            outcomes <- enrichFold (const (pure (Right Nothing))) [hollowCard]
            outcomes `shouldBe` [SkippedEnrichment hollowCard]

        it "reports failure as a value when fetch errors (never fatal)" $ do
            outcomes <- enrichFold (const (pure (Left "boom"))) [hollowCard]
            outcomes `shouldBe` [EnrichmentFailed "boom" hollowCard]

        it "does not fetch for cards that are not hollow" $ do
            calls <- newIORef ([] :: [Text])
            outcomes <- enrichFold
                (\w -> do modifyIORef' calls (w :); pure (Right (Just sampleKrdict)))
                [fullCard]
            readIORef calls `shouldReturn` ([] :: [Text])
            outcomes `shouldBe` [SkippedEnrichment fullCard]

        it "outcomeCard returns the enriched card for Enriched" $
            outcomeCard (Enriched fullCard) `shouldBe` fullCard

  where
    baseCard k = VocabularyCard
        { vocabId             = VocabularyId 100001
        , wordClass           = Noun
        , korean              = k
        , romanization        = ""
        , english             = []
        , topicLevel          = One
        , exampleSentences    = []
        , exampleTranslations = []
        , vcKoreanDefinition  = Nothing
        , vcWordGrade         = Nothing
        , vcPronunciation     = Nothing
        }

    hollowCard = baseCard "나무"
    fullCard   = (baseCard "나무") { english = ["tree"], vcKoreanDefinition = Just "줄기" }

    sampleKrdict = KrdictWord
        { kwTargetCode    = 1
        , kwWord          = "나무"
        , kwPronunciation = "나무"
        , kwWordGrade     = "초급"
        , kwPos           = "명사"
        , kwLink          = "http://example.com"
        , kwSenses        = [ KrdictSense 1 "정의" [KrdictTranslation "영어" "tree" "a tree"] ]
        }

    -- local alias so the spec reads cleanly against record fields
    vcEnglish = english