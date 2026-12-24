{-# LANGUAGE OverloadedStrings #-}

module Output.Domain.TypesSpec (spec) where

import Test.Hspec
import Data.Aeson (Value, encode, eitherDecode, object, (.=))
-- eitherDecode is used for the byte-level roundtrip; parseEither for Value inputs
import qualified Data.Aeson.Types as AT
import qualified Data.Text as T

import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "VocabularyCard Aeson" $ do
        it "parses old-format JSON (without enrichment fields) with Nothing defaults" $ do
            case AT.parseEither AT.parseJSON oldFormatJson of
                Left err -> expectationFailure err
                Right card -> do
                    vcKoreanDefinition card `shouldBe` Nothing
                    vcWordGrade card `shouldBe` Nothing
                    vcPronunciation card `shouldBe` Nothing
                    -- pre-existing defaults must keep working
                    wordClass card `shouldBe` Noun
                    romanization card `shouldBe` ""

        it "parses explicit null enrichment fields as Nothing" $ do
            let json = object $
                    baseFields ++
                    [ "vcKoreanDefinition" .= (Nothing :: Maybe T.Text)
                    , "vcWordGrade"        .= (Nothing :: Maybe T.Text)
                    , "vcPronunciation"    .= (Nothing :: Maybe T.Text)
                    ] :: Value
            case AT.parseEither AT.parseJSON json of
                Left err -> expectationFailure err
                Right card -> do
                    vcKoreanDefinition card `shouldBe` Nothing
                    vcWordGrade card `shouldBe` Nothing
                    vcPronunciation card `shouldBe` Nothing

        it "roundtrips the enrichment fields through JSON" $ do
            let card = VocabularyCard
                    { vocabId             = VocabularyId 42
                    , wordClass           = Verb
                    , korean              = "먹다"
                    , romanization        = "meokda"
                    , english             = ["to eat"]
                    , topicLevel          = One
                    , exampleSentences    = ["나는 사과를 먹는다."]
                    , exampleTranslations = ["I eat an apple."]
                    , vcKoreanDefinition  = Just "음식이나 물을 입 안으로 넣었다가 뉘어 삼키는 행위"
                    , vcWordGrade         = Just "초급"
                    , vcPronunciation     = Just "먹따"
                    }
            case eitherDecode (encode card) of
                Left err -> expectationFailure err
                Right parsed -> parsed `shouldBe` card

  where
    baseFields =
        [ "vocabId" .= (1 :: Int)
        , "korean"  .= ("안녕하세요" :: T.Text)
        , "english" .= (["hello"] :: [T.Text])
        , "topicLevel" .= ("One" :: T.Text)
        ]

    oldFormatJson :: Value
    oldFormatJson = object baseFields