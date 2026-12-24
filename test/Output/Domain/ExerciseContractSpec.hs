{-# LANGUAGE OverloadedStrings #-}
module Output.Domain.ExerciseContractSpec (spec) where

import Test.Hspec
import Data.Aeson (Value, encode, eitherDecode, toJSON, object, (.=))
import qualified Data.Text as T

import Output.Domain.ExerciseContract

spec :: Spec
spec = do
    describe "parseExerciseBatch" $ do
        it "parses a valid batch of each exercise kind" $ do
            let json = toJSON [ clozeJson, translationJson, conjugationJson, storyJson ] :: Value
            case parseExerciseBatch json of
                Left reason -> expectationFailure ("unexpected failure: " <> T.unpack reason)
                Right exs -> exs `shouldBe`
                    [ Cloze (PromptAnswer "나는 ___을 먹는다" "사과" (Just "과일"))
                    , Translation (PromptAnswer "apple" "사과" Nothing)
                    , Conjugation (ConjugationExercise "가" Past "갔" Nothing)
                    , Story (StoryExercise "식탁" "나는 사과를 먹는다.")
                    ]

        it "roundtrips exercises through JSON" $ do
            let exs = [ clozeJson, conjugationJson ] :: [Value]
            case eitherDecode (encode exs) of
                Left err -> expectationFailure ("decode failed: " <> err)
                Right parsed -> parsed `shouldBe`
                    [ Cloze (PromptAnswer "나는 ___을 먹는다" "사과" (Just "과일"))
                    , Conjugation (ConjugationExercise "가" Past "갔" Nothing)
                    ]

        it "rejects an unknown exercise type with an explicit reason" $ do
            let json = toJSON [ object [ "type" .= ("fill-in" :: T.Text) ] ] :: Value
            case parseExerciseBatch json of
                Left reason -> reason `shouldContainText` "unknown exercise type"
                Right _ -> expectationFailure "expected parse to fail"

        it "rejects a malformed exercise with a reason" $ do
            let json = toJSON [ object [ "type" .= ("cloze" :: T.Text) ] ] :: Value
            case parseExerciseBatch json of
                Left reason -> reason `shouldContainText` "cloze"
                Right _ -> expectationFailure "expected parse to fail"

        it "rejects non-object batch entries with a reason" $ do
            let json = toJSON ([42] :: [Int]) :: Value
            case parseExerciseBatch json of
                Left _ -> return ()
                Right _ -> expectationFailure "expected parse to fail"

    describe "validateExercise" $ do
        it "accepts a valid exercise with a Hangul answer" $
            validateExercise (Translation (PromptAnswer "apple" "사과" Nothing))
                `shouldBe` Right (Translation (PromptAnswer "apple" "사과" Nothing))

        it "rejects an empty answer" $
            case validateExercise (Cloze (PromptAnswer "___을 먹는다" "" Nothing)) of
                Left reason -> reason `shouldContainText` "empty"
                Right _ -> expectationFailure "expected validation to fail"

        it "rejects a non-Hangul answer" $
            case validateExercise (Cloze (PromptAnswer "___을 먹는다" "apple" Nothing)) of
                Left reason -> reason `shouldContainText` "non-Hangul"
                Right _ -> expectationFailure "expected validation to fail"

        it "rejects a conjugation with a non-Hangul answer" $
            case validateExercise (Conjugation (ConjugationExercise "ka" Past "ass" Nothing)) of
                Left _ -> return ()
                Right _ -> expectationFailure "expected validation to fail"

        it "rejects a story with an empty body" $
            case validateExercise (Story (StoryExercise "t" "")) of
                Left reason -> reason `shouldContainText` "empty"
                Right _ -> expectationFailure "expected validation to fail"

    describe "validateExerciseBatch" $ do
        it "accepts an empty batch" $
            validateExerciseBatch [] `shouldBe` Right ([] :: [Exercise])

        it "accepts a batch of exactly 10 exercises" $
            case validateExerciseBatch (replicate 10 validExercise) of
                Right exs -> length exs `shouldBe` 10
                Left reason -> expectationFailure ("unexpected failure: " <> T.unpack reason)

        it "rejects a batch of more than 10 exercises" $
            case validateExerciseBatch (replicate 11 validExercise) of
                Left reason -> reason `shouldContainText` "10"
                Right _ -> expectationFailure "expected batch to be rejected"

  where
    validExercise = Translation (PromptAnswer "apple" "사과" Nothing)

    clozeJson = object
        [ "type"   .= ("cloze" :: T.Text)
        , "prompt" .= ("나는 ___을 먹는다" :: T.Text)
        , "answer" .= ("사과" :: T.Text)
        , "hint"   .= ("과일" :: T.Text)
        ]

    translationJson = object
        [ "type"   .= ("translation" :: T.Text)
        , "prompt" .= ("apple" :: T.Text)
        , "answer" .= ("사과" :: T.Text)
        ]

    conjugationJson = object
        [ "type"   .= ("conjugation" :: T.Text)
        , "stem"   .= ("가" :: T.Text)
        , "form"   .= ("past" :: T.Text)
        , "answer" .= ("갔" :: T.Text)
        ]

    storyJson = object
        [ "type"  .= ("story" :: T.Text)
        , "title" .= ("식탁" :: T.Text)
        , "body"  .= ("나는 사과를 먹는다." :: T.Text)
        ]

shouldContainText :: T.Text -> T.Text -> Expectation
shouldContainText haystack needle =
    if needle `T.isInfixOf` haystack
        then return ()
        else expectationFailure ("expected reason to contain '" <> T.unpack needle
                                 <> "', got: " <> T.unpack haystack)