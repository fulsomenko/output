{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the LLM generator core: pure request assembly, parse-with-one-
-- retry over an injected model call (typed errors, never crash/drop), and
-- KRDICT-style verification filtering over an injected verify function.
module Output.LLM.GeneratorSpec (spec) where

import Test.Hspec
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime(..), fromGregorian, TimeOfDay(..))

import Output.LLM.Generator
import Output.Domain.ExerciseContract
    ( Exercise(..), PromptAnswer(..), ConjugationExercise(..), StoryExercise(..), Tense(..) )
import Output.Domain.StudentProfile (StudentProfile(..), SessionNote(..))
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "buildGenerationRequest" $ do
        it "seeds the user prompt with known-vocab headwords" $
            T.isInfixOf "나무" (grUser (buildGenerationRequest 3 [card "나무"] profile))
                `shouldBe` True

        it "includes the student's profile notes" $
            T.isInfixOf "struggled with numbers" (grUser (buildGenerationRequest 3 [card "나무"] profile))
                `shouldBe` True

        it "asks for JSON output in the system prompt" $
            T.isInfixOf "JSON" (grSystem (buildGenerationRequest 3 [card "나무"] profile))
                `shouldBe` True

    describe "parseWithRetry (injected model call)" $ do
        it "parses a valid batch on the first call" $ do
            calls <- newIORef (0 :: Int)
            result <- parseWithRetry (countingCall calls) request
            readIORef calls `shouldReturn` 1
            result `shouldBe` Right [Translation (PromptAnswer "tree" "나무" Nothing)]

        it "retries once and succeeds when the first response is malformed" $ do
            calls <- newIORef (0 :: Int)
            result <- parseWithRetry (sequencedCall [malformedJson, validJson] calls) request
            readIORef calls `shouldReturn` 2
            result `shouldBe` Right [Translation (PromptAnswer "tree" "나무" Nothing)]

        it "returns GenerationMalformed when both attempts are malformed" $ do
            result <- parseWithRetry (\_ _ -> pure (Right malformedJson)) request
            case result of
                Left GenerationMalformed{} -> pure ()
                other -> expectationFailure ("expected GenerationMalformed, got " <> show other)

        it "returns GenerationModelError when the model call fails" $ do
            result <- parseWithRetry (\_ _ -> pure (Left "connection refused")) request
            result `shouldBe` Left (GenerationModelError "connection refused")

    describe "exerciseWord" $ do
        it "is the answer for cloze and translation" $
            exerciseWord (Cloze (PromptAnswer "p" "나무" Nothing)) `shouldBe` Just "나무"

        it "is the answer for conjugation" $
            exerciseWord (Conjugation (conj "나") ) `shouldBe` Just "나무"

        it "is Nothing for a story (no single headword)" $
            exerciseWord (Story (story "t" "body")) `shouldBe` Nothing

    describe "verifyExercises (injected verify)" $ do
        let exs = [ Translation (PromptAnswer "tree" "나무" Nothing)
                  , Translation (PromptAnswer "apple" "사과" Nothing)
                  , Story (story "t" "body") ]

        it "keeps every exercise when all words verify" $ do
            batch <- verifyExercises (const (pure True)) exs
            gbExercises batch `shouldBe` exs
            gbExcluded batch `shouldBe` []

        it "excludes and reports unverifiable words" $ do
            batch <- verifyExercises (\w -> pure (w == "나무")) exs
            gbExercises batch `shouldBe` [ exs !! 0, exs !! 2 ]
            gbExcluded batch `shouldBe` ["사과"]

  where
    request = GenerationRequest { grSystem = "sys", grUser = "user" }

    countingCall :: IORef Int -> ModelCall
    countingCall ref _ _ = do modifyIORef' ref (+ 1); pure (Right validJson)

    sequencedCall :: [Text] -> IORef Int -> ModelCall
    sequencedCall responses ref _ _ = do
        n <- readIORef ref
        modifyIORef' ref (+ 1)
        pure (Right (responses !! n))

    validJson :: Text
    validJson = "[{\"type\": \"translation\", \"prompt\": \"tree\", \"answer\": \"나무\"}]"

    malformedJson :: Text
    malformedJson = "this is not json"

    card :: Text -> VocabularyCard
    card k = VocabularyCard
        { vocabId = VocabularyId 1
        , wordClass = Noun
        , korean = k
        , romanization = ""
        , english = []
        , topicLevel = One
        , exampleSentences = []
        , exampleTranslations = []
        , vcKoreanDefinition = Nothing
        , vcWordGrade = Nothing
        , vcPronunciation = Nothing
        }

    profile = StudentProfile
        { spNotes = [SessionNote fixedTime "The student struggled with numbers."]
        , spLastUpdated = fixedTime
        }

    fixedTime = LocalTime (fromGregorian 2026 1 1) (TimeOfDay 10 0 0)

    conj stem = ConjugationExercise
        { ceStem = stem, ceTense = Past
        , ceAnswer = "나무", ceHint = Nothing }

    story t b = StoryExercise
        { seTitle = t, seBody = b }