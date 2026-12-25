{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the LLM example-sentence backfill: hollow-card detection,
-- pure request assembly, parse-with-one-retry over an injected model call
-- (typed errors, never crash), apply-only-if-empty, and the fold over cards
-- that reports model failures as values.
module Output.LLM.BackfillSpec (spec) where

import Test.Hspec
import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import Data.Text (Text)
import qualified Data.Text as T

import Output.LLM.Backfill
import Output.Domain.Types
    ( VocabularyCard(..)
    , VocabularyId(..)
    , TOPIK_Level(..)
    , WordClass(..)
    )

spec :: Spec
spec = do
    describe "needsExamples" $ do
        it "is True when the card has no example sentences" $
            needsExamples (cardWith []) `shouldBe` True
        it "is False when the card already has examples" $
            needsExamples (cardWith ["나무가 높다."]) `shouldBe` False

    describe "buildBackfillRequest" $ do
        it "mentions the Korean headword in the user prompt" $
            T.isInfixOf "나무" (bfUser (buildBackfillRequest (cardWith [])))
                `shouldBe` True
        it "includes the English gloss when present" $
            T.isInfixOf "tree" (bfUser (buildBackfillRequest ((cardWith []) { english = ["tree"] })))
                `shouldBe` True
        it "asks for JSON output in the system prompt" $
            T.isInfixOf "JSON" (bfSystem (buildBackfillRequest (cardWith [])))
                `shouldBe` True

    describe "parseExamples" $ do
        it "parses a valid array of sentence/translation objects" $
            parseExamples "[{\"sentence\": \"나무가 높다.\", \"translation\": \"The tree is tall.\"}, {\"sentence\": \"그는 나무를 심었다.\", \"translation\": \"He planted a tree.\"}]"
                `shouldBe` Right (["나무가 높다.", "그는 나무를 심었다."],
                                  ["The tree is tall.", "He planted a tree."])
        it "accepts a missing translation as empty" $
            parseExamples "[{\"sentence\": \"나무가 높다.\"}]"
                `shouldBe` Right (["나무가 높다."], [""])
        it "rejects a non-array response" $
            parseExamples "not json" `shouldSatisfy` isLeft
        it "rejects an empty array" $
            parseExamples "[]" `shouldSatisfy` isLeft
        it "rejects an empty sentence" $
            parseExamples "[{\"sentence\": \"\", \"translation\": \"x\"}]" `shouldSatisfy` isLeft

    describe "parseWithRetry (injected model call)" $ do
        it "parses a valid response on the first call" $ do
            calls <- newIORef (0 :: Int)
            result <- parseWithRetry (countingCall calls) request
            readIORef calls `shouldReturn` 1
            result `shouldBe` Right (["나무가 높다."], ["The tree is tall."])

        it "retries once and succeeds when the first response is malformed" $ do
            calls <- newIORef (0 :: Int)
            result <- parseWithRetry (sequencedCall [malformedJson, validJson] calls) request
            readIORef calls `shouldReturn` 2
            result `shouldBe` Right (["나무가 높다."], ["The tree is tall."])

        it "returns BackfillMalformed when both attempts are malformed" $ do
            result <- parseWithRetry (\_ _ -> pure (Right malformedJson)) request
            case result of
                Left BackfillMalformed{} -> pure ()
                other -> expectationFailure ("expected BackfillMalformed, got " <> show other)

        it "returns BackfillModelError when the model call fails" $ do
            result <- parseWithRetry (\_ _ -> pure (Left "connection refused")) request
            result `shouldBe` Left (BackfillModelError "connection refused")

    describe "applyExamples" $ do
        it "fills exampleSentences and exampleTranslations on a hollow card" $
            let c = applyExamples (["s1"], ["t1"]) (cardWith [])
            in do exampleSentences c `shouldBe` ["s1"]
                  exampleTranslations c `shouldBe` ["t1"]
        it "never overwrites existing example sentences" $
            let c = applyExamples (["new"], ["t"]) (cardWith ["existing"])
            in exampleSentences c `shouldBe` ["existing"]

    describe "backfillFold (injected model call)" $ do
        it "skips cards that already have examples without calling the model" $ do
            calls <- newIORef (0 :: Int)
            outcomes <- backfillFold (countingCall calls) [cardWith ["existing"]]
            readIORef calls `shouldReturn` 0
            outcomes `shouldBe` [SkippedBackfill (cardWith ["existing"])]

        it "backfills a hollow card" $ do
            outcomes <- backfillFold (\_ _ -> pure (Right validJson)) [cardWith []]
            case outcomes of
                [Backfilled c] -> exampleSentences c `shouldNotBe` []
                other -> expectationFailure ("expected Backfilled, got " <> show other)

        it "reports model failures as BackfillFailed, never fatal" $ do
            outcomes <- backfillFold (\_ _ -> pure (Left "boom")) [cardWith []]
            case outcomes of
                [BackfillFailed msg c] -> do
                    msg `shouldSatisfy` (not . T.null)
                    exampleSentences c `shouldBe` []
                other -> expectationFailure ("expected BackfillFailed, got " <> show other)

        it "reports malformed responses as BackfillFailed" $ do
            outcomes <- backfillFold (\_ _ -> pure (Right malformedJson)) [cardWith []]
            case outcomes of
                [BackfillFailed _ _] -> pure ()
                other -> expectationFailure ("expected BackfillFailed, got " <> show other)

  where
    request = BackfillRequest { bfSystem = "sys", bfUser = "user" }

    countingCall :: IORef Int -> ModelCall
    countingCall ref _ _ = do modifyIORef' ref (+ 1); pure (Right validJson)

    sequencedCall :: [Text] -> IORef Int -> ModelCall
    sequencedCall responses ref _ _ = do
        n <- readIORef ref
        modifyIORef' ref (+ 1)
        pure (Right (responses !! n))

    validJson :: Text
    validJson = "[{\"sentence\": \"나무가 높다.\", \"translation\": \"The tree is tall.\"}]"

    malformedJson :: Text
    malformedJson = "this is not json"

    isLeft :: Either a b -> Bool
    isLeft (Left _) = True
    isLeft _        = False

    cardWith :: [Text] -> VocabularyCard
    cardWith exs = VocabularyCard
        { vocabId             = VocabularyId 1
        , wordClass           = Noun
        , korean              = "나무"
        , romanization        = ""
        , english             = []
        , topicLevel          = One
        , exampleSentences    = exs
        , exampleTranslations = []
        , vcKoreanDefinition  = Nothing
        , vcWordGrade         = Nothing
        , vcPronunciation     = Nothing
        }