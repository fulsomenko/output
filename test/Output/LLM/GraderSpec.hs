{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the LLM grader core: pure request assembly, verdict parsing and
-- validation over an injected model call (correct/incorrect/ambiguous, typed
-- errors, never crash), and the score→quality mapping.
module Output.LLM.GraderSpec (spec) where

import Test.Hspec
import Data.Text (Text)
import qualified Data.Text as T

import Output.LLM.Grader
import Output.Algorithm.SRS (Quality(..))

spec :: Spec
spec = do
    describe "buildGraderRequest" $ do
        it "includes the question, expected and actual answers in the user prompt" $ do
            let u = grUser (buildGraderRequest "How do you say tree?" "나무" "tree")
            T.isInfixOf "나무" u `shouldBe` True
            T.isInfixOf "tree" u `shouldBe` True

        it "asks for a JSON verdict in the system prompt" $
            T.isInfixOf "JSON" (grSystem (buildGraderRequest "q" "e" "a"))
                `shouldBe` True

    describe "parseVerdict" $ do
        it "parses a correct verdict" $
            parseVerdict "{\"verdict\": \"correct\", \"rating\": 4, \"reason\": \"exact\"}"
                `shouldBe` Right (Verdict Correct 4 "exact")

        it "parses an incorrect verdict" $
            parseVerdict "{\"verdict\": \"incorrect\", \"rating\": 1, \"reason\": \"wrong word\"}"
                `shouldBe` Right (Verdict Incorrect 1 "wrong word")

        it "parses an ambiguous verdict" $
            parseVerdict "{\"verdict\": \"ambiguous\", \"rating\": 2, \"reason\": \"close\"}"
                `shouldBe` Right (Verdict Ambiguous 2 "close")

        it "accepts a missing reason as empty" $
            parseVerdict "{\"verdict\": \"correct\", \"rating\": 3}"
                `shouldBe` Right (Verdict Correct 3 "")

        it "is case-insensitive on the verdict kind" $
            parseVerdict "{\"verdict\": \"CORRECT\", \"rating\": 3}"
                `shouldBe` Right (Verdict Correct 3 "")

        it "rejects an unknown verdict kind" $
            parseVerdict "{\"verdict\": \"maybe\", \"rating\": 3}" `shouldSatisfy` isLeft

        it "rejects a rating above range" $
            parseVerdict "{\"verdict\": \"correct\", \"rating\": 5}" `shouldSatisfy` isLeft

        it "rejects a rating below range" $
            parseVerdict "{\"verdict\": \"correct\", \"rating\": 0}" `shouldSatisfy` isLeft

        it "rejects a non-JSON response" $
            parseVerdict "not json" `shouldSatisfy` isLeft

    describe "gradeAnswer (injected model call)" $ do
        it "returns the verdict on success" $ do
            result <- gradeAnswer
                (\_ _ -> pure (Right "{\"verdict\": \"correct\", \"rating\": 3}"))
                request
            result `shouldBe` Right (Verdict Correct 3 "")

        it "returns GraderModelError when the model call fails" $ do
            result <- gradeAnswer (\_ _ -> pure (Left "connection refused")) request
            result `shouldBe` Left (GraderModelError "connection refused")

        it "returns GraderMalformed when the response is unparseable" $ do
            result <- gradeAnswer (\_ _ -> pure (Right "not json")) request
            case result of
                Left GraderMalformed{} -> pure ()
                other -> expectationFailure ("expected GraderMalformed, got " <> show other)

    describe "verdictToQuality (score→quality mapping)" $ do
        it "maps rating 1 to Again" $
            verdictToQuality (Verdict Incorrect 1 "") `shouldBe` Again
        it "maps rating 2 to Hard" $
            verdictToQuality (Verdict Ambiguous 2 "") `shouldBe` Hard
        it "maps rating 3 to Good" $
            verdictToQuality (Verdict Correct 3 "") `shouldBe` Good
        it "maps rating 4 to Easy" $
            verdictToQuality (Verdict Correct 4 "") `shouldBe` Easy

    describe "verdictKindText" $ do
        it "renders each kind in lowercase" $ do
            verdictKindText Correct   `shouldBe` "correct"
            verdictKindText Incorrect `shouldBe` "incorrect"
            verdictKindText Ambiguous `shouldBe` "ambiguous"

  where
    request = GraderRequest { grSystem = "sys", grUser = "user" }

    isLeft :: Either a b -> Bool
    isLeft (Left _) = True
    isLeft _        = False