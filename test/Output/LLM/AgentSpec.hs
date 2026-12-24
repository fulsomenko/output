{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the GenerateStory agent task (OUT-36): the story system prompt
-- must carry the persona, the no-romanization hard rules, the learner level,
-- and the known-vocab seed (comprehensible-input coverage target).
module Output.LLM.AgentSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Output.Domain.Settings (Language (..))
import Output.LLM.Agent
import Output.LLM.Persona (teacherKim)

spec :: Spec
spec = do
    let prompt = generateStoryPrompt teacherKim English 2 ["물", "사과", "책"] Nothing

    describe "GenerateStory task" $ do
        it "has a menu label and description" $ do
            T.unpack (taskLabel GenerateStory) `shouldSatisfy` (not . null)
            T.unpack (taskMenuDesc GenerateStory) `shouldSatisfy` (not . null)

    describe "generateStoryPrompt" $ do
        it "includes the persona" $
            T.unpack prompt `shouldContain` "Teacher Kim"

        it "includes every known-vocab seed word" $ do
            T.unpack prompt `shouldContain` "물"
            T.unpack prompt `shouldContain` "사과"
            T.unpack prompt `shouldContain` "책"

        it "mentions the ~98% comprehensible coverage target" $
            T.unpack prompt `shouldContain` "98"

        it "carries the no-romanization hard rule" $
            T.unpack prompt `shouldContain` "ROMANIZATION"

        it "mentions the learner's TOPIK level" $
            T.unpack prompt `shouldContain` "2"

        it "handles an empty seed list" $
            generateStoryPrompt teacherKim Swedish 1 [] Nothing
                `shouldSatisfy` (not . T.null)