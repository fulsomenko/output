{-# LANGUAGE OverloadedStrings #-}

-- | First-run onboarding: empty-state detection and setup hints. Guards the
-- OUT-38 acceptance criteria (empty-state detection, setup hints for level /
-- Ollama / KRDICT, and a start-or-skip prompt).
module Output.TUI.OnboardingSpec (spec) where

import Test.Hspec
import Data.Map (Map)
import qualified Data.Map as Map
import qualified Data.Text as T

import Output.TUI.Onboarding (isEmptyState, onboardingHints)

spec :: Spec
spec = do
    describe "isEmptyState" $ do
        it "is True when there are no vocab states and no activities" $
            isEmptyState (Map.empty :: Map Int Int) ([] :: [Int]) `shouldBe` True

        it "is False when there is at least one vocab state" $
            isEmptyState (Map.singleton (1 :: Int) (2 :: Int)) ([] :: [Int])
                `shouldBe` False

        it "is False when there is at least one activity" $
            isEmptyState (Map.empty :: Map Int Int) ([1] :: [Int])
                `shouldBe` False

    describe "onboardingHints" $ do
        it "covers level, Ollama, and KRDICT setup" $ do
            let mentions s = any (T.isInfixOf s) onboardingHints
            mentions "level" `shouldBe` True
            mentions "Ollama" `shouldBe` True
            mentions "KRDICT" `shouldBe` True

        it "offers a way to start and a way to skip" $ do
            let mentions s = any (T.isInfixOf s) onboardingHints
            mentions "Enter" `shouldBe` True
            mentions "Esc" `shouldBe` True