{-# LANGUAGE OverloadedStrings #-}

-- | Verifies the learner-set daily goal and the LLM provider choice survive
-- settings persistence, and that old settings.json files (without those
-- fields) still decode to their defaults.
module Output.Domain.SettingsSpec (spec) where

import Test.Hspec
import Data.Aeson (Value, encode, eitherDecode, object, (.=))
import qualified Data.Text as T

import Output.Domain.Settings (AppSettings (..), defaultSettings, ProviderKind (..))
import Output.Domain.DailySession (SessionGoal (..), defaultSessionGoal)

spec :: Spec
spec = do
    describe "AppSettings daily goal persistence" $ do
        it "defaults to the standard session goal" $
            settingsSessionGoal defaultSettings `shouldBe` defaultSessionGoal

        it "round-trips a learner-set goal through JSON" $ do
            let goal = SessionGoal 25 30
                s = defaultSettings { settingsSessionGoal = goal }
            case eitherDecode (encode s) of
                Left err  -> expectationFailure err
                Right s'  -> settingsSessionGoal s' `shouldBe` goal

        it "decodes old settings files without a goal as the default" $ do
            let oldJson = object
                    [ "settingsLanguage" .= ("English" :: T.Text)
                    ] :: Value
            case eitherDecode (encode oldJson) of
                Left err -> expectationFailure err
                Right s  -> settingsSessionGoal s `shouldBe` defaultSessionGoal

    describe "AppSettings provider persistence" $ do
        it "defaults to the Ollama provider" $
            settingsProvider defaultSettings `shouldBe` Ollama

        it "round-trips a provider choice through JSON" $ do
            let s = defaultSettings { settingsProvider = OpenAI }
            case eitherDecode (encode s) of
                Left err  -> expectationFailure err
                Right s'  -> settingsProvider s' `shouldBe` OpenAI

        it "decodes old settings files without a provider as Ollama" $ do
            let oldJson = object
                    [ "settingsLanguage" .= ("English" :: T.Text)
                    ] :: Value
            case eitherDecode (encode oldJson) of
                Left err -> expectationFailure err
                Right s  -> settingsProvider s `shouldBe` Ollama