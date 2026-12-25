{-# LANGUAGE OverloadedStrings #-}

-- | Verifies the learner-set daily goal survives settings persistence and
-- that old settings.json files (without the goal field) still decode.
module Output.Domain.SettingsSpec (spec) where

import Test.Hspec
import Data.Aeson (Value, encode, eitherDecode, object, (.=))
import qualified Data.Text as T

import Output.Domain.Settings (AppSettings (..), defaultSettings)
import Output.Domain.DailySession (SessionGoal (..), defaultSessionGoal)

spec :: Spec
spec = describe "AppSettings daily goal persistence" $ do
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