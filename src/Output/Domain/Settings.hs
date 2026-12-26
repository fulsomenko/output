{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Output.Domain.Settings
    ( Language(..)
    , showLanguage
    , SchedulerKind(..)
    , ProviderKind(..)
    , AppSettings(..)
    , defaultSettings
    ) where

import Data.Text (Text)
import Data.Aeson (FromJSON(..), ToJSON, withObject, (.:), (.:?), (.!=))
import GHC.Generics (Generic)

import Output.Domain.DailySession (SessionGoal (..), defaultSessionGoal)

data Language = English | Swedish
    deriving (Show, Eq, Ord, Generic)

instance FromJSON Language
instance ToJSON Language

showLanguage :: Language -> Text
showLanguage English = "English"
showLanguage Swedish = "Swedish"

-- | Which spaced-repetition algorithm drives review scheduling.
data SchedulerKind = SM2 | FSRS
    deriving (Show, Eq, Ord, Generic)

instance FromJSON SchedulerKind
instance ToJSON SchedulerKind

-- | Which LLM backend drives the AI features. 'Ollama' uses the Ollama
-- @/api/chat@ endpoint; 'OpenAI' uses an OpenAI-compatible server such as
-- llama.cpp's llama-server (@/v1/chat/completions@).
data ProviderKind = Ollama | OpenAI
    deriving (Show, Eq, Ord, Generic)

instance FromJSON ProviderKind
instance ToJSON ProviderKind

data AppSettings = AppSettings
    { settingsLanguage     :: Language
    , settingsKoreanLevel  :: Maybe Int   -- 1-6, Nothing = not yet assessed
    , settingsOllamaHost   :: Text
    , settingsOllamaModel  :: Text
    , settingsProvider     :: ProviderKind  -- LLM backend (Ollama or OpenAI-compatible)
    , settingsPersonaName  :: Text        -- Instructor display name
    , settingsPersonaStyle :: Text        -- Instructor teaching style description
    , settingsSrsAlgorithm :: SchedulerKind -- SM-2 (default) or FSRS-4.5
    , settingsGradingModel :: Maybe Text  -- LLM grader model; Nothing = use settingsOllamaModel
    , settingsSessionGoal  :: SessionGoal -- learner-set daily goal (reviews + minutes)
    } deriving (Show, Eq, Generic)

-- Custom instance so new fields degrade gracefully on old settings.json files.
instance FromJSON AppSettings where
    parseJSON = withObject "AppSettings" $ \o -> AppSettings
        <$> o .:  "settingsLanguage"
        <*> o .:? "settingsKoreanLevel"
        <*> (o .:? "settingsOllamaHost"   .!= "http://localhost:11434")
        <*> (o .:? "settingsOllamaModel"  .!= "gemma3:4b")
        <*> (o .:? "settingsProvider"     .!= Ollama)
        <*> (o .:? "settingsPersonaName"  .!= defaultPersonaName)
        <*> (o .:? "settingsPersonaStyle" .!= defaultPersonaStyle)
        <*> (o .:? "settingsSrsAlgorithm" .!= SM2)
        <*> o .:? "settingsGradingModel"
        <*> (o .:? "settingsSessionGoal" .!= defaultSessionGoal)

instance ToJSON AppSettings

defaultPersonaName :: Text
defaultPersonaName = "Teacher Kim (선생님 김)"

defaultPersonaStyle :: Text
defaultPersonaStyle = "patient, structured, and encouraging"

defaultSettings :: AppSettings
defaultSettings = AppSettings
    { settingsLanguage     = English
    , settingsKoreanLevel  = Nothing
    , settingsOllamaHost   = "http://localhost:11434"
    , settingsOllamaModel  = "gemma3:4b"
    , settingsProvider     = Ollama
    , settingsPersonaName  = defaultPersonaName
    , settingsPersonaStyle = defaultPersonaStyle
    , settingsSrsAlgorithm = SM2
    , settingsGradingModel = Nothing
    , settingsSessionGoal  = defaultSessionGoal
    }
