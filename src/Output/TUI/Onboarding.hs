{-# LANGUAGE OverloadedStrings #-}

-- | First-run onboarding: empty-state detection and the setup hints shown on
-- the onboarding screen. Pure, so the detection and hint content are testable
-- without a terminal.
module Output.TUI.Onboarding
    ( isEmptyState
    , onboardingHints
    ) where

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)

-- | True when the learner has no SRS states and no practice history: a fresh
-- install that should be guided into the onboarding flow. Polymorphic over the
-- container element types so it is trivially testable; the TUI instantiates it
-- at @Map VocabularyId VocabularyState@ and @[ActivityEntry]@.
isEmptyState :: Map k v -> [a] -> Bool
isEmptyState vocabStates activities = Map.null vocabStates && null activities

-- | Setup hints shown on the onboarding screen: Korean level, Ollama, and
-- KRDICT, plus how to start or skip.
onboardingHints :: [Text]
onboardingHints =
    [ "Welcome! This looks like a fresh install - let's get you started."
    , "Korean level and language: set them under Settings."
    , "Ollama: point OLLAMA_HOST / OLLAMA_MODEL at a local model for AI lessons."
    , "KRDICT: set KRDICT_API_KEY to enable dictionary lookups."
    , "Press Enter to start your first daily session, or Esc to skip."
    ]