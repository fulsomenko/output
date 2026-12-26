{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the engine/model picker's pure state machine: cursor movement
-- (clamped), engine selection starting a model fetch, applying the fetch
-- outcome (models vs. engine-offline), and the final engine+model pick.
-- Mirrors the LookupState pattern — the TUI screen is thin IO over these.
module Output.TUI.EnginePickerSpec (spec) where

import Test.Hspec
import Data.Text (Text)

import Output.TUI.Types
import Output.LLM.Engine (Engine (..))
import Output.Domain.Settings (ProviderKind (..))

spec :: Spec
spec = do
    describe "initialPickerState" $ do
        it "starts in the engine phase with the registry loaded and nothing selected" $
            initialPickerState testEngines
                `shouldBe` PickerState testEngines PickerEngines 0 Nothing ModelFetchIdle 0 Nothing

    describe "moveEngineCursor" $ do
        it "moves one step in the given direction" $
            moveEngineCursor 1 base `shouldBe` base { pkEngineCursor = 1 }

        it "clamps at the end of the list" $
            moveEngineCursor 1 (base { pkEngineCursor = 1 })
                `shouldBe` base { pkEngineCursor = 1 }

        it "clamps at the start of the list" $
            moveEngineCursor (-1) base `shouldBe` base { pkEngineCursor = 0 }

    describe "beginFetchModels" $ do
        it "selects the highlighted engine and enters the loading phase" $
            beginFetchModels (base { pkEngineCursor = 1 })
                `shouldBe` base { pkEngineCursor   = 1
                                , pkPhase          = PickerFetchingModels
                                , pkSelectedEngine = Just openaiEngine
                                , pkModelStatus    = ModelFetchLoading
                                }

        it "is a no-op when the registry is empty" $
            beginFetchModels (initialPickerState [])
                `shouldBe` initialPickerState []

    describe "applyModelFetch" $ do
        it "stores the models and switches to the model phase" $
            applyModelFetch (Right ["gemma3:4b", "qwen4"]) fetching
                `shouldBe` base { pkPhase       = PickerModels
                                , pkModelStatus = ModelFetchOk ["gemma3:4b", "qwen4"]
                                }

        it "stores the error and switches to the model phase (engine offline)" $
            applyModelFetch (Left "connection refused") fetching
                `shouldBe` base { pkPhase       = PickerModels
                                , pkModelStatus = ModelFetchError "connection refused"
                                }

    describe "moveModelCursor" $ do
        it "moves over the fetched models" $
            moveModelCursor 1 (modelsReady ["a", "b", "c"])
                `shouldBe` (modelsReady ["a", "b", "c"]) { pkModelCursor = 1 }

        it "clamps at the end of the model list" $
            moveModelCursor 1 ((modelsReady ["a", "b"]) { pkModelCursor = 1 })
                `shouldBe` (modelsReady ["a", "b"]) { pkModelCursor = 1 }

        it "is a no-op when no models are loaded" $
            moveModelCursor 1 base `shouldBe` base

    describe "pickModel" $ do
        it "returns the highlighted engine and model" $
            pickModel ((modelsReady ["gemma3:4b", "qwen4"]) { pkModelCursor = 1 })
                `shouldBe` Just (ollamaEngine, "qwen4")

        it "returns Nothing when no model is selected" $
            pickModel base `shouldBe` Nothing

        it "returns Nothing when the fetch errored (offline engine)" $
            pickModel (base { pkModelStatus = ModelFetchError "down" }) `shouldBe` Nothing

    describe "applyLoadedDetection" $ do
        it "records the detected loaded engine+model" $
            applyLoadedDetection (Just (openaiEngine, "qwen4")) base
                `shouldBe` base { pkLoaded = Just (openaiEngine, "qwen4") }

        it "clears the marker when no engine is loaded" $
            applyLoadedDetection Nothing (base { pkLoaded = Just (openaiEngine, "qwen4") })
                `shouldBe` base

        it "leaves the rest of the picker state untouched" $
            applyLoadedDetection (Just (ollamaEngine, "gemma3:4b")) (modelsReady ["x"])
                `shouldBe` (modelsReady ["x"]) { pkLoaded = Just (ollamaEngine, "gemma3:4b") }

    describe "isLoadedEngine" $ do
        it "is True for the engine that is currently loaded" $
            isLoadedEngine openaiEngine (base { pkLoaded = Just (openaiEngine, "qwen4") })
                `shouldBe` True

        it "is False for a different engine" $
            isLoadedEngine ollamaEngine (base { pkLoaded = Just (openaiEngine, "qwen4") })
                `shouldBe` False

        it "is False for every engine when nothing is loaded" $
            isLoadedEngine ollamaEngine base `shouldBe` False

  where
    ollamaEngine = Engine "ollama" "http://localhost:11434" Ollama
    openaiEngine = Engine "llama-server" "http://a-workstation:18080" OpenAI
    testEngines  = [ollamaEngine, openaiEngine]

    -- The engine phase, nothing selected.
    base :: PickerState
    base = initialPickerState testEngines

    -- Mid-fetch (the phase beginFetchModels leaves us in).
    fetching :: PickerState
    fetching = base { pkPhase = PickerFetchingModels }

    -- Engine selected with its models loaded.
    modelsReady :: [Text] -> PickerState
    modelsReady ms = base
        { pkPhase          = PickerModels
        , pkSelectedEngine = Just ollamaEngine
        , pkModelStatus    = ModelFetchOk ms
        }