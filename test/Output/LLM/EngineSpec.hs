{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the LLM engine registry + model discovery that backs the
-- engine/model picker: the model-list path per provider, parsing an engine's
-- served models, the default engine set, graceful fetching (injected fetch, no
-- real network), and engines.json persistence.
module Output.LLM.EngineSpec (spec) where

import Test.Hspec
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing, removeFile)
import Control.Exception (try, SomeException)

import Output.LLM.Engine
    ( Engine(..)
    , defaultEngines
    , modelsPath
    , parseEngineModels
    , fetchModelsWith
    , applyEngineSelection
    , loadEnginesFrom
    , saveEnginesTo
    , firstLoadedEngine
    , detectLoadedEngine
    )
import Output.Domain.Settings (AppSettings (..), defaultSettings, ProviderKind (..))

spec :: Spec
spec = do
    describe "modelsPath" $ do
        it "is /api/tags for an Ollama engine" $
            modelsPath Ollama `shouldBe` "/api/tags"
        it "is /v1/models for an OpenAI-compatible engine" $
            modelsPath OpenAI `shouldBe` "/v1/models"

    describe "parseEngineModels" $ do
        it "extracts Ollama model names from a /api/tags body" $
            parseEngineModels ollamaEngine
                "{\"models\":[{\"name\":\"gemma3:4b\"},{\"name\":\"qwen4:35b\"}]}"
                `shouldBe` ["gemma3:4b", "qwen4:35b"]

        it "extracts OpenAI model ids from a /v1/models body" $
            parseEngineModels openaiEngine
                "{\"data\":[{\"id\":\"qwen4:35b\"},{\"id\":\"llama3\"}]}"
                `shouldBe` ["qwen4:35b", "llama3"]

        it "returns [] for a malformed body" $
            parseEngineModels ollamaEngine "not json {{{" `shouldBe` ([] :: [Text])

        it "returns [] when the expected field is missing" $
            parseEngineModels ollamaEngine "{\"foo\":1}" `shouldBe` ([] :: [Text])

    describe "defaultEngines" $ do
        it "includes an Ollama engine on localhost:11434" $
            defaultEngines `shouldSatisfy`
                any (\e -> engineName e == "ollama"
                        && engineHost e == "http://localhost:11434"
                        && engineKind e == Ollama)

        it "lists all seven a-workstation inference endpoints" $
            map engineName defaultEngines
                `shouldBe` ["ollama", "llama-server", "ampere", "vendor-iq4nl", "vendor-q80", "nemotron", "nemotron-4b"]

        it "reaches a-workstation by its Tailscale IP (the LAN IP is unreachable)" $
            map engineHost defaultEngines
                `shouldMatchList`
                [ "http://localhost:11434"
                , "http://100.64.0.5:18080"
                , "http://100.64.0.5:18082"
                , "http://100.64.0.5:18084"
                , "http://100.64.0.5:18086"
                , "http://100.64.0.5:18088"
                , "http://100.64.0.5:18090"
                ]

        it "marks the six llama.cpp instances OpenAI-compatible and ollama as Ollama" $
            [ (engineName e, engineKind e) | e <- defaultEngines ]
                `shouldBe`
                [ ("ollama", Ollama)
                , ("llama-server", OpenAI)
                , ("ampere", OpenAI)
                , ("vendor-iq4nl", OpenAI)
                , ("vendor-q80", OpenAI)
                , ("nemotron", OpenAI)
                , ("nemotron-4b", OpenAI)
                ]

    describe "fetchModelsWith" $ do
        it "parses Ollama models when the fetch succeeds" $
            fetchModelsWith (\_ -> pure (Right "{\"models\":[{\"name\":\"gemma3:4b\"}]}"))
                ollamaEngine
                `shouldReturn` Right ["gemma3:4b"]

        it "parses OpenAI models when the fetch succeeds" $
            fetchModelsWith (\_ -> pure (Right "{\"data\":[{\"id\":\"qwen4:35b\"}]}"))
                openaiEngine
                `shouldReturn` Right ["qwen4:35b"]

        it "propagates a fetch error as Left when the engine is offline" $
            fetchModelsWith (\_ -> pure (Left "connection refused"))
                ollamaEngine
                `shouldReturn` Left ("connection refused" :: Text)

    describe "engine registry persistence" $ do
        it "round-trips engines through a file" $ do
            withScratch $ do
                saveEnginesTo scratchPath [ollamaEngine, openaiEngine]
                loaded <- loadEnginesFrom scratchPath
                loaded `shouldBe` [ollamaEngine, openaiEngine]

        it "returns defaults when the file is absent" $
            withScratch $ do
                loaded <- loadEnginesFrom scratchPath
                loaded `shouldBe` defaultEngines

        it "returns defaults when the file is corrupt" $
            withScratch $ do
                writeFile scratchPath "not json {{{"
                loaded <- loadEnginesFrom scratchPath
                loaded `shouldBe` defaultEngines

    describe "firstLoadedEngine" $ do
        it "returns the first engine that is up, with its first served model" $
            firstLoadedEngine
                [ (offlineE, Left "connection refused")
                , (loadedE,  Right ["qwen4:35b", "other"])
                ]
                `shouldBe` Just (loadedE, "qwen4:35b")

        it "skips an engine that answers but serves no models" $
            firstLoadedEngine
                [ (offlineE, Left "refused")
                , (emptyE,   Right [])
                , (loadedE,  Right ["qwen4"])
                ]
                `shouldBe` Just (loadedE, "qwen4")

        it "returns Nothing when no engine is up" $
            firstLoadedEngine
                [ (offlineE,  Left "refused")
                , (offlineE2, Left "timeout")
                ]
                `shouldBe` (Nothing :: Maybe (Engine, Text))

        it "returns Nothing for an empty registry" $
            firstLoadedEngine [] `shouldBe` (Nothing :: Maybe (Engine, Text))

    describe "detectLoadedEngine" $ do
        it "probes each engine and returns the one that is loaded" $ do
            let probe e | engineName e == "vendor-q80" = pure (Right ["/models/qwen4.gguf"])
                       | otherwise                     = pure (Left "offline")
                vendor = openaiEngine { engineName = "vendor-q80", engineHost = "http://100.64.0.5:18086" }
            detectLoadedEngine probe [ollamaEngine, vendor]
                `shouldReturn` Just (vendor, "/models/qwen4.gguf")

        it "returns Nothing when every engine is offline" $
            detectLoadedEngine (\_ -> pure (Left "offline")) [ollamaEngine, openaiEngine]
                `shouldReturn` (Nothing :: Maybe (Engine, Text))

    describe "applyEngineSelection" $ do
        it "points settings at an OpenAI engine's host/kind and the picked model" $
            let s = applyEngineSelection defaultSettings openaiEngine "qwen4:35b"
            in do
                settingsProvider    s `shouldBe` OpenAI
                settingsOllamaHost  s `shouldBe` "http://a-workstation:18080"
                settingsOllamaModel s `shouldBe` "qwen4:35b"

        it "points settings at an Ollama engine's host/kind and the picked model" $
            let s = applyEngineSelection defaultSettings ollamaEngine "gemma3:4b"
            in do
                settingsProvider    s `shouldBe` Ollama
                settingsOllamaHost  s `shouldBe` "http://localhost:11434"
                settingsOllamaModel s `shouldBe` "gemma3:4b"

  where
    ollamaEngine = Engine "ollama" "http://localhost:11434" Ollama
    openaiEngine = Engine "llama-server" "http://a-workstation:18080" OpenAI
    loadedE  = Engine "ampere" "http://100.64.0.5:18082" OpenAI
    offlineE = Engine "llama-server" "http://100.64.0.5:18080" OpenAI
    offlineE2 = Engine "ollama" "http://localhost:11434" Ollama
    emptyE   = Engine "ampere" "http://100.64.0.5:18082" OpenAI

    scratchPath = "dist-newstyle/engines-test.json"

    withScratch :: IO () -> IO ()
    withScratch action = do
        createDirectoryIfMissing True "dist-newstyle"
        cleanup
        action
        cleanup

    cleanup = do
        r <- try (removeFile scratchPath) :: IO (Either SomeException ())
        case r of
            Right () -> pure ()
            Left _   -> pure ()