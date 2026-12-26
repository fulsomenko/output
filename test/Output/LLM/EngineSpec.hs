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

        it "includes at least one OpenAI-compatible engine" $
            defaultEngines `shouldSatisfy` any (\e -> engineKind e == OpenAI)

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