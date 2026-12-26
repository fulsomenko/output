{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the generic LLM provider's pure OpenAI-compatible protocol core:
-- request-body construction, non-streaming response parsing, SSE delta parsing,
-- and SSE line unwrapping. These are the testable seam shared by the
-- llama.cpp / OpenAI-compatible provider instance.
module Output.LLM.ProviderSpec (spec) where

import Test.Hspec
import Data.Text (Text)
import Data.Aeson (object, (.=))

import Output.LLM.Provider
    ( openaiRequestBody
    , parseOpenAIContent
    , parseOpenAISSEDelta
    , sseDataPayload
    )
import Output.LLM.Client (OllamaMessage (..))

spec :: Spec
spec = do
    describe "openaiRequestBody" $ do
        it "builds model/messages/stream and omits response_format when no JSON forced" $
            openaiRequestBody "qwen4" [OllamaMessage "user" "hi"] False Nothing
                `shouldBe` object
                    [ "model"    .= ("qwen4" :: Text)
                    , "messages" .= [OllamaMessage "user" "hi"]
                    , "stream"   .= False
                    ]

        it "adds response_format json_object when JSON output is forced" $
            openaiRequestBody "m" [] False (Just "json")
                `shouldBe` object
                    [ "model"           .= ("m" :: Text)
                    , "messages"        .= ([] :: [OllamaMessage])
                    , "stream"          .= False
                    , "response_format" .= object ["type" .= ("json_object" :: Text)]
                    ]

        it "sets stream true for streaming requests" $
            openaiRequestBody "m" [] True Nothing
                `shouldBe` object
                    [ "model"    .= ("m" :: Text)
                    , "messages" .= ([] :: [OllamaMessage])
                    , "stream"   .= True
                    ]

    describe "parseOpenAIContent" $ do
        it "extracts choices[0].message.content" $
            parseOpenAIContent
                (object [ "choices" .= [ object ["message" .= object ["content" .= ("hello" :: Text)]] ] ])
                `shouldBe` Right "hello"

        it "errors when choices is missing" $
            parseOpenAIContent (object [])
                `shouldBe` Left "OpenAI response missing 'choices'"

        it "errors when the first choice has no message content" $
            parseOpenAIContent
                (object [ "choices" .= [ object ["message" .= object []] ] ])
                `shouldBe` Left "OpenAI response missing message content"

    describe "parseOpenAISSEDelta" $ do
        it "extracts choices[0].delta.content" $
            parseOpenAISSEDelta
                (object [ "choices" .= [ object ["delta" .= object ["content" .= ("Hel" :: Text)]] ] ])
                `shouldBe` Just "Hel"

        it "returns Nothing when delta content is absent" $
            parseOpenAISSEDelta
                (object [ "choices" .= [ object ["delta" .= object []] ] ])
                `shouldBe` Nothing

        it "returns Nothing when choices is missing" $
            parseOpenAISSEDelta (object [])
                `shouldBe` Nothing

    describe "sseDataPayload" $ do
        it "strips the 'data: ' prefix" $
            sseDataPayload "data: {\"x\":1}" `shouldBe` Just "{\"x\":1}"

        it "handles a payload with no space after the colon" $
            sseDataPayload "data:{\"x\":1}" `shouldBe` Just "{\"x\":1}"

        it "returns Nothing for non-data lines" $
            sseDataPayload "event: ping" `shouldBe` Nothing

        it "returns Nothing for empty lines" $
            sseDataPayload "" `shouldBe` Nothing