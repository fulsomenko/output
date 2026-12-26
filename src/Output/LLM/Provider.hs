{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Generic LLM provider: a protocol-agnostic chat interface instantiated over
-- different backends. Holds the pure OpenAI-compatible protocol core (request
-- construction, response and SSE parsing) plus the 'ChatProvider' record, the
-- 'providerFromSettings' factory, and the Ollama / OpenAI-compatible
-- (llama.cpp llama-server) instances.
module Output.LLM.Provider
    ( -- * Provider abstraction
      ChatProvider(..)
    , providerFromSettings
    , withModel
    , chatJsonModelCall
      -- * OpenAI-compatible protocol (pure)
    , openaiRequestBody
    , parseOpenAIContent
    , parseOpenAISSEDelta
    , sseDataPayload
      -- * Model listing (pure)
    , parseOllamaModels
    , parseOpenAIModels
    ) where

import Control.Exception (try, SomeException)
import Data.Aeson (Value (..), object, (.=), encode, eitherDecode)
import Data.Maybe (mapMaybe)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import Data.IORef (newIORef, readIORef, modifyIORef)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TEnc
import qualified Data.Vector as V
import Data.Text (Text)
import Network.HTTP.Client

import Output.Domain.Settings (AppSettings (..), ProviderKind (..))
import Output.LLM.Client (OllamaMessage (..), OllamaConfig (..), callOllama, callOllamaJson, streamOllama)

-- | Build an OpenAI-compatible @/v1/chat/completions@ request body.
-- 'Just' "json" adds @response_format: {type: json_object}@ so the model
-- returns parseable JSON rather than prose.
openaiRequestBody :: Text -> [OllamaMessage] -> Bool -> Maybe Text -> Value
openaiRequestBody mdl msgs stream jsonFormat =
    object $
        [ "model"    .= mdl
        , "messages" .= msgs
        , "stream"   .= stream
        ]
            ++ responseFormatField
  where
    responseFormatField = case jsonFormat of
        Just "json" -> [ "response_format" .= object [ "type" .= ("json_object" :: Text) ] ]
        _           -> []

-- | Extract @choices[0].message.content@ from a non-streaming response.
parseOpenAIContent :: Value -> Either Text Text
parseOpenAIContent (Object o) =
    case KM.lookup (K.fromText "choices") o of
        Just (Array arr) -> case firstEl (V.toList arr) of
            Just (Object c) -> case KM.lookup (K.fromText "message") c of
                Just (Object m) -> case KM.lookup (K.fromText "content") m of
                    Just (String cnt) -> Right cnt
                    _                 -> Left "OpenAI response missing message content"
                _ -> Left "OpenAI response missing message content"
            _ -> Left "OpenAI response missing 'choices'"
        _ -> Left "OpenAI response missing 'choices'"
parseOpenAIContent _ = Left "OpenAI response missing 'choices'"

-- | Extract @choices[0].delta.content@ from a streaming SSE chunk.
-- 'Nothing' when the chunk carries no content delta (role-only or keep-alive).
parseOpenAISSEDelta :: Value -> Maybe Text
parseOpenAISSEDelta (Object o) =
    case KM.lookup (K.fromText "choices") o of
        Just (Array arr) -> case firstEl (V.toList arr) of
            Just (Object c) -> case KM.lookup (K.fromText "delta") c of
                Just (Object d) -> case KM.lookup (K.fromText "content") d of
                    Just (String cnt) -> Just cnt
                    _                 -> Nothing
                _ -> Nothing
            _ -> Nothing
        _ -> Nothing
parseOpenAISSEDelta _ = Nothing

-- | Strip the SSE @data:@ prefix from a line. 'Nothing' for blank or
-- non-@data@ lines (comments, event/type fields, keep-alives).
sseDataPayload :: Text -> Maybe Text
sseDataPayload line
    | "data:" `T.isPrefixOf` line = Just (T.strip (T.drop 5 line))
    | otherwise                   = Nothing

-- | Safe first element (no partial 'head').
firstEl :: [a] -> Maybe a
firstEl []    = Nothing
firstEl (x:_) = Just x

-- * Model listing (pure)

-- | Extract model names from an Ollama @/api/tags@ response body.
-- '[]' for malformed input or a missing @models@ field.
parseOllamaModels :: Text -> [Text]
parseOllamaModels t = case decodeJson t of
    Left _      -> []
    Right (Object o) -> case KM.lookup (K.fromText "models") o of
        Just (Array arr) -> mapMaybe name (V.toList arr)
        _                -> []
    Right _     -> []
  where
    name (Object m) = case KM.lookup (K.fromText "name") m of
        Just (String n) -> Just n
        _               -> Nothing
    name _ = Nothing

-- | Extract model ids from an OpenAI-compatible @/v1/models@ response body.
-- '[]' for malformed input or a missing @data@ field.
parseOpenAIModels :: Text -> [Text]
parseOpenAIModels t = case decodeJson t of
    Left _     -> []
    Right (Object o) -> case KM.lookup (K.fromText "data") o of
        Just (Array arr) -> mapMaybe ident (V.toList arr)
        _                -> []
    Right _    -> []
  where
    ident (Object m) = case KM.lookup (K.fromText "id") m of
        Just (String i) -> Just i
        _               -> Nothing
    ident _ = Nothing

-- | Decode JSON text into a 'Value' ('Left' on failure).
decodeJson :: Text -> Either String Value
decodeJson t = eitherDecode (BL.fromStrict (TEnc.encodeUtf8 t))

-- * Provider abstraction

-- | A configured LLM backend: the protocol kind plus host/model and the three
-- chat operations, built from settings by 'providerFromSettings'. Consumers
-- (Backfill/Generator/Extractor, the TUI) hold a 'ChatProvider' rather than an
-- 'OllamaConfig', so they stay backend-agnostic.
data ChatProvider = ChatProvider
    { cpKind     :: ProviderKind
    , cpHost     :: Text
    , cpModel    :: Text
    , cpChat     :: Text -> [OllamaMessage] -> IO (Either Text Text)
    , cpChatJson :: Text -> [OllamaMessage] -> IO (Either Text Text)
    , cpStream   :: Text -> [OllamaMessage] -> (Text -> IO ()) -> IO (Either Text Text)
    }

-- | Build the provider for the configured backend. Host/model come from the
-- Ollama settings fields (the generic LLM endpoint, regardless of provider).
providerFromSettings :: AppSettings -> ChatProvider
providerFromSettings s =
    buildProvider (settingsProvider s) (settingsOllamaHost s) (settingsOllamaModel s)

-- | Rebuild a provider with a different model (e.g. the grader's model
-- override), keeping the same backend kind and host.
withModel :: ChatProvider -> Text -> ChatProvider
withModel cp model = buildProvider (cpKind cp) (cpHost cp) model

-- | Adapt a provider's JSON chat into the @(system, user) -> reply@ function
-- shape consumed by the grader / backfill / generator cores (their 'ModelCall').
chatJsonModelCall :: ChatProvider -> Text -> Text -> IO (Either Text Text)
chatJsonModelCall p sys user = cpChatJson p sys [OllamaMessage { role = "user", content = user }]

buildProvider :: ProviderKind -> Text -> Text -> ChatProvider
buildProvider kind baseUrl model = case kind of
    Ollama ->
        let cfg = OllamaConfig { ollamaHost = baseUrl, ollamaModel = model }
        in ChatProvider
            { cpKind     = Ollama
            , cpHost     = baseUrl
            , cpModel    = model
            , cpChat     = callOllama cfg
            , cpChatJson = callOllamaJson cfg
            , cpStream   = streamOllama cfg
            }
    OpenAI ->
        ChatProvider
            { cpKind     = OpenAI
            , cpHost     = baseUrl
            , cpModel    = model
            , cpChat     = openaiCall baseUrl model Nothing
            , cpChatJson = openaiCall baseUrl model (Just "json")
            , cpStream   = openaiStream baseUrl model
            }

-- * OpenAI-compatible (llama.cpp llama-server) instance

-- | Non-streaming call against an OpenAI-compatible @/v1/chat/completions@
-- server. 'Just' "json" forces JSON output via @response_format@.
openaiCall :: Text -> Text -> Maybe Text -> Text -> [OllamaMessage] -> IO (Either Text Text)
openaiCall baseUrl model jsonFormat sys msgs = do
    result <- try go
    case result of
        Left (ex :: SomeException) -> pure $ Left $ "LLM connection failed: " <> T.pack (show ex)
        Right v                    -> pure v
  where
    go = do
        manager <- newManager defaultManagerSettings
        let url     = T.unpack baseUrl <> "/v1/chat/completions"
            allMsgs = OllamaMessage { role = "system", content = sys } : msgs
            body    = encode (openaiRequestBody model allMsgs False jsonFormat)
        req <- parseRequest url
        let req' = req
                { method          = "POST"
                , requestBody     = RequestBodyLBS body
                , requestHeaders  = [("Content-Type", "application/json")]
                , responseTimeout = responseTimeoutNone
                }
        resp <- httpLbs req' manager
        case eitherDecode (responseBody resp) of
            Left e   -> pure $ Left $ "Bad LLM response: " <> T.pack e
            Right parsed -> pure $ parseOpenAIContent parsed

-- | Streaming call against an OpenAI-compatible server. The response is a
-- sequence of @data: {…}@ SSE lines terminated by @data: [DONE]@; each
-- chunk's @choices[0].delta.content@ is passed to onToken.
openaiStream :: Text -> Text -> Text -> [OllamaMessage] -> (Text -> IO ()) -> IO (Either Text Text)
openaiStream baseUrl model sys msgs onToken = do
    acc <- newIORef T.empty
    result <- try (go acc)
    case result of
        Left (ex :: SomeException) -> pure $ Left $ "LLM connection failed: " <> T.pack (show ex)
        Right v                    -> pure v
  where
    go acc = do
        manager <- newManager defaultManagerSettings
        let url     = T.unpack baseUrl <> "/v1/chat/completions"
            allMsgs = OllamaMessage { role = "system", content = sys } : msgs
            body    = encode (openaiRequestBody model allMsgs True Nothing)
        req <- parseRequest url
        let req' = req
                { method          = "POST"
                , requestBody     = RequestBodyLBS body
                , requestHeaders  = [("Content-Type", "application/json")]
                , responseTimeout = responseTimeoutNone
                }
        withResponse req' manager $ \resp ->
            drainBody acc (responseBody resp) ""

    drainBody acc reader buf = do
        bytes <- brRead reader
        if BS.null bytes
            then Right <$> readIORef acc
            else do
                let combined         = buf <> bytes
                    endsWithNewline  = BS.last combined == 10
                    ls               = BSC.lines combined
                    (complete, left) =
                        if endsWithNewline then (ls, "")
                        else if null ls    then ([], combined)
                        else                    (init ls, last ls)
                isDone <- processLines acc complete
                if isDone
                    then Right <$> readIORef acc
                    else drainBody acc reader left

    processLines _   []     = pure False
    processLines acc (l:ls) = do
        done <- processLine acc l
        if done then pure True else processLines acc ls

    processLine acc line = case sseDataPayload (TEnc.decodeUtf8 line) of
        Nothing               -> pure False
        Just payload
            | payload == "[DONE]" -> pure True
            | otherwise -> case eitherDecode (BL.fromStrict (TEnc.encodeUtf8 payload)) of
                Left _         -> pure False
                Right chunk -> case parseOpenAISSEDelta chunk of
                    Nothing      -> pure False
                    Just delta
                        | T.null delta -> pure False
                        | otherwise    -> do
                            modifyIORef acc (<> delta)
                            onToken delta
                            pure False