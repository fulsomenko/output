{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | LLM engine registry and model discovery backing the engine/model picker.
-- An engine is a named endpoint — an Ollama server, or an OpenAI-compatible
-- llama.cpp llama-server — persisted in @data/user-data/engines.json@. This
-- module loads the registry (falling back to sensible defaults when the file
-- is absent or corrupt) and fetches the models an engine currently serves,
-- gracefully handling offline engines.
module Output.LLM.Engine
    ( Engine(..)
    , workstationHost
    , defaultEngines
    , defaultEnginesPath
    , loadEngines
    , saveEngines
    , loadEnginesFrom
    , saveEnginesTo
    , modelsPath
    , parseEngineModels
    , fetchModelsWith
    , fetchModels
    , applyEngineSelection
    , firstLoadedEngine
    , detectLoadedEngine
    , probeEngine
    ) where

import Control.Exception (try, SomeException)
import Data.Aeson (FromJSON, ToJSON, decode, encode)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TEnc
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Generics (Generic)
import Network.HTTP.Client
import Network.HTTP.Types (statusCode)
import System.Directory (doesFileExist, createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Output.Domain.Settings (AppSettings (..), ProviderKind (..))
import Output.LLM.Provider (parseOllamaModels, parseOpenAIModels)

-- | A named LLM engine endpoint: a base URL plus the protocol it speaks.
data Engine = Engine
    { engineName :: Text        -- ^ Display name; unique, used as the dedup key.
    , engineHost :: Text        -- ^ Base URL, e.g. "http://localhost:11434".
    , engineKind :: ProviderKind
    } deriving (Show, Eq, Generic)

instance FromJSON Engine
instance ToJSON Engine

-- | Sensible defaults when engines.json is absent or unreadable: the local
-- Ollama server plus the a-workstation llama.cpp instances.
-- | Tailscale address of a-workstation. The bare name @a-workstation@ resolves
-- to a LAN address that is unreachable from off-network machines, whereas the
-- Tailscale address works both on the home LAN and off-network (mirrors the
-- @HostName@ in the ssh config). The registry addresses the llama.cpp
-- instances by this IP so they are reachable wherever the app runs.
workstationHost :: Text
workstationHost = "100.64.0.5"

-- | The seven mutually-exclusive VRAM-gated inference endpoints on a-workstation
-- (plus a local Ollama). Only one llama.cpp instance holds the GPU at a time;
-- the picker's loaded-engine detection finds whichever is currently serving.
defaultEngines :: [Engine]
defaultEngines =
    [ Engine "ollama"       ("http://localhost:11434")                    Ollama
    , Engine "llama-server" ("http://" <> workstationHost <> ":18080")    OpenAI
    , Engine "ampere"       ("http://" <> workstationHost <> ":18082")    OpenAI
    , Engine "vendor-iq4nl" ("http://" <> workstationHost <> ":18084")    OpenAI
    , Engine "vendor-q80"   ("http://" <> workstationHost <> ":18086")    OpenAI
    , Engine "nemotron"     ("http://" <> workstationHost <> ":18088")    OpenAI
    , Engine "nemotron-4b"  ("http://" <> workstationHost <> ":18090")    OpenAI
    ]

-- | Where the engine registry is persisted (relative to the repo root).
defaultEnginesPath :: FilePath
defaultEnginesPath = "data/user-data/engines.json"

-- | The model-list endpoint path for a provider kind.
modelsPath :: ProviderKind -> String
modelsPath Ollama = "/api/tags"
modelsPath OpenAI = "/v1/models"

-- | Parse the models an engine serves from a model-list response body,
-- dispatching on the engine's kind. '[]' for malformed input.
parseEngineModels :: Engine -> Text -> [Text]
parseEngineModels e body = case engineKind e of
    Ollama -> parseOllamaModels body
    OpenAI -> parseOpenAIModels body

-- | Fetch an engine's models through an injectable fetch function — the seam
-- the specs use to avoid real network I/O. 'Left' propagates the fetch error
-- (engine offline); 'Right' parses the body into model names/ids.
fetchModelsWith :: (String -> IO (Either Text Text)) -> Engine -> IO (Either Text [Text])
fetchModelsWith fetch e = do
    let url = T.unpack (engineHost e) ++ modelsPath (engineKind e)
    result <- fetch url
    pure $ case result of
        Left err   -> Left err
        Right body -> Right (parseEngineModels e body)

-- | Fetch an engine's models over HTTP. Graceful: 'Left' on connection failure
-- or a non-2xx status, never throws.
fetchModels :: Engine -> IO (Either Text [Text])
fetchModels = fetchModelsWith httpGetBody

-- | Load the engine registry from a file; defaults when absent or corrupt.
loadEnginesFrom :: FilePath -> IO [Engine]
loadEnginesFrom filePath = do
    exists <- doesFileExist filePath
    if not exists
        then pure defaultEngines
        else do
            content <- BL.readFile filePath
            pure $ maybe defaultEngines id (decode content :: Maybe [Engine])

-- | Save the engine registry to a file, creating parent directories.
saveEnginesTo :: FilePath -> [Engine] -> IO ()
saveEnginesTo filePath engines = do
    createDirectoryIfMissing True (takeDirectory filePath)
    BL.writeFile filePath (encode engines)

-- | Load the engine registry from the default path.
loadEngines :: IO [Engine]
loadEngines = loadEnginesFrom defaultEnginesPath

-- | Save the engine registry to the default path.
saveEngines :: [Engine] -> IO ()
saveEngines = saveEnginesTo defaultEnginesPath

-- | Apply an engine+model pick to the app settings: the picked engine becomes
-- the active provider/host and the model the active model. Other settings are
-- left untouched. This is the pure core of the picker's persistence.
applyEngineSelection :: AppSettings -> Engine -> Text -> AppSettings
applyEngineSelection s engine model = s
    { settingsProvider    = engineKind engine
    , settingsOllamaHost  = engineHost engine
    , settingsOllamaModel = model
    }

-- | Pure core of loaded-engine detection: from a list of @(engine, probe
-- result)@ pairs, return the first engine that is up — i.e. its probe
-- succeeded with a non-empty model list — together with the first model it
-- serves. Engines that are offline ('Left') or serve no models are skipped.
-- 'Nothing' when no engine is loaded.
firstLoadedEngine :: [(Engine, Either Text [Text])] -> Maybe (Engine, Text)
firstLoadedEngine [] = Nothing
firstLoadedEngine ((e, Right (m:_)) : _) = Just (e, m)
firstLoadedEngine (_ : rest) = firstLoadedEngine rest

-- | Probe each engine in order and return the first that is currently loaded,
-- along with the first model it serves; 'Nothing' when none answers. The probe
-- function is injectable so specs avoid real network I/O — pass 'fetchModels'
-- (or 'probeEngine') for live detection.
detectLoadedEngine :: (Engine -> IO (Either Text [Text])) -> [Engine] -> IO (Maybe (Engine, Text))
detectLoadedEngine probe engines =
    firstLoadedEngine <$> mapM (\e -> fmap ((,) e) (probe e)) engines

-- | Live probe of a single engine: fetch the models it serves over HTTP.
-- Graceful — 'Left' when the engine is offline, never throws. This is the
-- probe 'detectLoadedEngine' uses for real detection.
probeEngine :: Engine -> IO (Either Text [Text])
probeEngine = fetchModels

-- | HTTP GET a URL, returning the body as 'Text' or 'Left' on failure
-- (connection error or non-2xx status).
httpGetBody :: String -> IO (Either Text Text)
httpGetBody url = do
    result <- try go
    case result of
        Left (ex :: SomeException) ->
            pure $ Left $ "engine unreachable: " <> T.pack (show ex)
        Right v -> pure v
  where
    go = do
        manager <- newManager defaultManagerSettings
        req <- parseRequest url
        resp <- httpLbs req manager
        let status = statusCode (responseStatus resp)
        if status >= 200 && status < 300
            then pure $ Right (TEnc.decodeUtf8With lenientDecode (BL.toStrict (responseBody resp)))
            else pure $ Left $ "engine returned HTTP " <> T.pack (show status)