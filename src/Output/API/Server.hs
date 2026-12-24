{-# LANGUAGE OverloadedStrings #-}

-- | HTTP API skeleton (OUT-33): a minimal wai app serving the core model.
-- Handlers are thin — they delegate to model functions and never encode
-- business rules. 'runApi' starts the server on a configurable port so it
-- can run alongside the TUI.
module Output.API.Server
    ( apiApp
    , runApi
    , defaultApiPort
    ) where

import Data.Aeson (encode, object, (.=))
import Data.Aeson.Types (Value)
import Network.HTTP.Types (Status, status200, status404)
import Network.Wai (Application, Response, pathInfo, responseLBS)
import Network.Wai.Handler.Warp (run)

-- | Default port for the API server (configurable via 'runApi').
defaultApiPort :: Int
defaultApiPort = 8091

-- | The API application. Routes:
--
-- * @GET /health@ — 200 with a JSON status body
-- * anything else — 404
--
-- More routes (session, review) land on top of this skeleton in OUT-34.
apiApp :: Application
apiApp req respond = case pathInfo req of
    ["health"] -> respond (jsonResponse status200 (object ["status" .= ("ok" :: String)]))
    _          -> respond (jsonResponse status404 (object []))

-- | Run the API server on the given port (blocks).
runApi :: Int -> IO ()
runApi port = run port apiApp

-- helpers ------------------------------------------------------------------

jsonResponse :: Status -> Value -> Response
jsonResponse st body =
    responseLBS st [("Content-Type", "application/json")] (encode body)