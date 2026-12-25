{-# LANGUAGE OverloadedStrings #-}

-- | HTTP API over the core model (OUT-33 skeleton, OUT-34 vertical slice).
-- Handlers are thin: they load state through the 'ApiEnv' effects and
-- delegate every decision to pure model functions (SessionPlan, SM-2).
-- No business rules live here.
module Output.API.Server
    ( ApiEnv (..)
    , apiApp
    , runApi
    , defaultApiPort
    , defaultApiEnv
    ) where

import Data.Aeson (ToJSON, encode, eitherDecode, object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Time (LocalTime, getCurrentTime, utcToLocalTime, utc)
import Network.HTTP.Types (Status, methodGet, methodPost, status200, status400, status404)
import Network.Wai
    ( Application
    , Request
    , Response
    , ResponseReceived
    , consumeRequestBodyStrict
    , pathInfo
    , requestMethod
    , responseLBS
    )
import Network.Wai.Handler.Warp (run)

import Output.Algorithm.SessionPlan
    ( SessionConfig (..)
    , SessionPlan
    , defaultNewCardCap
    , defaultSessionCap
    , planSession
    )
import Output.Domain.Activity (ActivityEntry)
import Output.Domain.Types
    ( VocabularyCard (..)
    , VocabularyId (..)
    , VocabularyState (..)
    , newVocabularyState
    )
import Output.API.Review (ReviewRequest (..), parseReviewRequest, reviewSubmission)
import Output.Repository.Class
    ( getAllVocabCards, getAllVocabStates, logActivity, saveVocabState )
import Output.Repository.Json (runJsonRepository)

-- | Default port for the API server (configurable via 'runApi').
defaultApiPort :: Int
defaultApiPort = 8091

-- | The effects the handlers need. Injected so tests can back the API with
-- a 'MemoryRepository' instead of real files.
data ApiEnv = ApiEnv
    { envNow            :: IO LocalTime
    , envAllVocabStates :: IO (Map VocabularyId VocabularyState)
    , envAllVocabCards  :: IO [VocabularyCard]
    , envSaveVocabState :: VocabularyState -> IO ()
    , envLogActivity    :: ActivityEntry -> IO ()
    }

-- | The API application. Routes:
--
-- * @GET \/health@        — 200 with a JSON status body
-- * @GET \/session\/today@ — the day's SessionPlan (due cards + new cap)
-- * @POST \/review@        — body @{"vocabId": N, "rating": 1-4}@; applies
--   SM-2, persists the new state, logs the activity, returns the new state
-- * anything else          — 404 (malformed review body — 400)
apiApp :: ApiEnv -> Application
apiApp env req respond = case pathInfo req of
    ["health"] ->
        respond (jsonResponse status200 (object ["status" .= ("ok" :: String)]))
    ["session", "today"]
        | requestMethod req == methodGet ->
            handleSessionToday env respond
    ["review"]
        | requestMethod req == methodPost ->
            handleReview env req respond
    _ -> respond (jsonResponse status404 (object []))

-- | GET /session/today — delegate to 'planSession': due cards first, then
-- new cards up to the cap.
handleSessionToday :: ApiEnv -> (Response -> IO ResponseReceived) -> IO ResponseReceived
handleSessionToday env respond = do
    now    <- envNow env
    states <- envAllVocabStates env
    cards  <- envAllVocabCards env
    let newCandidates = [ vid | card <- cards, let vid = vocabId card, not (Map.member vid states) ]
        cfg = SessionConfig
            { scToday = now, scSessionCap = defaultSessionCap, scNewCardCap = defaultNewCardCap }
        plan = planSession cfg (Map.elems states) newCandidates :: SessionPlan
    respond (jsonResponse status200 plan)

-- | POST /review — parse the body, apply SM-2 via 'reviewSubmission',
-- persist the new state, log the activity, return the new state.
handleReview :: ApiEnv -> Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
handleReview env req respond = do
    body <- consumeRequestBodyStrict req
    case eitherDecode body of
        Left _ -> respond (jsonResponse status400 (object ["error" .= ("invalid JSON" :: String)]))
        Right value -> case parseReviewRequest value of
            Nothing -> respond (jsonResponse status400 (object ["error" .= ("rating must be 1-4" :: String)]))
            Just rr -> do
                now    <- envNow env
                states <- envAllVocabStates env
                cards  <- envAllVocabCards env
                let vid = VocabularyId (rrVocabId rr)
                    st  = case Map.lookup vid states of
                        Just s  -> Just s
                        Nothing
                            | any ((== vid) . vocabId) cards ->
                                Just (newVocabularyState vid now)  -- learned but not yet in the SRS pool
                            | otherwise -> Nothing
                case st of
                    Just state -> do
                        let (newState, entry) = reviewSubmission now state (rrRating rr)
                        envSaveVocabState env newState
                        envLogActivity env entry
                        respond (jsonResponse status200 newState)
                    Nothing ->
                        respond (jsonResponse status404 (object ["error" .= ("unknown vocabId" :: String)]))

-- | Run the API server on the given port (blocks).
runApi :: ApiEnv -> Int -> IO ()
runApi env port = run port (apiApp env)

-- | Production environment: file-backed repository + wall clock.
defaultApiEnv :: ApiEnv
defaultApiEnv = ApiEnv
    { envNow            = utcToLocalTime utc <$> getCurrentTime
    , envAllVocabStates = runJsonRepository getAllVocabStates
    , envAllVocabCards  = runJsonRepository getAllVocabCards
    , envSaveVocabState = runJsonRepository . saveVocabState
    , envLogActivity    = runJsonRepository . logActivity
    }

-- helpers ------------------------------------------------------------------

jsonResponse :: ToJSON a => Status -> a -> Response
jsonResponse st body =
    responseLBS st [("Content-Type", "application/json")] (encode body)