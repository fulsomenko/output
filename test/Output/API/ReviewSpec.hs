{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the API vertical slice (OUT-34): review-request parsing and
-- the pure review submission (SRS update + activity entry), plus an
-- integration test hitting GET /session/today and POST /review against a
-- MemoryRepository-backed environment.
module Output.API.ReviewSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.List (isInfixOf)
import Data.Time (LocalTime (..), fromGregorian, TimeOfDay (..))
import Network.HTTP.Client
    ( Manager
    , RequestBody (RequestBodyLBS)
    , defaultManagerSettings
    , httpLbs
    , method
    , newManager
    , parseRequest
    , requestBody
    , responseBody
    )
import Network.HTTP.Types (methodPost)
import Test.Hspec

import Output.API.Review (ReviewRequest (..), parseReviewRequest, reviewSubmission)
import Output.API.Server (ApiEnv (..), runApi)
import Output.Domain.Activity (ActivityEntry (..))
import Output.Domain.Types
    ( MasteryLevel (..)
    , TOPIK_Level (One)
    , VocabularyCard (..)
    , VocabularyId (..)
    , VocabularyState (..)
    , WordClass (..)
    , newVocabularyState
    )
import Output.Repository.Class
    ( ActivityRepository (logActivity)
    , VocabularyRepository (..) )
import qualified Output.Repository.Memory as Mem

spec :: Spec
spec = do
    let now = LocalTime (fromGregorian 2026 3 1) (TimeOfDay 10 0 0)

    describe "parseReviewRequest" $ do
        it "parses a valid review request" $
            parseReviewRequest (object ["vocabId" .= (3 :: Int), "rating" .= (4 :: Int)])
                `shouldBe` Just ReviewRequest { rrVocabId = 3, rrRating = 4 }

        it "rejects a rating out of range" $
            parseReviewRequest (object ["vocabId" .= (3 :: Int), "rating" .= (0 :: Int)])
                `shouldBe` Nothing

        it "rejects a rating above 4" $
            parseReviewRequest (object ["vocabId" .= (3 :: Int), "rating" .= (5 :: Int)])
                `shouldBe` Nothing

        it "rejects a missing field" $
            parseReviewRequest (object ["vocabId" .= (3 :: Int)])
                `shouldBe` Nothing

    describe "reviewSubmission" $ do
        let state0 = newVocabularyState (VocabularyId 3) now

        it "updates the SRS state (review count, next review date)" $ do
            let (newState, _) = reviewSubmission now state0 4
            vstReviewCount newState `shouldBe` 1
            vstNextReviewDate newState `shouldSatisfy` (> now)
            vstMasteryLevel newState `shouldSatisfy` (/= New)

        it "builds an activity entry for the review" $ do
            let (_, entry) = reviewSubmission now state0 3
            actVocabularyId entry `shouldBe` Just (VocabularyId 3)
            actSuccess entry `shouldBe` True
            actDate entry `shouldBe` now

        it "records an unsuccessful review for Again" $ do
            let (_, entry) = reviewSubmission now state0 1
            actSuccess entry `shouldBe` False

    describe "endpoints against MemoryRepository" $ do
        it "GET /session/today reflects due cards + new cap" $
            withMemoryServer now portA $ \manager -> do
                body <- getJson manager portA "/session/today"
                body `shouldSatisfy` contains "\"piVocabId\":1"  -- due card
                body `shouldSatisfy` contains "\"piVocabId\":2"  -- new card

        it "POST /review updates SRS state and returns it" $
            withMemoryServer now portB $ \manager -> do
                body <- postJson manager portB "/review"
                    (object ["vocabId" .= (1 :: Int), "rating" .= (4 :: Int)])
                body `shouldSatisfy` contains "\"vstReviewCount\":1"
                body `shouldSatisfy` contains "\"vstNextReviewDate\""

-- helpers ------------------------------------------------------------------

-- | Lazy-ByteString substring check (bodies here are tiny).
contains :: BL8.ByteString -> BL.ByteString -> Bool
contains needle body = isInfixOf (BL8.unpack needle) (BL8.unpack body)

-- | Distinct ports per test so the in-process servers never collide, and
-- both stay far from the default 8091.
portA, portB :: Int
portA = 18925
portB = 18926

-- | Seed a MemoryRepository (one due card, one unlearned card), start the
-- API on the given port with a MemoryRepository-backed 'ApiEnv', and hand
-- the action a ready HTTP manager. Ports are far from the default 8091 to
-- avoid clashing with a concurrently running API server; each test gets
-- its own port so the servers never collide.
withMemoryServer :: LocalTime -> Int -> (Manager -> IO ()) -> IO ()
withMemoryServer now port action = do
    store <- Mem.newMemoryRepository now
    let vid1 = VocabularyId 1
        vid2 = VocabularyId 2
        card1 = VocabularyCard vid1 Noun "물" "mul" ["water"] One [] [] Nothing Nothing Nothing
        card2 = VocabularyCard vid2 Noun "사과" "sagwa" ["apple"] One [] [] Nothing Nothing Nothing
        dueState = (newVocabularyState vid1 now) { vstNextReviewDate = now }
    Mem.runMemoryRepository store (saveVocabCard card1)
    Mem.runMemoryRepository store (saveVocabCard card2)
    Mem.runMemoryRepository store (saveVocabState dueState)

    let env = ApiEnv
            { envNow            = pure now
            , envAllVocabStates = Mem.runMemoryRepository store getAllVocabStates
            , envAllVocabCards  = Mem.runMemoryRepository store getAllVocabCards
            , envSaveVocabState = Mem.runMemoryRepository store . saveVocabState
            , envLogActivity    = Mem.runMemoryRepository store . logActivity
            }
    _ <- forkIO $ runApi env port
    waitForServer
    manager <- newManager defaultManagerSettings
    action manager
  where
    waitForServer = do
        ok <- tryProbe
        unless ok (threadDelay 100000 >> waitForServer)
    tryProbe = do
        r <- try $ do
            manager <- newManager defaultManagerSettings
            req <- parseRequest $ "http://127.0.0.1:" ++ show port ++ "/health"
            _ <- httpLbs req manager
            pure True
        pure (either (const False) (const True) (r :: Either SomeException Bool))

getJson :: Manager -> Int -> String -> IO BL.ByteString
getJson manager port path = do
    req <- parseRequest $ "http://127.0.0.1:" ++ show port ++ path
    responseBody <$> httpLbs req manager

postJson :: Manager -> Int -> String -> Value -> IO BL.ByteString
postJson manager port path body = do
    req0 <- parseRequest $ "http://127.0.0.1:" ++ show port ++ path
    let req = req0 { method = methodPost, requestBody = RequestBodyLBS (encode body) }
    responseBody <$> httpLbs req manager