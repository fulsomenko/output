{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the HTTP API skeleton (OUT-33): the wai app serves a health
-- endpoint and JSON-serializes core model types. The health endpoint is
-- tested end-to-end against a real warp server on a test port.
module Output.API.ServerSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, try)
import Data.Aeson (decode, encode)
import Network.HTTP.Client
    ( defaultManagerSettings
    , httpLbs
    , newManager
    , parseRequest
    , responseStatus
    )
import Network.HTTP.Types.Status (statusCode)
import Test.Hspec

import Output.API.Server (runApi, defaultApiEnv)
import Output.Domain.Types (VocabularyCard (..), VocabularyId (..), TOPIK_Level (..), WordClass (..))

-- | Test port, far from the default 8091 to avoid clashing with a
-- concurrently running API server.
testApiPort :: Int
testApiPort = 18923

spec :: Spec
spec = do
    -- One server for the whole suite: forked once, port probed until ready.
    beforeAll_ startTestServer $ do
        describe "GET /health" $
            it "returns 200 from a running server" $
                getStatusCode "/health" `shouldReturn` 200

        describe "unknown routes" $
            it "404 for an unknown path" $
                getStatusCode "/nope" `shouldReturn` 404

        describe "model JSON serialization" $
            it "round-trips a VocabularyCard through its Aeson instance" $ do
                let card = VocabularyCard
                        { vocabId = VocabularyId 1
                        , wordClass = Noun
                        , korean = "물"
                        , romanization = "mul"
                        , english = ["water"]
                        , topicLevel = One
                        , exampleSentences = ["물 주세요."]
                        , exampleTranslations = ["Water, please."]
                        , vcKoreanDefinition = Nothing
                        , vcWordGrade = Nothing
                        , vcPronunciation = Nothing
                        }
                decode (encode card) `shouldBe` Just card

-- | Fork the API server on the test port and wait until it accepts requests.
startTestServer :: IO ()
startTestServer = do
    _ <- forkIO $ runApi defaultApiEnv testApiPort
    waitForServer (0 :: Int)
  where
    waitForServer :: Int -> IO ()
    waitForServer attempts
        | attempts > 50 = pure ()   -- give up; the tests will fail loudly
        | otherwise = do
            ok <- tryProbe
            if ok then pure () else threadDelay 100000 >> waitForServer (attempts + 1)

    tryProbe = do
        r <- try $ do
            manager <- newManager defaultManagerSettings
            req <- parseRequest $ "http://127.0.0.1:" ++ show testApiPort ++ "/health"
            _ <- httpLbs req manager
            pure True
        pure (either (const False) (const True) (r :: Either SomeException Bool))

-- | GET a path on the test server and return its HTTP status code.
getStatusCode :: String -> IO Int
getStatusCode path = do
    manager <- newManager defaultManagerSettings
    req <- parseRequest $ "http://127.0.0.1:" ++ show testApiPort ++ path
    resp <- httpLbs req manager
    pure (statusCode (responseStatus resp))