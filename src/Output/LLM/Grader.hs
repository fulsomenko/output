{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | LLM grader core: check open-ended drill answers (writing/translation)
-- where exact match is too strict. The model call is injected, so the whole
-- flow is spec-able without a server or network. The grader returns a verdict
-- (correct/incorrect/ambiguous) plus a suggested SRS rating (1-4); the rating
-- maps onto Quality via the existing 'ratingToQuality'. Callers fall back to
-- exact match on model failure, so a drill is never blocked.
module Output.LLM.Grader
    ( VerdictKind(..)
    , Verdict(..)
    , verdictKindText
    , GraderRequest(..)
    , buildGraderRequest
    , ModelCall
    , GraderError(..)
    , parseVerdict
    , gradeAnswer
    , verdictToQuality
    , gradeWith
    ) where

import Data.Aeson
    ( FromJSON(..)
    , ToJSON(..)
    , eitherDecode
    , withObject
    , withText
    , (.:)
    , (.:?)
    )
import Data.Aeson.Types (parseFail)
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TEnc
import GHC.Generics (Generic)

import Output.Algorithm.SRS (Quality, ratingToQuality)
import Output.LLM.Client (OllamaConfig, OllamaMessage(..), callOllamaJson)

-- * Verdict contract

-- | The grader's three-way verdict on an open-ended answer.
data VerdictKind = Correct | Incorrect | Ambiguous
    deriving (Show, Eq, Generic)

instance FromJSON VerdictKind where
    parseJSON = withText "verdictKind" $ \t -> case T.toLower t of
        "correct"   -> pure Correct
        "incorrect" -> pure Incorrect
        "ambiguous" -> pure Ambiguous
        _           -> parseFail ("unknown verdict kind: " ++ T.unpack t)

instance ToJSON VerdictKind

-- | A parsed grading verdict: kind, suggested SRS rating (1-4), and a short
-- reason from the model.
data Verdict = Verdict
    { vdKind   :: VerdictKind
    , vdRating :: Int
    , vdReason :: Text
    } deriving (Show, Eq, Generic)

instance FromJSON Verdict where
    parseJSON = withObject "verdict" $ \o -> do
        k  <- o .: "verdict"
        r  <- o .: "rating"
        mr <- o .:? "reason"
        pure (Verdict k r (fromMaybe "" mr))

instance ToJSON Verdict

-- | Render a verdict kind as lowercase text (for UI display).
verdictKindText :: VerdictKind -> Text
verdictKindText Correct   = "correct"
verdictKindText Incorrect = "incorrect"
verdictKindText Ambiguous = "ambiguous"

-- * Request assembly

-- | A fully-assembled grading request: system prompt (JSON-output
-- instructions) and user prompt (question + expected + learner's answer).
data GraderRequest = GraderRequest
    { grSystem :: Text
    , grUser   :: Text
    } deriving (Show, Eq)

-- | Assemble the grading request: present the question, the expected answer,
-- and the learner's answer; instruct a JSON verdict in the system prompt.
-- Pure.
buildGraderRequest :: Text -> Text -> Text -> GraderRequest
buildGraderRequest question expected actual = GraderRequest
    { grSystem = systemPrompt
    , grUser = T.unlines
        [ "Question: " <> question
        , "Expected answer: " <> expected
        , "Learner's answer: " <> actual
        , ""
        , "Respond with ONLY a JSON object: {\"verdict\": \"correct\" | \
          \\"incorrect\" | \"ambiguous\", \"rating\": <1-4>, \"reason\": <short reason>}."
        ]
    }
  where
    systemPrompt = T.unlines
        [ "You are a Korean language teacher grading a student's answer."
        , "Judge whether the learner's answer matches the expected answer in meaning"
        , "(it need not be character-identical). Respond with ONLY a JSON object —"
        , "no prose, no markdown. \"rating\" is a suggested SRS rating: 1=again,"
        , "2=hard, 3=good, 4=easy."
        ]

-- * Parse

-- | An injected model call: (system prompt, user prompt) -> response text.
type ModelCall = Text -> Text -> IO (Either Text Text)

data GraderError
    = GraderModelError Text   -- ^ the model call failed (network, etc.)
    | GraderMalformed Text    -- ^ response unparseable or invalid
    deriving (Show, Eq)

-- | Parse a model response into a 'Verdict': JSON-decode, then validate the
-- suggested rating is in 1-4. Explicit rejection reasons, never a silent drop.
parseVerdict :: Text -> Either Text Verdict
parseVerdict t = case eitherDecode (BL.fromStrict (TEnc.encodeUtf8 t)) :: Either String Verdict of
    Left e -> Left (T.pack e)
    Right v
        | vdRating v < 1 || vdRating v > 4 -> Left "rating out of range (expected 1-4)"
        | otherwise                        -> Right v

-- | Call the model and parse the verdict. Model-call failures surface as
-- 'GraderModelError'; unparseable or invalid output as 'GraderMalformed'.
-- Never crashes.
gradeAnswer :: ModelCall -> GraderRequest -> IO (Either GraderError Verdict)
gradeAnswer call req = do
    r <- call (grSystem req) (grUser req)
    case r of
        Left e  -> pure (Left (GraderModelError e))
        Right t -> case parseVerdict t of
            Right v -> pure (Right v)
            Left e  -> pure (Left (GraderMalformed e))

-- * Score to quality mapping

-- | Map a verdict's suggested rating (1-4) onto the SRS Quality scale,
-- reusing the existing 'ratingToQuality' mapping.
verdictToQuality :: Verdict -> Quality
verdictToQuality v = ratingToQuality (vdRating v)

-- * Production wiring

-- | Grade for real: Ollama in JSON mode.
gradeWith :: OllamaConfig -> Text -> Text -> Text -> IO (Either GraderError Verdict)
gradeWith cfg question expected actual =
    gradeAnswer (ollamaModelCall cfg) (buildGraderRequest question expected actual)
  where
    ollamaModelCall :: OllamaConfig -> ModelCall
    ollamaModelCall ocfg sys user =
        callOllamaJson ocfg sys [OllamaMessage { role = "user", content = user }]