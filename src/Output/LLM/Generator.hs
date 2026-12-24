{-# LANGUAGE OverloadedStrings #-}

-- | LLM generator core: assemble a generation request seeded from the vocab
-- pool and the student profile, call Ollama in JSON mode, parse the response
-- into the Exercise contract with strict validation, retry once on malformed
-- output, and verify generated words against KRDICT before they enter the
-- SRS pool. The model call and the dictionary verify are injected, so the
-- whole flow is spec-able without a server or network.
module Output.LLM.Generator
    ( GenerationRequest(..)
    , buildGenerationRequest
    , GenerationError(..)
    , ModelCall
    , parseBatch
    , parseWithRetry
    , exerciseWord
    , VerifyFn
    , GeneratedBatch(..)
    , verifyExercises
    , generateExercisesWith
    ) where

import Control.Monad (forM)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TEnc

import Output.Domain.ExerciseContract
    ( Exercise(..)
    , PromptAnswer(..)
    , ConjugationExercise(..)
    , parseExerciseBatch
    , validateExerciseBatch
    )
import Output.Domain.StudentProfile (StudentProfile(..), SessionNote(..))
import Output.Domain.Types (VocabularyCard(..))
import Output.LLM.Client (OllamaConfig, OllamaMessage(..), callOllamaJson)
import Output.Dict.Cache (lookupCached)

-- * Request assembly

-- | A fully-assembled generation request: the system prompt (JSON-output
-- instructions) and the user prompt (vocab seed + profile notes).
data GenerationRequest = GenerationRequest
    { grSystem :: Text
    , grUser   :: Text
    } deriving (Show, Eq)

-- | Assemble the request: seed the user prompt with known-vocab headwords and
-- the student's profile notes so the model targets weak areas, and instruct
-- JSON output in the system prompt. Pure.
buildGenerationRequest :: Int -> [VocabularyCard] -> StudentProfile -> GenerationRequest
buildGenerationRequest count cards profile = GenerationRequest
    { grSystem = systemPrompt
    , grUser = T.unlines $
        [ "Generate " <> T.pack (show count) <> " Korean vocabulary exercises."
        , ""
        , "Known vocabulary (build on these words): "
            <> T.intercalate ", " (map korean cards)
        ] ++ noteLines ++ [ "", "Respond with ONLY a JSON array of exercises." ]
    }
  where
    noteLines
        | null (spNotes profile) = []
        | otherwise =
            [ "Student notes (target weak areas):" ]
            ++ map (\n -> "- " <> snContent n) (spNotes profile)

    systemPrompt = T.unlines
        [ "You are a Korean vocabulary exercise generator."
        , "Respond with ONLY a JSON array — no prose, no markdown."
        , "Each exercise is an object with a \"type\" field: \"cloze\", \
          \\"translation\", \"conjugation\", or \"story\"."
        ]

-- * Parse with one retry

-- | An injected model call: (system prompt, user prompt) -> response text.
type ModelCall = Text -> Text -> IO (Either Text Text)

data GenerationError
    = GenerationModelError Text   -- ^ the model call failed (network, etc.)
    | GenerationMalformed Text    -- ^ still unparseable after one retry
    deriving (Show, Eq)

-- | Parse a model response into exercises: JSON decode, then strict contract
-- validation. Explicit rejection reasons, never a silent drop.
parseBatch :: Text -> Either Text [Exercise]
parseBatch t = case Aeson.eitherDecode (BL.fromStrict (TEnc.encodeUtf8 t)) :: Either String Aeson.Value of
    Left e  -> Left (T.pack e)
    Right v -> parseExerciseBatch v >>= validateExerciseBatch

-- | Call the model, parse, and retry once on malformed output. Model-call
-- failures surface as 'GenerationModelError'; output that is still malformed
-- after the retry surfaces as 'GenerationMalformed'. Never crashes.
parseWithRetry :: ModelCall -> GenerationRequest -> IO (Either GenerationError [Exercise])
parseWithRetry call req = do
    r1 <- call (grSystem req) (grUser req)
    case r1 of
        Left e -> pure (Left (GenerationModelError e))
        Right t -> case parseBatch t of
            Right exs -> pure (Right exs)
            Left _ -> do
                r2 <- call (grSystem req)
                    (grUser req <> "\n\nYour previous response was not a valid JSON \
                    \exercise array. Respond with ONLY a JSON array of exercises.")
                case r2 of
                    Left e  -> pure (Left (GenerationModelError e))
                    Right t2 -> case parseBatch t2 of
                        Right exs -> pure (Right exs)
                        Left e2   -> pure (Left (GenerationMalformed e2))

-- * KRDICT verification

-- | The headword an exercise teaches, if any. Stories have no single headword.
exerciseWord :: Exercise -> Maybe Text
exerciseWord (Cloze pa)        = Just (paAnswer pa)
exerciseWord (Translation pa)  = Just (paAnswer pa)
exerciseWord (Conjugation ce)  = Just (ceAnswer ce)
exerciseWord (Story _)         = Nothing

-- | An injected verify function: is this headword verifiable in the dictionary?
type VerifyFn = Text -> IO Bool

data GeneratedBatch = GeneratedBatch
    { gbExercises :: [Exercise]   -- ^ verified; these enter the SRS pool
    , gbExcluded  :: [Text]       -- ^ unverifiable words, reported
    } deriving (Show, Eq)

-- | Verify each exercise's word; keep verifiable ones, exclude and report
-- unverifiable words. Exercises with no word (Story) pass through unverified.
verifyExercises :: VerifyFn -> [Exercise] -> IO GeneratedBatch
verifyExercises verify exs = do
    results <- forM exs $ \ex -> case exerciseWord ex of
        Nothing -> pure (Right ex)
        Just w  -> do
            ok <- verify w
            pure $ if ok then Right ex else Left w
    pure GeneratedBatch
        { gbExercises = [ e | Right e <- results ]
        , gbExcluded  = [ w | Left w <- results ]
        }

-- * Production wiring

-- | Generate + verify a batch for real: Ollama in JSON mode, KRDICT
-- verification (cache-first) against the supplied API key.
generateExercisesWith
    :: OllamaConfig
    -> Text              -- ^ KRDICT API key
    -> GenerationRequest
    -> IO (Either GenerationError GeneratedBatch)
generateExercisesWith cfg apiKey req = do
    parsed <- parseWithRetry (ollamaModelCall cfg) req
    case parsed of
        Left e        -> pure (Left e)
        Right exs     -> Right <$> verifyExercises (krdictVerify apiKey) exs
  where
    ollamaModelCall :: OllamaConfig -> ModelCall
    ollamaModelCall ocfg sys user =
        callOllamaJson ocfg sys [OllamaMessage { role = "user", content = user }]

    krdictVerify :: Text -> Text -> IO Bool
    krdictVerify key word = do
        result <- lookupCached key word
        pure $ case result of
            Right (w:_) -> True
            _           -> False