{-# LANGUAGE OverloadedStrings #-}

-- | LLM example-sentence backfill: fill example sentences (and translations)
-- on hollow learned-word cards — those saved via KRDICT that lack examples,
-- so retrieval drills degrade to recognition. The model call is injected, so
-- the whole flow is spec-able without a server or network. Existing examples
-- are never overwritten; model failures are values, never fatal.
module Output.LLM.Backfill
    ( needsExamples
    , BackfillRequest(..)
    , buildBackfillRequest
    , ModelCall
    , BackfillError(..)
    , parseExamples
    , parseWithRetry
    , applyExamples
    , BackfillOutcome(..)
    , outcomeCard
    , backfillFold
    , backfillWith
    ) where

import Data.Aeson (FromJSON(..), eitherDecode, withObject, (.:), (.:?))
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TEnc

import Output.Domain.Types (VocabularyCard(..))
import Output.LLM.Client (OllamaConfig, OllamaMessage(..), callOllamaJson)

-- * Hollow-card detection

-- | A card is hollow for backfill purposes when it lacks example sentences —
-- the thing that makes retrieval drills meaningful rather than recognition.
needsExamples :: VocabularyCard -> Bool
needsExamples card = null (exampleSentences card)

-- * Request assembly

-- | A fully-assembled backfill request: system prompt (JSON-output
-- instructions) and user prompt (the word plus gloss context).
data BackfillRequest = BackfillRequest
    { bfSystem :: Text
    , bfUser   :: Text
    } deriving (Show, Eq)

-- | Assemble the request: name the headword, give the English gloss when
-- known, and instruct JSON output in the system prompt. Pure.
buildBackfillRequest :: VocabularyCard -> BackfillRequest
buildBackfillRequest card = BackfillRequest
    { bfSystem = systemPrompt
    , bfUser = T.unlines $
        [ "Give 2-3 example sentences using the Korean word \"" <> korean card <> "\"." ]
        ++ glossLine
        ++ [ "", "Respond with ONLY a JSON array of objects with \"sentence\" and \"translation\" fields." ]
    }
  where
    glossLine
        | null (english card) = []
        | otherwise           = [ "It means: " <> T.intercalate ", " (english card) <> "." ]

    systemPrompt = T.unlines
        [ "You are a Korean vocabulary teacher."
        , "Respond with ONLY a JSON array — no prose, no markdown."
        , "Each element is an object with a \"sentence\" field (Korean) and a \"translation\" field (English)."
        ]

-- * Parse with one retry

-- | An injected model call: (system prompt, user prompt) -> response text.
type ModelCall = Text -> Text -> IO (Either Text Text)

data BackfillError
    = BackfillModelError Text   -- ^ the model call failed (network, etc.)
    | BackfillMalformed Text    -- ^ still unparseable after one retry
    deriving (Show, Eq)

-- | One example object in the model response. The translation is optional.
data ExampleItem = ExampleItem
    { eiSentence    :: Text
    , eiTranslation :: Text
    }

instance FromJSON ExampleItem where
    parseJSON = withObject "example" $ \o -> do
        s  <- o .:  "sentence"
        mt <- o .:? "translation"
        pure (ExampleItem s (fromMaybe "" mt))

-- | Parse a model response into (sentences, translations): JSON-decode an
-- array of example objects, then reject empty arrays and empty sentences.
-- Explicit rejection reasons, never a silent drop.
parseExamples :: Text -> Either Text ([Text], [Text])
parseExamples t = case eitherDecode (BL.fromStrict (TEnc.encodeUtf8 t)) :: Either String [ExampleItem] of
    Left e -> Left (T.pack e)
    Right items ->
        let sentences    = map eiSentence items
            translations = map eiTranslation items
        in if null sentences
             then Left "model returned no examples"
             else if any (T.null . T.strip) sentences
               then Left "model returned an empty example sentence"
               else Right (sentences, translations)

-- | Call the model, parse, and retry once on malformed output. Model-call
-- failures surface as 'BackfillModelError'; output that is still malformed
-- after the retry surfaces as 'BackfillMalformed'. Never crashes.
parseWithRetry :: ModelCall -> BackfillRequest -> IO (Either BackfillError ([Text], [Text]))
parseWithRetry call req = do
    r1 <- call (bfSystem req) (bfUser req)
    case r1 of
        Left e -> pure (Left (BackfillModelError e))
        Right t -> case parseExamples t of
            Right exs -> pure (Right exs)
            Left _ -> do
                r2 <- call (bfSystem req)
                    (bfUser req <> "\n\nYour previous response was not a valid JSON \
                    \array of examples. Respond with ONLY a JSON array.")
                case r2 of
                    Left e  -> pure (Left (BackfillModelError e))
                    Right t2 -> case parseExamples t2 of
                        Right exs -> pure (Right exs)
                        Left e2   -> pure (Left (BackfillMalformed e2))

-- * Apply only if empty

-- | Fill exampleSentences/exampleTranslations only when the card lacks them —
-- existing examples are never overwritten.
applyExamples :: ([Text], [Text]) -> VocabularyCard -> VocabularyCard
applyExamples (sentences, translations) card = card
    { exampleSentences    = if null (exampleSentences card) then sentences else exampleSentences card
    , exampleTranslations = if null (exampleTranslations card) && not (null translations)
                              then translations else exampleTranslations card
    }

-- * Fold over cards

-- | Outcome of backfilling one card.
data BackfillOutcome
    = Backfilled VocabularyCard              -- ^ hollow, model returned examples
    | SkippedBackfill VocabularyCard         -- ^ not hollow — already has examples
    | BackfillFailed Text VocabularyCard     -- ^ model call/malformed (reported, never fatal)
    deriving (Show, Eq)

-- | The card an outcome carries (backfilled or unchanged).
outcomeCard :: BackfillOutcome -> VocabularyCard
outcomeCard (Backfilled c)       = c
outcomeCard (SkippedBackfill c)  = c
outcomeCard (BackfillFailed _ c) = c

-- | Fold over cards with an injected model call. Non-hollow cards are skipped
-- without calling the model. Hollow cards: build request → parse-with-retry →
-- 'Backfilled' / 'BackfillFailed'. Failures are values, never exceptions.
backfillFold :: ModelCall -> [VocabularyCard] -> IO [BackfillOutcome]
backfillFold call = mapM backfillOne
  where
    backfillOne card
        | not (needsExamples card) = pure (SkippedBackfill card)
        | otherwise = do
            r <- parseWithRetry call (buildBackfillRequest card)
            case r of
                Right (sentences, translations) ->
                    pure (Backfilled (applyExamples (sentences, translations) card))
                Left (BackfillModelError e) -> pure (BackfillFailed e card)
                Left (BackfillMalformed e)   -> pure (BackfillFailed ("malformed: " <> e) card)

-- * Production wiring

-- | Backfill example sentences for real: Ollama in JSON mode.
backfillWith :: OllamaConfig -> [VocabularyCard] -> IO [BackfillOutcome]
backfillWith cfg = backfillFold (ollamaModelCall cfg)
  where
    ollamaModelCall :: OllamaConfig -> ModelCall
    ollamaModelCall ocfg sys user =
        callOllamaJson ocfg sys [OllamaMessage { role = "user", content = user }]