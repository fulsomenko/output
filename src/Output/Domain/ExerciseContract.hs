{-# LANGUAGE OverloadedStrings #-}

-- | Pure contract every generated exercise must satisfy, independent of who
-- generates it (LLM today, fixtures tomorrow). Strict JSON parsing returns
-- explicit rejection reasons (no silent drops); validation is pure.
module Output.Domain.ExerciseContract
  ( Exercise(..)
  , PromptAnswer(..)
  , ConjugationExercise(..)
  , StoryExercise(..)
  , Tense(..)
  , maxBatchSize
  , parseExerciseBatch
  , validateExercise
  , validateExerciseBatch
  ) where

import Data.Aeson
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as A
import Data.Char (ord)
import qualified Data.Text as T
import Data.Text (Text)
import qualified Data.Vector as V

-- * Types

-- | Prompt/answer pair used by cloze and translation exercises.
data PromptAnswer = PromptAnswer
    { paPrompt :: Text
    , paAnswer :: Text
    , paHint   :: Maybe Text
    } deriving (Show, Eq)

data Tense = Past | Present | Future
    deriving (Show, Eq, Enum, Bounded)

data ConjugationExercise = ConjugationExercise
    { ceStem   :: Text
    , ceTense  :: Tense
    , ceAnswer :: Text
    , ceHint   :: Maybe Text
    } deriving (Show, Eq)

data StoryExercise = StoryExercise
    { seTitle :: Text
    , seBody  :: Text
    } deriving (Show, Eq)

data Exercise
    = Cloze PromptAnswer
    | Translation PromptAnswer
    | Conjugation ConjugationExercise
    | Story StoryExercise
    deriving (Show, Eq)

-- | Hard cap on how many exercises one generated batch may contain.
maxBatchSize :: Int
maxBatchSize = 10

-- * Aeson

instance FromJSON PromptAnswer where
    parseJSON = withObject "prompt answer" $ \o ->
        PromptAnswer <$> o .: "prompt" <*> o .: "answer" <*> o .:? "hint"

instance ToJSON PromptAnswer where
    toJSON pa = object
        [ "prompt" .= paPrompt pa
        , "answer" .= paAnswer pa
        , "hint"   .= paHint pa
        ]

instance ToJSON StoryExercise where
    toJSON se = object
        [ "title" .= seTitle se
        , "body"  .= seBody se
        ]
instance FromJSON StoryExercise where
    parseJSON = withObject "story exercise" $ \o ->
        StoryExercise <$> o .: "title" <*> o .: "body"

instance FromJSON Tense where
    parseJSON = withText "tense" $ \t -> case t of
        "past"    -> pure Past
        "present" -> pure Present
        "future"  -> pure Future
        other     -> fail ("unknown tense: " <> T.unpack other)

instance ToJSON Tense where
    toJSON Past    = toJSON ("past" :: Text)
    toJSON Present = toJSON ("present" :: Text)
    toJSON Future  = toJSON ("future" :: Text)

instance FromJSON ConjugationExercise where
    parseJSON = withObject "conjugation exercise" $ \o ->
        ConjugationExercise
            <$> o .: "stem"
            <*> o .: "form"
            <*> o .: "answer"
            <*> o .:? "hint"

instance ToJSON ConjugationExercise where
    toJSON ce = object
        [ "stem"   .= ceStem ce
        , "form"   .= ceTense ce
        , "answer" .= ceAnswer ce
        , "hint"   .= ceHint ce
        ]

instance FromJSON Exercise where
    parseJSON v = do
        t <- exerciseTypeField v
        case t of
            "cloze"       -> Cloze <$> parseLabeled "cloze" v
            "translation" -> Translation <$> parseLabeled "translation" v
            "conjugation" -> Conjugation <$> parseLabeled "conjugation" v
            "story"       -> Story <$> parseLabeled "story" v
            other         -> fail ("unknown exercise type: " <> T.unpack other)

-- | Parse a value as the given exercise payload, labeling any parse failure
-- with the exercise type so rejection reasons are explicit.
parseLabeled :: FromJSON a => Text -> Value -> A.Parser a
parseLabeled label v = case A.parseEither parseJSON v of
    Left err  -> fail (T.unpack label <> ": " <> err)
    Right val -> pure val

instance ToJSON Exercise where
    toJSON (Cloze pa)       = withType "cloze" (toJSON pa)
    toJSON (Translation pa) = withType "translation" (toJSON pa)
    toJSON (Conjugation ce) = withType "conjugation" (toJSON ce)
    toJSON (Story se)       = withType "story" (toJSON se)

exerciseTypeField :: Value -> A.Parser Text
exerciseTypeField v = case v of
    Object o -> case KM.lookup (fromText "type") o of
        Just (String t) -> pure t
        Just _          -> fail "exercise \"type\" field must be a string"
        Nothing         -> fail "exercise is missing a \"type\" field"
    _ -> fail "each exercise must be a JSON object"

withType :: Text -> Value -> Value
withType t val = case val of
    Object o -> Object (KM.insert (fromText "type") (String t) o)
    _        -> Object (KM.singleton (fromText "type") (String t))

-- * Parsing

-- | Parse a batch of exercises from JSON. Every entry must carry an explicit
-- "type" tag; malformed entries are rejected with a reason, never dropped.
parseExerciseBatch :: Value -> Either Text [Exercise]
parseExerciseBatch (Array vs) = mapM parseExerciseValue (V.toList vs)
parseExerciseBatch _          = Left "exercise batch must be a JSON array"

parseExerciseValue :: Value -> Either Text Exercise
parseExerciseValue v = case A.parseEither parseJSON v of
    Left err -> Left (T.pack err)
    Right ex -> Right ex

-- * Validation

-- | Pure validation of a single exercise.
validateExercise :: Exercise -> Either Text Exercise
validateExercise (Cloze pa)        = Cloze <$> validatePromptAnswer pa
validateExercise (Translation pa)  = Translation <$> validatePromptAnswer pa
validateExercise (Conjugation ce)
    | T.null (ceAnswer ce)  = Left "empty answer"
    | not (isHangulText (ceStem ce))      = Left "non-Hangul stem"
    | not (isHangulText (ceAnswer ce))    = Left "non-Hangul answer"
    | otherwise = Right (Conjugation ce)
validateExercise (Story se)
    | T.null (seBody se) = Left "empty story body"
    | otherwise = Right (Story se)

validatePromptAnswer :: PromptAnswer -> Either Text PromptAnswer
validatePromptAnswer pa
    | T.null (paAnswer pa)           = Left "empty answer"
    | not (isHangulText (paAnswer pa)) = Left "non-Hangul answer"
    | otherwise = Right pa

-- | Validate a whole batch: cap of 'maxBatchSize' exercises, each valid.
validateExerciseBatch :: [Exercise] -> Either Text [Exercise]
validateExerciseBatch exs
    | length exs > maxBatchSize =
        Left ("batch exceeds the cap of " <> T.pack (show maxBatchSize) <> " exercises")
    | otherwise = mapM validateExercise exs

-- * Hangul check

isHangulText :: Text -> Bool
isHangulText t = not (T.null t) && T.all isHangulChar t

isHangulChar :: Char -> Bool
isHangulChar c =
    let n = ord c
    in  (n >= 0x1100 && n <= 0x11FF)   -- Jamo
     || (n >= 0x3140 && n <= 0x318F)   -- Compatibility Jamo
     || (n >= 0xA960 && n <= 0xA97C)   -- Jamo extended-A
     || (n >= 0xAC00 && n <= 0xD7A3)   -- Syllables