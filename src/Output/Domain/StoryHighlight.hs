{-# LANGUAGE OverloadedStrings #-}

-- | Story highlighting + inline save core (OUT-35): segment a story into
-- known/unknown word segments against the learner's pool, find the story
-- sentence a word was read in (the example sentence for the saved card),
-- and attach that sentence to a card. Pure — no IO.
module Output.Domain.StoryHighlight
    ( StorySegment (..)
    , segmentStory
    , storySentenceFor
    , unknownWords
    , storyHeadword
    , withStoryExample
    ) where

import Data.Char (isPunctuation, isSpace)
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

import Output.Domain.Types (VocabularyCard (..))

-- | One word of a story and whether the learner knows it.
data StorySegment = StorySegment
    { segWord  :: Text   -- ^ the word as it appears (punctuation included)
    , segKnown :: Bool   -- ^ headword (punctuation stripped) is in the pool
    } deriving (Show, Eq)

-- | Split a story into word segments. A word counts as known when its
-- headword (trailing/leading punctuation stripped) is in the known set.
segmentStory :: Set Text -> Text -> [StorySegment]
segmentStory known text =
    [ StorySegment w (storyHeadword w `Set.member` known)
    | w <- T.words text
    ]

-- | The first sentence of the story containing the word (whitespace
-- trimmed), or 'Nothing' when the word does not occur. Used as the example
-- sentence when a story word is saved to the SRS pool.
storySentenceFor :: Text -> Text -> Maybe Text
storySentenceFor story word =
    listToMaybe [ s | s <- sentencesOf story, word `T.isInfixOf` s ]

-- | Split a story into sentences on . ! ? (punctuation kept with the
-- sentence); empty sentences are dropped.
sentencesOf :: Text -> [Text]
sentencesOf = filter (not . T.null) . map T.strip . go
  where
    go t = case breakOnSentenceEnd t of
        Nothing        -> [t]
        Just (s, rest) -> s : go rest
    breakOnSentenceEnd t =
        let (before, after) = T.break (\c -> c == '.' || c == '!' || c == '?') t
        in if T.null after
             then Nothing
             else Just (before <> T.take 1 after, T.drop 1 after)

-- | The headword of a segment: surrounding punctuation and whitespace
-- stripped. Used for KRDICT lookups and the unknown-word list.
storyHeadword :: Text -> Text
storyHeadword w =
    T.dropWhile (\c -> isPunctuation c || isSpace c)
        $ T.dropWhileEnd (\c -> isPunctuation c || isSpace c) w

-- | Headwords of the unknown segments (punctuation-only segments dropped).
-- The story screen uses this as the cursor list for inline lookups.
unknownWords :: [StorySegment] -> [Text]
unknownWords = filter (not . T.null) . map (storyHeadword . segWord) . filter (not . segKnown)

-- | Attach a story sentence as an example sentence of the card (no
-- duplicates; existing examples are kept).
withStoryExample :: Text -> VocabularyCard -> VocabularyCard
withStoryExample sentence card
    | sentence `elem` exampleSentences card = card
    | otherwise = card { exampleSentences = exampleSentences card ++ [sentence] }