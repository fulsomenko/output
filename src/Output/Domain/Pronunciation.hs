{-# LANGUAGE OverloadedStrings #-}

-- | Pronunciation-aware reading annotations: a pure, display-only
-- projection from cached vocab cards to @[..]@ annotations for sound
-- changes (경음화, 연음). Missing or blank pronunciations render nothing;
-- there is no network access here — callers build the table from already
-- loaded cards (cache only).
module Output.Domain.Pronunciation
    ( pronunciationTable
    , annotatePronunciation
    ) where

import Data.Char (isPunctuation)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Output.Domain.Types (VocabularyCard(..))

-- | Build a headword -> pronunciation table from cards, skipping cards
-- without a usable (non-blank) cached pronunciation.
pronunciationTable :: [VocabularyCard] -> Map Text Text
pronunciationTable = Map.fromList . mapMaybe pron
  where
    pron card = do
        p <- vcPronunciation card
        let t = T.strip p
        if T.null t then Nothing else Just (korean card, t)

-- | Annotate Korean text with pronunciations of known words. Each
-- whitespace-separated token that matches a headword in the table renders
-- as @word[pronunciation]@; trailing punctuation is kept outside the
-- annotation. Tokens that don't match (unknown words, attached particles)
-- render unchanged. Display only — no IO, no network.
annotatePronunciation :: Map Text Text -> Text -> Text
annotatePronunciation table = T.unwords . map annotateToken . T.words
  where
    annotateToken tok =
        let core   = T.dropWhileEnd (\c -> isPunctuation c) tok
            suffix = T.drop (T.length core) tok
        in case Map.lookup core table of
            Just p | not (T.null p) -> core <> "[" <> p <> "]" <> suffix
            _ -> tok