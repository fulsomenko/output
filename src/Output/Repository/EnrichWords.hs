{-# LANGUAGE OverloadedStrings #-}

-- | Batch backfill of hollow learned-word cards: find cards missing an
-- English gloss or a Korean definition and fill them from KRDICT (the
-- caller supplies a cache-first fetch). The decision logic here is pure;
-- the fetch is injected, so specs exercise it with a fake — no network.
module Output.Repository.EnrichWords
    ( needsEnrichment
    , fillMissing
    , EnrichOutcome(..)
    , outcomeCard
    , enrichFold
    ) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import qualified Data.Text as T

import Output.Domain.Types (VocabularyCard(..))
import Output.Dict.Krdict (KrdictWord(..), englishTranslations, krdictEnrichFields)

-- | A card is hollow when it lacks an English gloss or a Korean definition —
-- the two things that make retrieval drills meaningful.
needsEnrichment :: VocabularyCard -> Bool
needsEnrichment card =
    null (english card) || maybe True (T.null . T.strip) (vcKoreanDefinition card)

-- | Fill only the missing fields from a KRDICT word; fields already present
-- on the card are preserved.
fillMissing :: VocabularyCard -> KrdictWord -> VocabularyCard
fillMissing card w = card
    { english            = if null (english card) then englishTranslations w else english card
    , vcKoreanDefinition = vcKoreanDefinition card <|> def
    , vcWordGrade        = vcWordGrade card        <|> grade
    , vcPronunciation    = vcPronunciation card    <|> pron
    }
  where
    (def, grade, pron) = krdictEnrichFields w

-- | Outcome of enriching one card.
data EnrichOutcome
    = Enriched VocabularyCard              -- ^ hollow, KRDICT had data
    | SkippedEnrichment VocabularyCard     -- ^ not hollow, or KRDICT had no data
    | EnrichmentFailed Text VocabularyCard -- ^ fetch failed (reported, never fatal)
    deriving (Show, Eq)

-- | The card an outcome carries (enriched or unchanged).
outcomeCard :: EnrichOutcome -> VocabularyCard
outcomeCard (Enriched c)           = c
outcomeCard (SkippedEnrichment c)  = c
outcomeCard (EnrichmentFailed _ c) = c

-- | Fold over cards with an injected fetch. Non-hollow cards are skipped
-- without fetching. Hollow cards: fetch → 'Enriched' / 'EnrichmentFailed' /
-- 'SkippedEnrichment'. Failures are values, never exceptions.
enrichFold :: (Text -> IO (Either Text (Maybe KrdictWord)))
           -> [VocabularyCard]
           -> IO [EnrichOutcome]
enrichFold fetch = mapM enrichOne
  where
    enrichOne card
        | not (needsEnrichment card) = pure (SkippedEnrichment card)
        | otherwise = do
            r <- fetch (korean card)
            case r of
                Left err        -> pure (EnrichmentFailed err card)
                Right Nothing   -> pure (SkippedEnrichment card)
                Right (Just kw) -> pure (Enriched (fillMissing card kw))