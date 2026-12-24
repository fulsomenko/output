{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}

-- | On-disk cache for KRDICT lookups. The Open API is rate-limited, so every
-- consumer should be cache-first: a hit returns the stored words without any
-- HTTP call; a miss falls through to the network and stores the result.
--
-- The pure logic (lookup/insert over 'CacheEntry' lists) is separated from the
-- IO layer ('lookupCachedWith' takes the fetch function, so tests can inject
-- one; 'lookupCached' is the production entry point).
module Output.Dict.Cache
    ( CacheEntry(..)
    , cacheLookup
    , cacheInsert
    , cacheFilePath
    , cacheLoadFile
    , cacheWriteFile
    , lookupCachedWith
    , lookupCached
    ) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeFileStrict', encodeFile)
import Data.Foldable (asum)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Output.Dict.Krdict (KrdictError, KrdictWord (..), krdictLookup)

-- | One cached lookup: the headword queried and the words KRDICT returned.
data CacheEntry = CacheEntry
    { ceHeadword :: Text
    , ceWords    :: [KrdictWord]
    } deriving (Show, Eq, Generic)

instance FromJSON CacheEntry
instance ToJSON CacheEntry

-- | Default location of the cache file (relative to CWD, like other data files).
cacheFilePath :: FilePath
cacheFilePath = "data/user-data/krdict-cache.json"

-- | Look up a headword in the cache. Pure.
cacheLookup :: Text -> [CacheEntry] -> Maybe [KrdictWord]
cacheLookup word = asum . map matching
  where
    matching e
        | ceHeadword e == word = Just (ceWords e)
        | otherwise            = Nothing

-- | Insert (or replace) an entry keyed by the first word's headword.
-- Deduplicates: at most one entry per headword. Pure.
cacheInsert :: [CacheEntry] -> [KrdictWord] -> [CacheEntry]
cacheInsert cache ws = case ws of
    []     -> cache
    (w:_)  -> filter ((/= kwWord w) . ceHeadword) cache ++ [CacheEntry (kwWord w) ws]

-- | Load the cache file. A missing or corrupt file is treated as an empty
-- cache (never fatal — the network is the source of truth).
cacheLoadFile :: FilePath -> IO [CacheEntry]
cacheLoadFile path = do
    result <- try (eitherDecodeFileStrict' path) :: IO (Either IOException (Either String [CacheEntry]))
    case result of
        Left _IOException            -> pure []
        Right (Right entries)        -> pure entries
        Right (Left _parseError)     -> pure []

-- | Write the cache file, creating parent directories as needed.
cacheWriteFile :: FilePath -> [CacheEntry] -> IO ()
cacheWriteFile path entries = do
    createDirectoryIfMissing True (takeDirectory path)
    encodeFile path entries

-- | Cache-first lookup with an injected fetch function (for testing without
-- network access). On a miss the fetch result is written back to the cache;
-- fetch errors are propagated unchanged and never cached.
lookupCachedWith
    :: (Text -> IO (Either KrdictError [KrdictWord]))  -- ^ network fetch
    -> FilePath                                         -- ^ cache file
    -> Text                                             -- ^ headword
    -> IO (Either KrdictError [KrdictWord])
lookupCachedWith fetch cachePath word = do
    cached <- cacheLoadFile cachePath
    case cacheLookup word cached of
        Just ws -> pure (Right ws)
        Nothing -> do
            result <- fetch word
            case result of
                Right ws -> do
                    cacheWriteFile cachePath (cacheInsert cached ws)
                    pure (Right ws)
                Left err -> pure (Left err)

-- | Production cache-first lookup: check 'cacheFilePath', fall back to
-- 'krdictLookup' on a miss. Same 'Either KrdictError' shape as 'krdictLookup',
-- so existing callers need no error-handling changes.
lookupCached :: Text -> Text -> IO (Either KrdictError [KrdictWord])
lookupCached key word = lookupCachedWith (krdictLookup key) cacheFilePath word