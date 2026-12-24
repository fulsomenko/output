{-# LANGUAGE OverloadedStrings #-}

module Output.Dict.CacheSpec (spec) where

import Test.Hspec
import Control.Exception (try, SomeException)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)

import Output.Dict.Cache
    ( CacheEntry(..)
    , cacheLookup
    , cacheInsert
    , lookupCachedWith
    )
import Output.Dict.Krdict
    ( KrdictWord(..)
    , KrdictSense(..)
    , KrdictError(..)
    )

spec :: Spec
spec = do
    describe "cacheLookup" $ do
        it "returns the cached words for a known headword" $
            cacheLookup "나무" [entry "나무" [word 1 "나무"]] `shouldBe`
                Just [word 1 "나무"]

        it "returns Nothing for an unknown headword" $
            cacheLookup "사과" [entry "나무" [word 1 "나무"]] `shouldBe` Nothing

        it "returns Nothing for an empty cache" $
            cacheLookup "나무" [] `shouldBe` Nothing

    describe "cacheInsert" $ do
        it "adds a new entry" $
            cacheInsert [] [word 1 "나무"] `shouldBe` [entry "나무" [word 1 "나무"]]

        it "replaces an existing headword instead of duplicating it" $ do
            let cache = [entry "나무" [word 1 "나무"]]
            cacheInsert cache [word 2 "나무"] `shouldBe` [entry "나무" [word 2 "나무"]]

        it "keeps distinct headwords" $
            cacheInsert [entry "나무" [word 1 "나무"]] [word 2 "사과"]
                `shouldBe` [entry "나무" [word 1 "나무"], entry "사과" [word 2 "사과"]]

    describe "lookupCachedWith" $ do
        it "serves a cache hit without calling fetch" $ do
            prepareScratch
            seedCache [entry "나무" [word 1 "나무"]]
            calls <- newIORef (0 :: Int)
            result <- lookupCachedWith
                (\_ -> do modifyIORef' calls (+1); pure (Left (KrdictApiError "should not be called")))
                scratchPath
                "나무"
            result `shouldBe` Right [word 1 "나무"]
            readIORef calls `shouldReturn` 0
            cleanupScratch

        it "falls through to fetch on a miss, caches the result, and serves the next lookup from cache" $ do
            prepareScratch
            calls <- newIORef (0 :: Int)
            let fetch _ = do
                    modifyIORef' calls (+1)
                    pure (Right [word 5 "사과"])
            first  <- lookupCachedWith fetch scratchPath "사과"
            second <- lookupCachedWith fetch scratchPath "사과"
            first `shouldBe` Right [word 5 "사과"]
            second `shouldBe` Right [word 5 "사과"]
            readIORef calls `shouldReturn` 1  -- second call served from cache
            exists <- doesFileExist scratchPath
            exists `shouldBe` True
            cleanupScratch

        it "propagates fetch errors without caching them" $ do
            prepareScratch
            result <- lookupCachedWith
                (\_ -> pure (Left (KrdictApiError "no KRDICT results for 빈단어")))
                scratchPath
                "빈단어"
            result `shouldBe` Left (KrdictApiError "no KRDICT results for 빈단어")
            exists <- doesFileExist scratchPath
            exists `shouldBe` False
            cleanupScratch

        it "treats a corrupt cache file as empty and falls through" $ do
            prepareScratch
            writeFile scratchPath "not valid json {{{"
            calls <- newIORef (0 :: Int)
            result <- lookupCachedWith
                (\_ -> do modifyIORef' calls (+1); pure (Right [word 7 "오이"]))
                scratchPath
                "오이"
            result `shouldBe` Right [word 7 "오이"]
            readIORef calls `shouldReturn` 1
            cleanupScratch

  where
    scratchPath = "dist-newstyle/krdict-cache-test.json"

    prepareScratch = do
        createDirectoryIfMissing True "dist-newstyle"
        cleanupScratch

    seedCache entries = BL.writeFile scratchPath (encode entries)

    cleanupScratch = do
        r <- try (removeFile scratchPath) :: IO (Either SomeException ())
        case r of
            Right () -> pure ()
            Left _   -> pure ()

    word code w = KrdictWord
        { kwTargetCode    = code
        , kwWord          = w
        , kwPronunciation = ""
        , kwWordGrade     = ""
        , kwPos           = "명사"
        , kwLink          = ""
        , kwSenses        = [KrdictSense 1 (w <> " definition") []]
        }

    entry w ws = CacheEntry { ceHeadword = w, ceWords = ws }