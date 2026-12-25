{-# LANGUAGE OverloadedStrings #-}

-- | Specs for the speech/TTS core (listening): sanitizing Korean text for
-- espeak-ng, building the espeak and player commands, and temp-file naming.
module Output.Domain.SpeechSpec (spec) where

import System.FilePath (takeDirectory, takeExtension)
import Test.Hspec

import Output.Domain.Speech

spec :: Spec
spec = do
    describe "sanitizeSpeechText" $ do
        it "keeps Hangul and ASCII letters" $
            sanitizeSpeechText "안녕하세요 hello" `shouldBe` "안녕하세요 hello"

        it "strips control characters" $
            sanitizeSpeechText "물\x01과\x1B" `shouldBe` "물과"

        it "strips emoji and other non-Korean symbols" $
            sanitizeSpeechText "물🍎과" `shouldBe` "물과"

        it "collapses runs of stripped characters into nothing (no gaps)" $
            sanitizeSpeechText "물\x00\x01\x02과" `shouldBe` "물과"

        it "keeps digits and common punctuation" $
            sanitizeSpeechText "1,000원! 3.14?" `shouldBe` "1,000원! 3.14?"

    describe "espeakCommand" $ do
        it "invokes espeak-ng with the Korean voice and a WAV output file" $
            espeakCommand "/tmp/x.wav" "물"
                `shouldBe` ["espeak-ng", "-v", "ko", "-w", "/tmp/x.wav", "물"]

        it "sanitizes the text before embedding it" $
            espeakCommand "/tmp/x.wav" "물\x01과"
                `shouldBe` ["espeak-ng", "-v", "ko", "-w", "/tmp/x.wav", "물과"]

    describe "playerCommands" $ do
        it "offers aplay first, then paplay, then ffplay, then mpv" $
            playerCommands "/tmp/x.wav"
                `shouldBe` [ [ "aplay", "-q", "/tmp/x.wav" ]
                           , [ "paplay", "/tmp/x.wav" ]
                           , [ "ffplay", "-nodisp", "-autoexit", "-loglevel", "quiet", "/tmp/x.wav" ]
                           , [ "mpv", "--no-video", "/tmp/x.wav" ]
                           ]

    describe "speechTempPath" $ do
        it "is inside the system temp dir and ends in .wav" $
            do
                let p = speechTempPath
                takeExtension p `shouldBe` ".wav"
                takeDirectory p `shouldBe` "/tmp"
