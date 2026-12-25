{-# LANGUAGE OverloadedStrings #-}

-- | Speech/TTS core (listening): sanitizing Korean text for espeak-ng and
-- building the commands that synthesize and play a pronunciation. Pure —
-- the IO layer (TUI) forks these commands asynchronously.
module Output.Domain.Speech
    ( sanitizeSpeechText
    , espeakCommand
    , playerCommands
    , speechTempPath
    ) where

import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | Keep Hangul, ASCII letters/digits, spaces and common punctuation; strip
-- everything else (control characters, emoji, CJK, ...) so espeak-ng never
-- chokes on stray bytes.
sanitizeSpeechText :: Text -> Text
sanitizeSpeechText = T.filter keepChar

keepChar :: Char -> Bool
keepChar c =
    (c >= '\x1100' && c <= '\x11FF')        -- Hangul Jamo
        || (c >= '\x3130' && c <= '\x318F') -- Hangul Compatibility Jamo
        || (c >= '\xAC00' && c <= '\xD7A3') -- Hangul Syllables
        || (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || isSpace c
        || c `elem` (",.!?;:'\"()-—–%$&*+=/_#@" :: String)

-- | The espeak-ng command that synthesizes 'text' to the WAV at 'wavPath'.
espeakCommand :: FilePath -> Text -> [String]
espeakCommand wavPath text =
    [ "espeak-ng", "-v", "ko", "-w", wavPath, T.unpack (sanitizeSpeechText text) ]

-- | Player commands to try in order for the WAV at 'wavPath'.
playerCommands :: FilePath -> [[String]]
playerCommands wavPath =
    [ [ "aplay", "-q", wavPath ]
    , [ "paplay", wavPath ]
    , [ "ffplay", "-nodisp", "-autoexit", "-loglevel", "quiet", wavPath ]
    , [ "mpv", "--no-video", wavPath ]
    ]

-- | Temp WAV path used for synthesis (in the system temp dir).
speechTempPath :: FilePath
speechTempPath = "/tmp/output-speech.wav"