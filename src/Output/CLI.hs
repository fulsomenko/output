{-# LANGUAGE OverloadedStrings #-}

module Output.CLI
    ( runCLI
    ) where

import System.Environment (getArgs, lookupEnv)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text.Lazy as TL
import Data.Time (getCurrentTime, utcToLocalTime, utc)
import qualified Data.Map as Map
import qualified Data.Aeson (encode, eitherDecode)
import qualified Data.ByteString.Lazy as BL
import System.Directory (createDirectoryIfMissing, renameFile, doesFileExist)
import System.FilePath ((</>))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Encoding as TEnc
import System.IO (hFlush, stdout)

import Output.Domain.Types
import Output.Domain.Romanization (regenerateRomanization, replaceRomanizationValues, needsRomanization, ensureRomanization)
import Output.Domain.Exercise
import Output.Dict.Cache (lookupCached)
import Output.Dict.Krdict
    ( KrdictError(..)
    , KrdictSense(..)
    , KrdictTranslation(..)
    , KrdictWord(..)
    , englishTranslation
    , krdictLookup

    )
import Output.Repository.Json (runJsonRepository, loadLearnedWords, loadSettings)
import qualified Output.LLM.Backfill as Backfill
import Output.LLM.Provider (providerFromSettings)
import Output.Repository.LearnedWords (saveKrdictWord)
import Output.Repository.EnrichWords
    ( needsEnrichment
    , enrichFold
    , EnrichOutcome(..)
    , outcomeCard
    )
import Output.Repository.Class
import Output.API.Server (runApi, defaultApiEnv, defaultApiPort)
import Output.Domain.VocabImport
    ( parseImportRow, curateImportRows, spliceCardsIntoArray )

-- | Run the CLI application
runCLI :: IO ()
runCLI = do
    args <- getArgs
    case args of
        [] -> printUsage
        ["help"] -> printHelp
        ["version"] -> putStrLn "Output v0.1.0.0"
        ["view-progress"] -> viewProgress
        ["next-exercises"] -> nextExercises
        ["drill"] -> startDrill Nothing
        ["drill", levelStr] -> case parseLevel levelStr of
            Just level -> startDrill (Just level)
            Nothing -> putStrLn $ "Invalid level: " ++ levelStr ++ ". Use 1-6."
        ["lookup", wordStr] -> lookupWord wordStr
        ["enrich-words"] -> enrichWords
        ["import-vocab"] -> importVocab "results.tsv"
        ["import-vocab", tsvPath] -> importVocab tsvPath
        ["regenerate-romanizations"] -> regenerateRomanizationsCmd
        ["api"] -> runApi defaultApiEnv defaultApiPort
        ["api", portStr] -> case reads portStr :: [(Int, String)] of
            [(port, "")] | port > 0 && port < 65536 -> runApi defaultApiEnv port
            _ -> putStrLn $ "Invalid port: " ++ portStr
        _ -> putStrLn "Unknown command. Try 'output help'"

-- | Parse a TOPIK level from string
parseLevel :: String -> Maybe TOPIK_Level
parseLevel s = case reads s of
    (n, "") : _ -> case n of
        1 -> Just One
        2 -> Just Two
        3 -> Just Three
        4 -> Just Four
        5 -> Just Five
        6 -> Just Six
        _   -> Nothing
    _           -> Nothing

-- | Print usage
printUsage :: IO ()
printUsage = putStrLn "Output - Korean Learning App\nUsage: output [command]\nTry 'output help' for more information."

-- | Print help message
printHelp :: IO ()
printHelp = putStr $ unlines
    [ "Output - Korean Learning App"
    , ""
    , "Commands:"
    , "  tui               Launch interactive TUI mode"
    , "  view-progress     Show current learning progress"
    , "  next-exercises    Get today's due exercises"
    , "  drill             Start an interactive drill session"
    , "  drill <level>     Drill for specific TOPIK level (1-6)"
    , "  lookup <word>     Look up a word in the KRDICT dictionary"
    , "  enrich-words      Backfill hollow learned cards from KRDICT (cache-first)"
    , "  import-vocab [tsv]  Import a curated NIKL+TOPIK slice (results.tsv) into level 1"
    , "  api [port]        Start the HTTP API server (default port 8091)"
    , "  help              Show this help message"
    , "  version           Show version"
    , ""
    , "Run 'output tui' for the full interactive terminal UI experience."
    ]

-- | View current progress
viewProgress :: IO ()
viewProgress = do
    progress <- runJsonRepository getProgress
    putStrLn "\n=== Learning Progress ==="
    putStrLn $ "Current TOPIK Level: " ++ showLevel (upCurrentLevel progress)
    putStrLn $ "Daily Streak: " ++ show (upDailyStreak progress) ++ " days"
    putStrLn $ "Words Learned: " ++ show (upTotalWordsLearned progress)
    putStrLn $ "Words Reviewed: " ++ show (upTotalWordsReviewed progress)
    let states = upVocabularyStates progress
    let masteryStats = countByMastery (Map.elems states)
    putStrLn "\nMastery Breakdown:"
    putStrLn $ "  New: " ++ show (masteryNew masteryStats)
    putStrLn $ "  Learning: " ++ show (masteryLearning masteryStats)
    putStrLn $ "  Intermediate: " ++ show (masteryIntermediate masteryStats)
    putStrLn $ "  Mastered: " ++ show (masteryMastered masteryStats)
    putStrLn ""
  where
    showLevel One = "1"
    showLevel Two = "2"
    showLevel Three = "3"
    showLevel Four = "4"
    showLevel Five = "5"
    showLevel Six = "6"

-- | Mastery stats
data MasteryStats = MasteryStats
    { masteryNew :: Int
    , masteryLearning :: Int
    , masteryIntermediate :: Int
    , masteryMastered :: Int
    }

countByMastery :: [VocabularyState] -> MasteryStats
countByMastery states = MasteryStats
    { masteryNew = length $ filter ((== New) . vstMasteryLevel) states
    , masteryLearning = length $ filter ((== Learning) . vstMasteryLevel) states
    , masteryIntermediate = length $ filter ((== Intermediate) . vstMasteryLevel) states
    , masteryMastered = length $ filter ((== Mastered) . vstMasteryLevel) states
    }

-- | Get next exercises due for review
nextExercises :: IO ()
nextExercises = do
    now <- utcToLocalTime utc <$> getCurrentTime
    dueWords <- runJsonRepository $ getWordsForReview now
    if null dueWords
        then putStrLn "No exercises due! You're all caught up."
        else do
            putStrLn $ "\n" ++ show (length dueWords) ++ " words due for review:"
            mapM_ (\(VocabularyId vid) -> putStrLn $ "  - Word ID: " ++ show vid) dueWords

-- | Start an interactive drill session
startDrill :: Maybe TOPIK_Level -> IO ()
startDrill mLevel = do
    cards <- runJsonRepository $ case mLevel of
        Nothing -> getAllVocabCards
        Just level -> getVocabCardsForLevel level

    if null cards
        then putStrLn "No vocabulary cards found. Add some words first!"
        else do
            putStrLn "\n=== Korean Drill ==="
            putStrLn $ "Loaded " ++ show (length cards) ++ " vocabulary cards"
            putStrLn "Type your answer in Korean. Press Enter to submit."
            putStrLn "Type 'quit' to exit.\n"

            -- Generate exercise prompts from the first 10 cards
            let prompts = map (generateExercisePrompt Writing) (take 10 cards)

            runDrillLoop prompts 0 0

-- | Run the drill loop
runDrillLoop :: [ExercisePrompt] -> Int -> Int -> IO ()
runDrillLoop [] correct total = do
    putStrLn "\n=== Session Complete ==="
    putStrLn $ "Score: " ++ show correct ++ "/" ++ show total
    let pct = if total > 0 then (fromIntegral correct / fromIntegral total * 100 :: Double) else 0
    putStrLn $ "Accuracy: " ++ show (round pct :: Int) ++ "%"

runDrillLoop (prompt:rest) correct total = do
    putStrLn $ "Translate to Korean: " ++ T.unpack (epQuestion prompt)
    putStr "> "
    hFlush stdout
    answer <- TIO.getLine

    if T.strip answer == "quit"
        then runDrillLoop [] correct total  -- End session
        else do
            let isCorrect = checkAnswer prompt answer
            if isCorrect
                then putStrLn "✓ Correct!\n"
                else do
                    putStrLn $ "✗ Incorrect. Answer: " ++ T.unpack (epExpectedAnswer prompt)
                    putStrLn ""
            runDrillLoop rest (if isCorrect then correct + 1 else correct) (total + 1)

-- ---------------------------------------------------------------------------
-- KRDICT dictionary lookup
-- ---------------------------------------------------------------------------

-- | Look a word up in the KRDICT dictionary, print it, and merge the result
-- into the learned-words store. The API key is read from KRDICT_API_KEY.
lookupWord :: String -> IO ()
lookupWord wordStr = do
    mKey <- lookupEnv "KRDICT_API_KEY"
    case mKey of
        Nothing -> do
            TIO.putStrLn "KRDICT_API_KEY is not set."
            TIO.putStrLn "Copy .envrc.local.example to .envrc.local, set KRDICT_API_KEY to your key, then run:"
            TIO.putStrLn "    direnv allow"
        Just key -> do
            let word = T.pack wordStr
            let apiKey = T.pack key
            TIO.putStrLn $ "Looking up '" <> word <> "' in KRDICT ..."
            result <- lookupCached apiKey word
            case result of
                Left err -> TIO.putStrLn $ "Lookup failed: " <> krdictErrorText err
                Right ws -> do
                    mapM_ displayWord ws
                    level <- readCurrentLevel
                    results <- mapM (saveKrdictWord level) ws
                    let added = length (filter isJust results)
                    if added == 0
                        then TIO.putStrLn "\nAlready in your learned words; nothing new to add."
                        else TIO.putStrLn $ "\nAdded " <> T.pack (show added)
                            <> " word(s) to your learned words at TOPIK level "
                            <> T.pack (show (fromEnum level + 1)) <> "."

-- | Backfill hollow learned-word cards. Reads data/user-data/learned-words.json,
-- first enriches cards missing a gloss or a Korean definition from KRDICT
-- (cache-first), then backfills example sentences for cards still lacking them
-- via the local LLM. Rewrites atomically (temp file + rename) and prints
-- enriched/skipped/failed and backfilled/skipped/failed counts. Failures are
-- reported, never fatal.
enrichWords :: IO ()
enrichWords = do
    mKey <- lookupEnv "KRDICT_API_KEY"
    settings <- loadSettings
    loaded <- loadLearnedWords
    -- Legacy saves predate romanization stamping; fill the gaps from the
    -- headword deterministically before the KRDICT/LLM enrichment passes.
    let romBlank = length (filter needsRomanization loaded)
        cards    = map ensureRomanization loaded
    if null loaded
        then TIO.putStrLn "No learned words to enrich."
        else do
            if romBlank > 0
                then TIO.putStrLn $ "Stamped romanization for " <> T.pack (show romBlank)
                    <> " card(s)."
                else pure ()
            let hollowCount = length (filter needsEnrichment cards)
            TIO.putStrLn $ "Checking " <> T.pack (show hollowCount)
                <> " hollow card(s) against KRDICT ..."
            enrichOutcomes <- enrichFold (mkKrdictFetch mKey) cards
            let afterKrdict = map outcomeCard enrichOutcomes
            let exampleHollow = length (filter Backfill.needsExamples afterKrdict)
            TIO.putStrLn $ "Backfilling example sentences for " <> T.pack (show exampleHollow)
                <> " card(s) via LLM ..."
            backfillOutcomes <- Backfill.backfillWith (providerFromSettings settings) afterKrdict
            writeLearnedWordsAtomic (map Backfill.outcomeCard backfillOutcomes)
            let enriched   = length [ () | Enriched _ <- enrichOutcomes ]
                skipped    = length [ () | SkippedEnrichment _ <- enrichOutcomes ]
                failed     = length [ () | EnrichmentFailed _ _ <- enrichOutcomes ]
                backfilled = length [ () | Backfill.Backfilled _ <- backfillOutcomes ]
                bSkipped   = length [ () | Backfill.SkippedBackfill _ <- backfillOutcomes ]
                bFailed    = length [ () | Backfill.BackfillFailed _ _ <- backfillOutcomes ]
            mapM_ reportEnrichFailure [ o | o@(EnrichmentFailed _ _) <- enrichOutcomes ]
            mapM_ reportBackfillFailure [ o | o@(Backfill.BackfillFailed _ _) <- backfillOutcomes ]
            TIO.putStrLn $ "Enriched " <> T.pack (show enriched)
                <> ", skipped " <> T.pack (show skipped)
                <> ", failed " <> T.pack (show failed) <> "."
            TIO.putStrLn $ "Backfilled " <> T.pack (show backfilled)
                <> ", skipped " <> T.pack (show bSkipped)
                <> ", failed " <> T.pack (show bFailed) <> "."
  where
    reportEnrichFailure (EnrichmentFailed msg c) =
        TIO.putStrLn $ "  failed: " <> korean c <> " — " <> msg
    reportEnrichFailure _ = pure ()
    reportBackfillFailure (Backfill.BackfillFailed msg c) =
        TIO.putStrLn $ "  failed: " <> korean c <> " — " <> msg
    reportBackfillFailure _ = pure ()

-- | Cache-first KRDICT fetch for the enrich fold: 'Left' on a transport or
-- config error, 'Right Nothing' when the dictionary has no entry, 'Right
-- (Just w)' with the best matching word entry (exact headword preferred).
mkKrdictFetch :: Maybe String -> Text -> IO (Either Text (Maybe KrdictWord))
mkKrdictFetch Nothing _ = pure (Left "KRDICT_API_KEY is not set")
mkKrdictFetch (Just key) word = do
    result <- lookupCached (T.pack key) word
    pure $ case result of
        Left err -> Left (krdictErrorText err)
        Right ws -> Right (pickBest word ws)
  where
    pickBest w ws = case filter ((== w) . kwWord) ws of
        (x:_) -> Just x
        []    -> listToMaybe ws

-- | Atomic rewrite: write a temp file, then rename into place.
writeLearnedWordsAtomic :: [VocabularyCard] -> IO ()
writeLearnedWordsAtomic cards = do
    createDirectoryIfMissing True "data/user-data"
    let path = "data/user-data/learned-words.json"
        tmp  = path <> ".tmp"
    BL.writeFile tmp (Data.Aeson.encode cards)
    renameFile tmp path

-- | Render one KRDICT word entry: headword, part of speech, level, then each sense.
displayWord :: KrdictWord -> IO ()
displayWord w = do
    TIO.putStrLn $ "\n--- " <> kwWord w <> " ---"
    TIO.putStrLn $ "Part of speech: " <> kwPos w
    if T.null (kwPronunciation w)
        then return ()
        else TIO.putStrLn $ "Pronunciation : " <> kwPronunciation w
    if T.null (kwWordGrade w)
        then return ()
        else TIO.putStrLn $ "KRDICT level  : " <> kwWordGrade w
    mapM_ displaySense (kwSenses w)

-- | Render one sense: its definition, plus the English translation if present.
displaySense :: KrdictSense -> IO ()
displaySense s = do
    TIO.putStrLn $ "  [" <> T.pack (show (ksOrder s)) <> "] " <> ksDefinition s
    case englishTranslation s of
        Just t  -> TIO.putStrLn $ "           English: " <> ktWord t <> "  (" <> ktDfn t <> ")"
        Nothing -> TIO.putStrLn "           English: (no translation provided)"

-- | Current TOPIK level from the stored user progress.
readCurrentLevel :: IO TOPIK_Level
readCurrentLevel = do
    progress <- runJsonRepository getProgress
    pure (upCurrentLevel progress)

-- | Human-facing message for a KRDICT error.
krdictErrorText :: KrdictError -> Text
krdictErrorText (KrdictHttpError t)   = t
krdictErrorText (KrdictApiError t)    = t
krdictErrorText (KrdictParseError t)  = t
krdictErrorText (KrdictConfigError t) = t

-- | Regenerate the romanization of every seed vocabulary card using correct
-- Revised Romanization. Rewrites data/topik-vocab/level*.json in place,
-- replacing ONLY each card's "romanization" value and preserving the curated
-- pretty-printed format and every other byte (the seed data predates correct
-- RR and is ~45% wrong). Reports how many cards changed.
regenerateRomanizationsCmd :: IO ()
regenerateRomanizationsCmd = do
    results <- mapM processLevel [One .. Six]
    let totalCards   = sum (map fst results)
        totalChanged = sum (map snd results)
    TIO.putStrLn $ "Regenerated romanization for " <> T.pack (show totalCards)
        <> " seed card(s): " <> T.pack (show totalChanged) <> " changed, "
        <> T.pack (show (totalCards - totalChanged)) <> " already correct."
  where
    processLevel level = do
        let filePath = "data/topik-vocab" </> ("level" <> show (fromEnum level + 1) <> ".json")
        exists <- doesFileExist filePath
        if not exists
            then pure (0, 0)
            else do
                raw <- TIO.readFile filePath
                case Data.Aeson.eitherDecode (BL.fromStrict (TEnc.encodeUtf8 raw)) :: Either String [VocabularyCard] of
                    Left err -> do
                        TIO.putStrLn $ "  WARNING: could not decode " <> T.pack filePath
                            <> ": " <> T.pack err
                        pure (0, 0)
                    Right cards -> do
                        let (outText, changed) = replaceRomanizationValues
                                (map (romanization . regenerateRomanization) cards) raw
                        TIO.writeFile filePath outText
                        pure (length cards, changed)

-- | Import a curated slice of the combined NIKL+TOPIK wordlist (results.tsv)
-- into the beginner (level one) vocabulary file. Cards are Korean-only by
-- design: the source carries no English gloss, so each card ships "hollow" and
-- is enriched later via KRDICT on acquire (or 'enrich-words'). The existing
-- curated level-1 file is preserved verbatim — imported cards are spliced in
-- as pretty JSON rather than re-serialising the seed. Re-running is idempotent:
-- words already present in the deck are skipped, so a second import is a no-op.
importVocab :: FilePath -> IO ()
importVocab tsvPath = do
    contents <- TIO.readFile tsvPath
    let rows    = mapMaybe parseImportRow (T.splitOn "\n" contents)
        curated = curateImportRows rows
    allCards <- runJsonRepository getAllVocabCards
    let knownWords = Set.fromList (map korean allCards)
        freshCards = [ c | (c, _) <- curated, not (Set.member (korean c) knownWords) ]
    let levelPath = "data/topik-vocab" </> "level1.json"
    existingText <- do
        exists <- doesFileExist levelPath
        if exists
            then TIO.readFile levelPath
            else pure "[]"
    let spliced = spliceCardsIntoArray (TL.fromStrict existingText) freshCards
    createDirectoryIfMissing True "data/topik-vocab"
    TIO.writeFile levelPath (TL.toStrict spliced)
    let skipped = length curated - length freshCards
    TIO.putStrLn $ "Imported " <> T.pack (show (length freshCards))
        <> " card(s) into " <> T.pack levelPath
    if skipped > 0
        then TIO.putStrLn $ "Skipped " <> T.pack (show skipped)
            <> " row(s) (already in the deck or not beginner-level)."
        else pure ()
