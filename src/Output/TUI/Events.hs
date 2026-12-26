{-# LANGUAGE OverloadedStrings #-}

module Output.TUI.Events
    ( handleEvent
    ) where

import Control.Monad (when, void)
import Control.Monad.IO.Class (liftIO)
import Control.Concurrent (forkIO)
import Control.Exception (try, SomeException)
import System.Process (callProcess)
import System.Directory (removeFile, doesFileExist)
import Data.List (maximumBy)
import Data.Ord (comparing)
import Data.Char (digitToInt, isDigit, toLower)
import System.Environment (lookupEnv)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Brick
import Brick.BChan (BChan, writeBChan)
import qualified Graphics.Vty as V
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime, utcToLocalTime, utc, localDay, diffUTCTime)
import Data.Time.Format (formatTime, defaultTimeLocale)
import Text.Read (readMaybe)
import qualified Data.Map as Map

import Output.TUI.Types
import Output.TUI.Menu
    ( MenuAction (..)
    , MenuCursor (..)
    , cursorUp
    , cursorDown
    , cursorSelect
    , cursorBack
    , MenuSelection (..)
    )
import Output.Domain.Exercise (ExercisePrompt(..), checkAnswer, generateExercisePrompt)
import Output.Domain.DefinitionRecall (definitionRecallPrompts)
import Output.Domain.Types
    ( ExerciseType(..)
    , TypingProgress(..)
    , VocabularyId
    , VocabularyCard(..)
    , VocabularyState(..)
    , WordDefinition(..)
    , MasteryLevel(..)
    , newVocabularyState
    , TOPIK_Level(..)
    )
import Output.Domain.Jamo (qwertyToJamo, decomposeKorean)
import Output.Dict.Cache (lookupCached)
import Output.Dict.Krdict
    ( KrdictError(..)
    , KrdictWord(..)
    , isNoResultsError
    )
import Output.Dict.Suggest (loadLocalWords, suggestions)
import Output.Domain.TypingLevel (TypingLevel(..), mainLevels, getSubLevels, hasSubLevels)
import Output.Domain.TypingWord (TypingWord(..))
import Output.Domain.TypingExercise (TypingExerciseType(..), TypingPrompt(..), createSessionPrompts, validateTyping, CharStatus(..))
import Output.Domain.Activity (ActivityEntry(..), Performance(..), Percentage(..))
import Output.Domain.Ranks (milestoneFor, rankFor, rankNameFor)
import Output.Domain.Settings (AppSettings(..), Language(..))
import Output.LLM.Engine (Engine (..), fetchModels, loadEngines, applyEngineSelection, detectLoadedEngine, probeEngine)
import Output.Repository.Json
    ( runJsonRepository, saveSettings
    , appendSessionNote, saveWordDefinition
    , loadStoryLibrary, saveStoryLibrary
    , loadStoryReadings, saveStoryReadings
    , saveDailySession
    )
import Output.Domain.Reading (StoryId (..), ReadingRecord (..), recordReading)
import Output.Domain.StorySession
    ( PersistedStory (..), finishReading, saveStory, unStoryLibrary )
import Output.Domain.GradedStory (readingActivityEntry)
import Output.Repository.LearnedWords (saveLearnedWord, saveKrdictWordWithExample, newExtractedWords)
import Output.Domain.DailySession
    ( SessionProgress (..), SessionGoal (..), newSessionProgress
    , recordReview, goalReached, completionSummary, validateSessionGoal )
import Output.Domain.StoryHighlight (segmentStory, storySentenceFor, unknownWords)
import Output.Domain.Speech (espeakCommand, playerCommands, speechTempPath)
import Output.Repository.Class (markLevelCompleted, saveVocabState, logActivity, getAllActivities)
import Output.Algorithm.SRS (Quality(..), SRSAlgorithm(..), ratingToQuality)
import Output.Algorithm.SpacedRepetition (applySRSResult)
import Output.Algorithm.Registry (algorithmFromScheduler)
import Output.Algorithm.SessionPlan
    ( SessionConfig(..)
    , planSession
    , planToPrompts
    , aboutToForget
    , defaultNewCardCap
    )
import Output.LLM.Client (OllamaMessage (..))
import Output.LLM.Provider (ChatProvider (..), providerFromSettings, withModel)
import Output.LLM.Grader (gradeWith, GraderError(..), Verdict(..), verdictKindText)
import Output.LLM.Agent (AgentTask(..), agentSystemPrompt, generateStoryPrompt, parseAssessmentLevel)
import Output.LLM.Persona (Persona(..))
import Output.LLM.Extractor (ExtractedWord(..), extractVocabFromConversation, isSpokenOccasion)
import Output.LLM.Summarizer (summarizeSession)
import Output.Domain.StudentProfile (StudentProfile(..), SessionNote(..))
import qualified Data.Set as Set

-- | Main event handler. The BChan is threaded through so LLM handlers
-- can fork async calls and deliver results back to the app.
-- Async background events (LLMSummary, LLMExtraction) are handled here
-- unconditionally — they may arrive after the user has left the chat screen.
handleEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleEvent _ (AppEvent (LLMSummary summary))      = handleSummaryEvent summary
handleEvent _ (AppEvent (LLMExtraction extracted)) = handleExtractionEvent extracted
handleEvent _ (AppEvent (SpeakDone mErr)) = modify $ \st -> st
    { asMessage = case mErr of
        Nothing -> Just "Spoken."
        Just e  -> Just e
    }
handleEvent _ (AppEvent (GradedDone mResult)) = handleGradedEvent mResult
handleEvent chan ev = do
    s <- get
    case asScreen s of
        MainMenuScreen          -> handleMenuEvent chan ev
        DrillScreen             -> handleDrillEvent chan ev
        TypingPracticeScreen    -> handleTypingEvent ev
        TypingLevelSelectScreen -> handleLevelSelectEvent ev
        ProgressScreen          -> handleProgressEvent ev
        StatsScreen             -> handleStatsEvent ev
        DayDetailScreen         -> handleDayDetailEvent ev
        HelpScreen              -> handleHelpEvent ev
        QuitConfirmScreen       -> handleQuitEvent ev
        LLMChatScreen           -> handleLLMChatEvent chan ev
        SettingsScreen          -> handleSettingsEvent chan ev
        PersonaScreen           -> handlePersonaEvent ev
        LookupScreen            -> handleLookupEvent chan ev
        VocabularyScreen        -> handleVocabularyEvent chan ev
        VocabWordScreen         -> handleWordDefEvent chan ev
        StoryScreen             -> handleStoryEvent chan ev
        OnboardingScreen        -> handleOnboardingEvent ev
        EnginePickerScreen      -> handleEnginePickerEvent chan ev

-- | Append an incoming session note to the student profile (disk + in-memory).
-- The note log is append-only so no past observations are ever lost.
handleSummaryEvent :: Text -> EventM Name AppState ()
handleSummaryEvent noteContent = do
    now <- liftIO getCurrentTime
    let localNow = utcToLocalTime utc now
        note     = SessionNote { snDate = localNow, snContent = noteContent }
    liftIO $ appendSessionNote note
    modify $ \st -> st
        { asStudentProfile = Just $ case asStudentProfile st of
            Nothing ->
                StudentProfile { spNotes = [note], spLastUpdated = localNow }
            Just p  ->
                p { spNotes = spNotes p ++ [note], spLastUpdated = localNow }
        }

-- | Handle vocabulary words extracted from a lesson (screen-independent).
handleExtractionEvent :: [ExtractedWord] -> EventM Name AppState ()
handleExtractionEvent extracted = do
    s <- get
    let level = maybe One intToLevel (settingsKoreanLevel (asSettings s))
        -- Filter against the existing pool first: words already learned are
        -- skipped, so no redundant KRDICT enrichment or state writes happen
        -- and nothing new means no network/save work at all.
        newWords = newExtractedWords (asVocabCards s) extracted
    mKey <- liftIO $ lookupEnv "KRDICT_API_KEY"
    newCards <- liftIO $ mapM (saveExtractedWord level mKey) newWords
    now <- liftIO getCurrentTime
    let localNow = utcToLocalTime utc now
        saved    = [c | Just c <- newCards]
    when (not $ null saved) $ do
        let newVocabCards  = asVocabCards s ++ saved
            initialStates  = map (\c -> (vocabId c, newVocabularyState (vocabId c) localNow)) saved
            newVocabStates = foldr (\(vid, vs) m -> Map.insert vid vs m)
                                   (asVocabStates s) initialStates
        modify $ \st -> st
            { asVocabCards  = newVocabCards
            , asVocabStates = newVocabStates
            }

-- | Handle menu events. The menu is grouped into sections; the cursor is at
-- the section list or inside a section. Enter drills in or chooses; Esc backs
-- out, quitting only from the section list.
handleMenuEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleMenuEvent _    (VtyEvent (V.EvKey V.KUp [])) =
    modify $ \s -> s { asMenuCursor = cursorUp (asMenuCursor s) }
handleMenuEvent _    (VtyEvent (V.EvKey (V.KChar 'k') [])) =
    modify $ \s -> s { asMenuCursor = cursorUp (asMenuCursor s) }
handleMenuEvent _    (VtyEvent (V.EvKey V.KDown [])) =
    modify $ \s -> s { asMenuCursor = cursorDown (asMenuCursor s) }
handleMenuEvent _    (VtyEvent (V.EvKey (V.KChar 'j') [])) =
    modify $ \s -> s { asMenuCursor = cursorDown (asMenuCursor s) }
handleMenuEvent _    (VtyEvent (V.EvKey (V.KChar 'r') [])) = startReviewAboutToForget
handleMenuEvent _    (VtyEvent (V.EvKey (V.KChar '?') [])) =
    modify $ \s -> s { asScreen = HelpScreen }
handleMenuEvent chan (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    case cursorSelect (asMenuCursor s) of
        Just (OpenSection n)    -> modify $ \st -> st { asMenuCursor = CursorItem n 0 }
        Just (ChooseAction act) -> runMenuAction chan act
        Nothing                 -> pure ()
handleMenuEvent _    (VtyEvent (V.EvKey V.KEsc [])) = menuBackOrQuit
handleMenuEvent _    (VtyEvent (V.EvKey (V.KChar 'q') [])) = menuBackOrQuit
handleMenuEvent _    _ = pure ()

-- | Esc / q: leave the current section, or quit when already at the section list.
menuBackOrQuit :: EventM Name AppState ()
menuBackOrQuit = do
    s <- get
    case cursorBack (asMenuCursor s) of
        Just c  -> modify $ \st -> st { asMenuCursor = c }
        Nothing -> modify $ \st -> st { asScreen = QuitConfirmScreen }

-- | Run the action a menu destination represents.
runMenuAction :: BChan AppEvent -> MenuAction -> EventM Name AppState ()
runMenuAction chan act = case act of
    ActAssessLevel      -> startLLMLesson chan AssessLevel
    ActConversation     -> startLLMLesson chan HaveConversation
    ActVocabularyLesson -> startLLMLesson chan GenerateVocabulary
    ActSentences        -> startLLMLesson chan GenerateSentences
    ActGrammar          -> startLLMLesson chan TeachGrammar
    ActStory            -> startStoryScreen chan
    ActTodaySession     -> startTodaySession
    ActDueCards         -> startDueCardReview
    ActTypingPractice   -> startTypingPractice
    ActTypingDrill      -> startDrill TypingMode
    ActReadingDrill     -> startDrill ReadingMode
    ActWritingDrill     -> startDrill WritingMode
    ActDefinitionRecall -> startDrill DefinitionRecallMode
    ActLookup           -> startLookup
    ActMyVocabulary     -> modify $ \st -> st { asScreen = VocabularyScreen }
    ActProgress         -> modify $ \st -> st { asScreen = ProgressScreen }
    ActActivityStats    -> do
        freshActivities <- liftIO $ runJsonRepository getAllActivities
        modify $ \st -> st { asScreen = StatsScreen, asActivities = freshActivities, asStatsSelectedDay = 0 }
    ActSettings         -> modify $ \st -> st { asScreen = SettingsScreen }
    ActHelp             -> modify $ \st -> st { asScreen = HelpScreen }
    ActQuit             -> modify $ \st -> st { asScreen = QuitConfirmScreen }

-- | Handle the first-run onboarding screen: Enter starts the first session,
-- Esc skips to the main menu.
handleOnboardingEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleOnboardingEvent (VtyEvent (V.EvKey V.KEnter [])) = startTodaySession
handleOnboardingEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleOnboardingEvent _ = pure ()

-- | Open the engine/model picker with the registry loaded from disk.
openEnginePicker :: BChan AppEvent -> EventM Name AppState ()
openEnginePicker chan = do
    engines <- liftIO loadEngines
    modify $ \st -> st
        { asScreen  = EnginePickerScreen
        , asPicker  = Just (initialPickerState engines)
        }
    -- Probe the registry in the background to find the engine that is
    -- currently loaded (holding VRAM); the result marks it in the picker so
    -- the user can target the warm engine instead of cold-loading another.
    liftIO $ void $ forkIO $ do
        result <- detectLoadedEngine probeEngine engines
        writeBChan chan (LoadedDetectionDone result)

-- | Handle the engine/model picker: j/k move the highlight in the current
-- phase, Enter selects an engine (fetching its models) or a model (setting the
-- LLM target), Esc returns to settings. Model-list results arrive back through
-- the ModelFetchDone channel event.
handleEnginePickerEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleEnginePickerEvent _ (AppEvent (ModelFetchDone result)) =
    modify $ \st -> st { asPicker = applyModelFetch result <$> asPicker st }
handleEnginePickerEvent _ (VtyEvent (V.EvKey V.KDown [])) = movePickerHighlight 1
handleEnginePickerEvent _ (VtyEvent (V.EvKey (V.KChar 'j') [])) = movePickerHighlight 1
handleEnginePickerEvent _ (VtyEvent (V.EvKey V.KUp [])) = movePickerHighlight (-1)
handleEnginePickerEvent _ (VtyEvent (V.EvKey (V.KChar 'k') [])) = movePickerHighlight (-1)
handleEnginePickerEvent chan (VtyEvent (V.EvKey V.KEnter [])) = pickerEnter chan
handleEnginePickerEvent _ (VtyEvent (V.EvKey (V.KChar 'c') [])) = useLoadedEngine
handleEnginePickerEvent _ (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \st -> st { asScreen = SettingsScreen, asPicker = Nothing }
handleEnginePickerEvent _ _ = pure ()

-- | Target the currently-loaded engine+model (detected on open). This never
-- restarts or unloads the warm engine — it just points the app's LLM target at
-- whatever is already in VRAM, mirroring the engine-switch "don't throw away a
-- warm model" guard. No-op with a message when nothing is loaded.
useLoadedEngine :: EventM Name AppState ()
useLoadedEngine = do
    s <- get
    case asPicker s >>= pkLoaded of
        Nothing ->
            modify $ \st -> st { asMessage = Just "No engine is currently loaded" }
        Just (engine, model) -> do
            let new = applyEngineSelection (asSettings s) engine model
            modify $ \st -> st
                { asSettings = new
                , asScreen   = SettingsScreen
                , asPicker   = Nothing
                , asMessage  = Just ("LLM target (loaded): " <> engineName engine <> " / " <> model)
                }
            liftIO $ saveSettings new

-- | Move the highlight in whichever phase is active (engines or models).
movePickerHighlight :: Int -> EventM Name AppState ()
movePickerHighlight delta = modify $ \st -> st
    { asPicker = fmap moveIt (asPicker st) }
  where
    moveIt pk = case pkPhase pk of
        PickerEngines -> moveEngineCursor delta pk
        PickerModels  -> moveModelCursor delta pk
        _             -> pk

-- | Enter: in the engine phase, start fetching the highlighted engine's models;
-- in the model phase, set the LLM target to the highlighted model.
pickerEnter :: BChan AppEvent -> EventM Name AppState ()
pickerEnter chan = do
    s <- get
    case asPicker s of
        Nothing                       -> pure ()
        Just pk | pkPhase pk == PickerEngines -> startModelFetch chan pk
                | pkPhase pk == PickerModels  -> selectModel pk
                | otherwise                   -> pure ()

-- | Select the highlighted engine and fetch its models in the background.
startModelFetch :: BChan AppEvent -> PickerState -> EventM Name AppState ()
startModelFetch chan pk =
    case beginFetchModels pk of
        pk' | Just e <- pkSelectedEngine pk' -> do
            modify $ \st -> st { asPicker = Just pk' }
            liftIO $ void $ forkIO $ do
                result <- fetchModels e
                writeBChan chan (ModelFetchDone result)
        _ -> pure ()

-- | Set the LLM target to the highlighted engine+model and return to settings.
selectModel :: PickerState -> EventM Name AppState ()
selectModel pk = case pickModel pk of
    Nothing -> pure ()
    Just (engine, model) -> do
        s <- get
        let new = applyEngineSelection (asSettings s) engine model
        modify $ \st -> st
            { asSettings = new
            , asScreen   = SettingsScreen
            , asPicker   = Nothing
            , asMessage  = Just ("LLM target: " <> engineName engine <> " / " <> model)
            }
        liftIO $ saveSettings new

-- | Count mastered (Mastered-level) words — the vocabulary count that drives
-- ranks (see "Output.Domain.Ranks").
masteredCountOf :: [VocabularyState] -> Int
masteredCountOf states =
    length (filter ((== Mastered) . vstMasteryLevel) states)

-- | Install a drill and switch to the drill screen, recording the mastered
-- word count at session start (used by the rank milestone in endDrill).
beginDrillSession :: DrillState -> EventM Name AppState ()
beginDrillSession drill = modify $ \st -> st
    { asScreen = DrillScreen
    , asDrill  = Just drill
    , asMessage = Nothing
    , asMasteredAtSessionStart = masteredCountOf (Map.elems (asVocabStates st))
    }

-- | Start a drill session
-- Prioritizes due cards (from SRS), then new cards, max 10 total
startDrill :: DrillMode -> EventM Name AppState ()
startDrill mode = do
    s <- get
    let cards = asVocabCards s
    if null cards
        then modify $ \st -> st { asMessage = Just "No vocabulary loaded!" }
        else do
            let exType = case mode of
                    WritingMode         -> Writing
                    ReadingMode         -> Reading
                    TypingMode          -> Typing
                    DefinitionRecallMode -> DefinitionRecall

            -- Select cards: prioritize due cards, then new cards
            let dueCardIds = asDueCards s
                vocabStates = asVocabStates s
                cardMap = Map.fromList [(vocabId c, c) | c <- cards]

                -- Get due cards (cards that have been reviewed before and are due)
                dueCards = [c | vid <- dueCardIds
                             , Just c <- [Map.lookup vid cardMap]]

                -- Get new cards (never reviewed)
                newCards = [c | c <- cards
                             , not (Map.member (vocabId c) vocabStates)]

                -- Take up to 10: due first, then new
                selectedCards = take 10 (dueCards ++ newCards)

            if null selectedCards
                then modify $ \st -> st { asMessage = Just "No cards due for review!" }
                else do
                    utcNow <- liftIO getCurrentTime
                    let prompts = case mode of
                            DefinitionRecallMode -> definitionRecallPrompts selectedCards
                            _                    -> map (generateExercisePrompt exType) selectedCards
                    if null prompts
                        then modify $ \st -> st { asMessage = Just "No selected cards have Korean definitions!" }
                        else do
                            let drill = (initialDrillState mode prompts) { dsCardStartTime = Just utcNow }
                            beginDrillSession drill

-- | Start a review session for all cards currently due in the SRS queue
startDueCardReview :: EventM Name AppState ()
startDueCardReview = do
    s <- get
    let dueIds  = asDueCards s
        cardMap = Map.fromList [(vocabId c, c) | c <- asVocabCards s]
        dueCards = [c | vid <- dueIds, Just c <- [Map.lookup vid cardMap]]
    if null dueCards
        then modify $ \st -> st { asMessage = Just "No cards due — great work! Check back later." }
        else do
            utcNow <- liftIO getCurrentTime
            let prompts = map (generateExercisePrompt Reading) dueCards
                drill   = (initialDrillState ReadingMode prompts) { dsCardStartTime = Just utcNow }
            beginDrillSession drill

-- | Start the daily session over the SessionPlan: due cards first, then new
-- cards (capped). All selection happens in 'planSession'; this only
-- concretizes the plan into prompts and hands them to the drill, which logs
-- each exercise via updateCardSRS. The drill mode follows the plan's
-- round-robin exercise types (see 'advanceDrill').
startTodaySession :: EventM Name AppState ()
startTodaySession = do
    s <- get
    let cards = asVocabCards s
    if null cards
        then modify $ \st -> st { asMessage = Just "No vocabulary loaded!" }
        else do
            utcNow <- liftIO getCurrentTime
            let now = utcToLocalTime utc utcNow
                states = Map.elems (asVocabStates s)
                cardMap = Map.fromList [(vocabId c, c) | c <- cards]
                newCandidates = [ vocabId c | c <- cards
                                          , not (Map.member (vocabId c) (asVocabStates s)) ]
                goal = settingsSessionGoal (asSettings s)
                config = SessionConfig
                    { scToday      = now
                    , scSessionCap = sgReviewTarget goal
                    , scNewCardCap = defaultNewCardCap
                    }
                plan    = planSession config states newCandidates
                prompts = planToPrompts plan cardMap
            case prompts of
                [] -> modify $ \st -> st { asMessage = Just "No cards due for review!" }
                (p:_) -> do
                    -- Resume today's goal if one is in progress; otherwise
                    -- start a fresh daily goal and persist it.
                    progress <- liftIO $ case asDailySession s of
                        Just saved
                            | not (goalReached saved)
                            , Just started <- spStartedAt saved
                            , localDay started == localDay now -> pure saved
                        _ -> pure (newSessionProgress goal now)
                    liftIO $ saveDailySession progress
                    let drill = (initialDrillState (exerciseTypeToDrillMode (epExerciseType p)) prompts)
                                    { dsCardStartTime = Just utcNow }
                    beginDrillSession drill
                    modify $ \st -> st { asDailySession = Just progress }

-- | Handle drill events
handleDrillEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleDrillEvent _ (VtyEvent (V.EvKey V.KEsc [])) = endDrill
handleDrillEvent chan ev = do
    s <- get
    case asDrill s of
        Nothing -> endDrill
        Just drill -> handleDrillMode chan (dsMode drill) ev

-- | Handle events based on drill mode
handleDrillMode :: BChan AppEvent -> DrillMode -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleDrillMode _ ReadingMode ev = handleReadingDrill ev
handleDrillMode chan _ ev = handleWritingDrill chan ev

-- | Handle writing/typing drill events
handleWritingDrill :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleWritingDrill chan (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> case dsShowResult drill of
            Just _ -> advanceDrill  -- Move to next exercise
            Nothing -> submitAnswer  -- Check answer
handleWritingDrill chan (VtyEvent (V.EvKey V.KBS [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> when (dsShowResult drill == Nothing) $
            modify $ \st -> st { asDrill = Just $ drill { dsUserInput = T.dropEnd 1 (dsUserInput drill) } }
-- 'g' on a submitted answer grades it via the LLM; while typing it is a normal character.
handleWritingDrill chan (VtyEvent (V.EvKey (V.KChar 'g') [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill
            | dsShowResult drill /= Nothing -> gradeAnswerAsync chan drill
            | otherwise -> modify $ \st -> st
                { asDrill = Just $ drill { dsUserInput = dsUserInput drill <> "g" } }
handleWritingDrill chan (VtyEvent (V.EvKey (V.KChar c) [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> when (dsShowResult drill == Nothing) $
            modify $ \st -> st { asDrill = Just $ drill { dsUserInput = dsUserInput drill <> T.singleton c } }
handleWritingDrill _ _ = pure ()

-- | Build the provider for grading: use settingsGradingModel when set,
-- otherwise fall back to the general model.
gradingProvider :: AppSettings -> ChatProvider
gradingProvider s =
    withModel (providerFromSettings s) (fromMaybe (settingsOllamaModel s) (settingsGradingModel s))

-- | Grade the current answer asynchronously: fork a thread that calls Ollama
-- and delivers the verdict as a GradedDone event. The drill never blocks.
gradeAnswerAsync :: BChan AppEvent -> DrillState -> EventM Name AppState ()
gradeAnswerAsync chan drill = do
    s <- get
    let cfg = gradingProvider (asSettings s)
        idx = dsCurrentIndex drill
    modify $ \st -> st { asMessage = Just "Grading..." }
    if idx < length (dsExercises drill)
        then do
            let prompt   = dsExercises drill !! idx
                question = epQuestion prompt
                expected = epExpectedAnswer prompt
                actual   = dsUserInput drill
            liftIO $ void $ forkIO $ do
                r <- gradeWith cfg question expected actual
                writeBChan chan $ case r of
                    Left e  -> GradedDone (Left (graderErrorText e))
                    Right v -> GradedDone (Right v)
        else pure ()

-- | Handle the result of an async grading: store the verdict for display, or
-- report that the exact-match grade stands when the model is unreachable.
handleGradedEvent :: Either Text Verdict -> EventM Name AppState ()
handleGradedEvent mResult = case mResult of
    Right verdict -> modify $ \st -> st
        { asDrill = fmap (\d -> d { dsVerdict = Just verdict }) (asDrill st)
        , asMessage = Just $ "LLM: " <> verdictSummary verdict
        }
    Left err -> modify $ \st -> st
        { asMessage = Just $ "Grading unavailable (" <> err <> ") — exact-match grade stands"
        }
  where
    verdictSummary v = verdictKindText (vdKind v)
                    <> " (suggested rating " <> T.pack (show (vdRating v)) <> ")"

graderErrorText :: GraderError -> Text
graderErrorText (GraderModelError e) = e
graderErrorText (GraderMalformed e)  = e

-- | Handle reading drill events
handleReadingDrill :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleReadingDrill (VtyEvent (V.EvKey (V.KChar ' ') [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> modify $ \st -> st { asDrill = Just $ drill { dsRevealAnswer = True } }
handleReadingDrill (VtyEvent (V.EvKey (V.KChar c) [])) | c `elem` ['1'..'4'] = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> when (dsRevealAnswer drill) $ do
            let quality = ratingToQuality (digitToInt c)
            recordAndAdvance quality
handleReadingDrill (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> when (dsRevealAnswer drill) $
            recordAndAdvance Good  -- Default to Good on Enter
handleReadingDrill _ = pure ()

-- | Submit an answer and check correctness
submitAnswer :: EventM Name AppState ()
submitAnswer = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> do
            let idx = dsCurrentIndex drill
            when (idx < length (dsExercises drill)) $ do
                utcNow <- liftIO getCurrentTime
                let prompt = dsExercises drill !! idx
                    isCorrect = checkAnswer prompt (dsUserInput drill)
                    vocabId' = epVocabId prompt
                    exType = epExerciseType prompt
                    cardTime = case dsCardStartTime drill of
                        Nothing    -> 0
                        Just start -> round (diffUTCTime utcNow start)

                -- Update drill state
                modify $ \st -> st
                    { asDrill = Just $ drill
                        { dsShowResult = Just isCorrect
                        , dsCorrectCount = if isCorrect then dsCorrectCount drill + 1 else dsCorrectCount drill
                        , dsTotalCount = dsTotalCount drill + 1
                        }
                    }

                -- Update SRS state
                let quality = if isCorrect then Good else Again
                updateCardSRS vocabId' quality exType cardTime

                -- Record progress towards the daily goal
                recordDailyReview isCorrect

-- | Record result and advance to next exercise (for reading mode)
recordAndAdvance :: Quality -> EventM Name AppState ()
recordAndAdvance quality = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> do
            let idx = dsCurrentIndex drill
            when (idx < length (dsExercises drill)) $ do
                utcNow <- liftIO getCurrentTime
                let prompt = dsExercises drill !! idx
                    vocabId' = epVocabId prompt
                    exType = epExerciseType prompt
                    cardTime = case dsCardStartTime drill of
                        Nothing    -> 0
                        Just start -> round (diffUTCTime utcNow start)
                -- Update SRS state
                updateCardSRS vocabId' quality exType cardTime

            -- Record progress towards the daily goal
            recordDailyReview (quality >= Good)

            let newDrill = drill
                    { dsCorrectCount = if quality >= Good then dsCorrectCount drill + 1 else dsCorrectCount drill
                    , dsTotalCount = dsTotalCount drill + 1
                    }
            put $ s { asDrill = Just newDrill }
            advanceDrill

-- | Speak Korean text aloud via espeak-ng (listening practice). Synthesis
-- and playback run in a forked thread so the TUI never blocks; the outcome
-- arrives as a SpeakDone event. Falls back gracefully when espeak-ng or any
-- audio player is missing.
speakText :: BChan AppEvent -> Text -> EventM Name AppState ()
speakText chan text = do
    modify $ \st -> st { asMessage = Just "Speaking..." }
    liftIO $ void $ forkIO $ do
        played <- case espeakCommand speechTempPath text of
            (prog:args) -> do
                r <- try $ callProcess prog args
                case (r :: Either SomeException ()) of
                    Left _  -> pure False
                    Right _ -> do
                        ok <- playFirstAvailable speechTempPath
                        _ <- try (removeFile speechTempPath) :: IO (Either SomeException ())
                        pure ok
            [] -> pure False
        writeBChan chan (SpeakDone
            (if played then Nothing
             else Just "Speech failed — is espeak-ng installed? (nix shell nixpkgs#espeak-ng)"))

-- | Try each player command in order; the first that runs wins.
playFirstAvailable :: FilePath -> IO Bool
playFirstAvailable wavPath = go (playerCommands wavPath)
  where
    go [] = pure False
    go (cmd:rest) = case cmd of
        (prog:progArgs) -> do
            r <- try $ callProcess prog progArgs
            case (r :: Either SomeException ()) of
                Right _ -> pure True
                Left _  -> go rest
        [] -> go rest

-- | Record one review towards the daily goal (if a session is active) and
-- persist it, so an in-progress session survives restarts.
recordDailyReview :: Bool -> EventM Name AppState ()
recordDailyReview correct = do
    s <- get
    case asDailySession s of
        Just p -> do
            let p' = recordReview correct p
            liftIO $ saveDailySession p'
            modify $ \st -> st { asDailySession = Just p' }
        Nothing -> pure ()

-- | Advance to next exercise
advanceDrill :: EventM Name AppState ()
advanceDrill = do
    s <- get
    case asDrill s of
        Nothing -> pure ()
        Just drill -> do
            let newIdx = dsCurrentIndex drill + 1
            if newIdx >= length (dsExercises drill)
                then endDrill
                else do
                    utcNow <- liftIO getCurrentTime
                    let nextMode = case drop newIdx (dsExercises drill) of
                            (np:_) -> exerciseTypeToDrillMode (epExerciseType np)
                            []     -> dsMode drill
                    modify $ \st -> st
                        { asDrill = Just $ drill
                            { dsCurrentIndex = newIdx
                            , dsUserInput = ""
                            , dsShowResult = Nothing
                            , dsRevealAnswer = False
                            , dsMode = nextMode
                            , dsCardStartTime = Just utcNow
                            }
                        }

-- | End drill session and return to menu. Computes the "about to forget"
-- words (due cards the session did not cover) and offers to review them.
endDrill :: EventM Name AppState ()
endDrill = do
    s <- get
    utcNow <- liftIO getCurrentTime
    let now = utcToLocalTime utc utcNow
        cardMap = Map.fromList [(vocabId c, c) | c <- asVocabCards s]
        wordText st = maybe "?" korean (Map.lookup (vstVocabId st) cardMap)
        (msg, forgetIds) = case asDrill s of
            Nothing -> (Nothing, [] :: [VocabularyId])
            Just drill ->
                let coveredIds = map epVocabId (dsExercises drill)
                    forget = aboutToForget now (Map.elems (asVocabStates s)) coveredIds
                    currentMastered = masteredCountOf (Map.elems (asVocabStates s))
                    milestonePart
                        | Just t <- milestoneFor (asMasteredAtSessionStart s) currentMastered
                        = ". Congratulations — you reached the "
                            <> rankNameFor (rankFor t) <> " rank!"
                        | otherwise = ""
                    scoreMsg = "Session complete! Score: "
                        <> T.pack (show $ dsCorrectCount drill)
                        <> "/"
                        <> T.pack (show $ dsTotalCount drill)
                    dailyPart = case asDailySession s of
                        Just p | goalReached p ->
                            " " <> completionSummary p
                                <> " \128293 " <> T.pack (show (asDailyStreak s))
                                <> "-day streak!"
                        _ -> ""
                    baseMsg = scoreMsg <> milestonePart <> dailyPart
                    msg'
                        | null forget = Just baseMsg
                        | otherwise = Just $ baseMsg
                            <> ". About to forget: "
                            <> T.intercalate ", " (map wordText forget)
                            <> " — press 'r' to review them now."
                in (msg', map vstVocabId forget)
    modify $ \st -> st
        { asScreen = MainMenuScreen
        , asDrill = Nothing
        , asAboutToForget = forgetIds
        , asMessage = msg
        }

-- | Review the words the last session was about to forget (due cards it did
-- not cover). Started from the menu with 'r' after a session summary.
startReviewAboutToForget :: EventM Name AppState ()
startReviewAboutToForget = do
    s <- get
    let forgetIds = asAboutToForget s
        cardMap = Map.fromList [(vocabId c, c) | c <- asVocabCards s]
        cards = [c | vid <- forgetIds, Just c <- [Map.lookup vid cardMap]]
    if null cards
        then modify $ \st -> st { asMessage = Just "Nothing to review — you covered everything!" }
        else do
            utcNow <- liftIO getCurrentTime
            let prompts = map (generateExercisePrompt Reading) cards
                drill   = (initialDrillState ReadingMode prompts) { dsCardStartTime = Just utcNow }
            beginDrillSession drill

-- ---------------------------------------------------------------------------
-- Dictionary lookup (KRDICT)
-- ---------------------------------------------------------------------------

-- | Enter the dictionary lookup screen with a fresh session.
startLookup :: EventM Name AppState ()
startLookup = modify $ \s -> s
    { asScreen  = LookupScreen
    , asLookup  = Just initialLookupState
    , asMessage = Nothing
    }

-- | Render a KRDICT error as its message text.
krdictErrorText :: KrdictError -> Text
krdictErrorText (KrdictHttpError t)   = t
krdictErrorText (KrdictApiError t)    = t
krdictErrorText (KrdictParseError t)  = t
krdictErrorText (KrdictConfigError t) = t

-- | Handle events on the dictionary lookup screen.
--
-- Two modes, mirroring the chat screen:
--   * Insert mode - the query is typed in two-beolsik (a-z -> jamo).
--   * Normal mode - after a lookup; j/k (or the arrows) move the highlight
--     over the results, Space/Enter saves the highlighted word and advances,
--     i resumes editing the query.
--
-- Enter in Insert mode fetches from KRDICT asynchronously (BChan + forkIO).
handleLookupEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
-- Async lookup result arrived: fold it in and switch to NormalMode.
handleLookupEvent _ (AppEvent (KrdictLookupDone outcome)) = do
    s <- get
    case asLookup s of
        Nothing -> pure ()
        Just lk -> do
            let lk' = applyLookupOutcome outcome lk
            sugg <- case outcome of
                Left err
                    | isNoResultsError err ->
                        do pool <- liftIO loadLocalWords
                           pure (suggestions pool (lookupQuery lk))
                    | otherwise            -> pure []
                Right _                    -> pure []
            modify $ \st -> st { asLookup = Just (lk' { lkSuggestions = sugg }) }
            -- New results always start at the top of the viewport.
            vScrollToBeginning (viewportScroll LookupViewport)
-- Key events: route by input mode.
handleLookupEvent chan ev = do
    s <- get
    case asLookup s of
        Nothing -> pure ()
        Just lk -> case lkMode lk of
            InsertMode -> handleLookupInsert chan ev lk
            NormalMode -> handleLookupNormal chan ev lk

-- | Insert mode: the query is being typed (two-beolsik).
handleLookupInsert :: BChan AppEvent -> BrickEvent Name AppEvent -> LookupState -> EventM Name AppState ()
-- Enter: submit the composed word (guarded: non-empty, not already loading).
handleLookupInsert chan (VtyEvent (V.EvKey V.KEnter [])) lk
    | lkStatus lk == LookupLoading || null (lkInput lk) = pure ()
    | otherwise = submitLookupQuery chan lk
-- Backspace: drop the last jamo.
handleLookupInsert _ (VtyEvent (V.EvKey V.KBS [])) lk =
    modify $ \st -> st { asLookup = Just (popJamo lk) }
-- A letter: map to a jamo and append it to the input.
handleLookupInsert _ (VtyEvent (V.EvKey (V.KChar c) [])) lk =
    case qwertyToJamo (toLower c) of
        Nothing -> pure ()
        Just j  -> modify $ \st -> st { asLookup = Just (applyJamo lk j) }
-- Esc: leave if we have not looked up yet; otherwise drop back to browser mode.
handleLookupInsert _ (VtyEvent (V.EvKey V.KEsc [])) lk =
    case lkStatus lk of
        LookupIdle    -> modify $ \st -> st { asScreen = MainMenuScreen, asLookup = Nothing }
        LookupLoading -> modify $ \st -> st { asScreen = MainMenuScreen, asLookup = Nothing }
        _             -> modify $ \st -> st { asLookup = Just (lk { lkMode = NormalMode }) }
handleLookupInsert _ _ _ = pure ()

-- | Normal mode: browse the results and save them, or fall back to a
-- "did you mean" suggestion when the lookup found nothing.
handleLookupNormal :: BChan AppEvent -> BrickEvent Name AppEvent -> LookupState -> EventM Name AppState ()
-- j / down arrow: next result.
handleLookupNormal _ (VtyEvent (V.EvKey (V.KChar 'j') [])) lk = do
    vScrollBy (viewportScroll LookupViewport) 8
    modify $ \st -> st { asLookup = Just (moveCursor 1 lk) }
handleLookupNormal _ (VtyEvent (V.EvKey V.KDown [])) lk = do
    vScrollBy (viewportScroll LookupViewport) 8
    modify $ \st -> st { asLookup = Just (moveCursor 1 lk) }
-- k / up arrow: previous result.
handleLookupNormal _ (VtyEvent (V.EvKey (V.KChar 'k') [])) lk = do
    vScrollBy (viewportScroll LookupViewport) (-8)
    modify $ \st -> st { asLookup = Just (moveCursor (-1) lk) }
handleLookupNormal _ (VtyEvent (V.EvKey V.KUp [])) lk = do
    vScrollBy (viewportScroll LookupViewport) (-8)
    modify $ \st -> st { asLookup = Just (moveCursor (-1) lk) }
-- Space / Enter: save the highlighted word, or adopt a suggestion.
handleLookupNormal chan (VtyEvent (V.EvKey (V.KChar ' ') [])) lk =
    lookupConfirm chan lk
handleLookupNormal chan (VtyEvent (V.EvKey V.KEnter [])) lk =
    lookupConfirm chan lk
-- i: resume editing the query.
handleLookupNormal _ (VtyEvent (V.EvKey (V.KChar 'i') [])) lk =
    modify $ \st -> st { asLookup = Just (lk { lkMode = InsertMode }) }
-- Esc: leave the lookup screen.
handleLookupNormal _ (VtyEvent (V.EvKey V.KEsc [])) _ =
    modify $ \st -> st { asScreen = MainMenuScreen, asLookup = Nothing }
handleLookupNormal _ _ _ = pure ()

-- | On Space/Enter in Normal mode: if there is a result set, save the
-- highlighted word and advance; otherwise (a failed lookup) adopt the top
-- "did you mean" suggestion as the new query and re-submit it.
lookupConfirm :: BChan AppEvent -> LookupState -> EventM Name AppState ()
lookupConfirm chan lk
    | not (null (lookupResults lk)) = saveCurrentWord lk
    | otherwise                      = case lkSuggestions lk of
        (w:_) -> submitLookupQuery chan (retargetLookup w lk)
        []    -> pure ()

-- | Submit the composed word to KRDICT in the background and feed the outcome
-- back through the BChan when it lands.
submitLookupQuery :: BChan AppEvent -> LookupState -> EventM Name AppState ()
submitLookupQuery chan lk = do
    let word = lookupQuery lk
    modify $ \st -> st { asLookup = Just (submitLookup lk) }
    liftIO $ void $ forkIO $ do
        mKey <- lookupEnv "KRDICT_API_KEY"
        result <- case mKey of
            Nothing -> return
                (Left (KrdictApiError (T.pack "KRDICT_API_KEY is not set. Put your key in .envrc.local and run: direnv allow")))
            Just key -> lookupCached (T.pack key) word
        writeBChan chan (KrdictLookupDone (case result of
            Left  e -> Left (krdictErrorText e)
            Right w -> Right w))

-- | Save one LLM-extracted word, enriched from KRDICT when an API key is
-- available (cache-first lookup; enrichment failure is non-fatal).
saveExtractedWord :: TOPIK_Level -> Maybe String -> ExtractedWord -> IO (Maybe VocabularyCard)
saveExtractedWord level mKey ew = do
    mkw <- krdictEnrichmentFor ew mKey
    saveLearnedWord level ew mkw

-- | Best-effort KRDICT entry for an extracted word. Prefers the entry whose
-- headword matches exactly; falls back to the first result. No key, no
-- results, or any error yields 'Nothing'.
krdictEnrichmentFor :: ExtractedWord -> Maybe String -> IO (Maybe KrdictWord)
krdictEnrichmentFor _ Nothing = pure Nothing
krdictEnrichmentFor ew (Just key) = do
    result <- lookupCached (T.pack key) (ewKorean ew)
    pure $ case result of
        Right ws -> listToMaybe (filter (\w -> kwWord w == ewKorean ew) ws)
        Left _   -> Nothing

-- | Save the highlighted word to the practice pool and show a feedback note.
saveCurrentWord :: LookupState -> EventM Name AppState ()
saveCurrentWord lk = do
    let (lk', mw) = saveHighlighted lk
    case mw of
        Nothing -> pure ()
        Just w -> do
            added <- saveWordsToPool (lkStorySentence lk) [w]
            let note = if added == 0
                           then Just $ "Already in your pool: " <> kwWord w
                           else Just $ "Saved " <> kwWord w <> " to your practice pool."
            modify $ \st -> st { asLookup = Just (lk' { lkNote = note }) }
            -- The save advanced the highlight to the next entry; follow it.
            vScrollBy (viewportScroll LookupViewport) 8

-- ---------------------------------------------------------------------------
-- Review screen
-- ---------------------------------------------------------------------------

-- | Persist a KrdictWord list to the learned-words store; new words enter
-- the SRS pool with a fresh state. Already-saved words are de-duped by the
-- underlying saveKrdictWord. 'Just sentence' attaches a story sentence as the
-- card's example sentence (OUT-35 inline save).
saveWordsToPool :: Maybe Text -> [KrdictWord] -> EventM Name AppState Int
saveWordsToPool mkExample kwords = do
    s <- get
    let level = maybe One intToLevel (settingsKoreanLevel (asSettings s))
    saved <- liftIO $ mapM (saveKrdictWordWithExample level mkExample) kwords
    let newCards = [ c | Just c <- saved ]
    when (not (null newCards)) $ do
        now <- liftIO getCurrentTime
        let localNow  = utcToLocalTime utc now
            newStates = foldr
                (\c m -> Map.insert (vocabId c) (newVocabularyState (vocabId c) localNow) m)
                (asVocabStates s)
                newCards
        modify $ \st -> st
            { asVocabCards  = asVocabCards s ++ newCards
            , asVocabStates = newStates
            }
    pure (length newCards)

-- ---------------------------------------------------------------------------
-- AI Lesson handlers
-- ---------------------------------------------------------------------------

-- | Build a student brief from the current AppState.
-- Combines quantitative stats (TOPIK level, vocabulary mastery) with the
-- AI-generated qualitative summary stored in asStudentProfile.
studentBrief :: AppState -> Maybe Text
studentBrief s
    | statsEmpty && profileEmpty = Nothing
    | otherwise                  = Just (T.unlines $ statsLines ++ profileLines)
  where
    settings = asSettings s
    states   = Map.elems (asVocabStates s)
    total    = length (asVocabCards s)
    nMastered      = length [v | v <- states, vstMasteryLevel v == Mastered]
    nIntermediate  = length [v | v <- states, vstMasteryLevel v == Intermediate]
    nLearning      = length [v | v <- states, vstMasteryLevel v == Learning]
    nNew           = length [v | v <- states, vstMasteryLevel v == New]
    levelStr = maybe "Not yet assessed"
                     (\l -> "TOPIK " <> T.pack (show l))
                     (settingsKoreanLevel settings)
    statsEmpty   = total == 0 && settingsKoreanLevel settings == Nothing
    profileEmpty = all (null . spNotes) (asStudentProfile s)
    statsLines =
        [ "TOPIK Level: " <> levelStr
        , "Vocabulary:   " <> T.pack (show total) <> " words"
            <> "  (" <> T.pack (show nMastered)     <> " Mastered"
            <> " · " <> T.pack (show nIntermediate) <> " Intermediate"
            <> " · " <> T.pack (show nLearning)     <> " Learning"
            <> " · " <> T.pack (show nNew)           <> " New)"
        ]
    recentNotes = case asStudentProfile s of
        Nothing -> []
        Just p  -> takeLast 5 (spNotes p)
    takeLast n xs = drop (max 0 (length xs - n)) xs
    profileLines
        | null recentNotes = []
        | otherwise =
            "" : "Session history (oldest → newest):" : map formatNote recentNotes
    formatNote note =
        "[" <> T.pack (formatTime defaultTimeLocale "%Y-%m-%d" (snDate note)) <> "] "
        <> snContent note

-- | Open an AI lesson chat. Kicks off the AI's opening message immediately.
startLLMLesson :: BChan AppEvent -> AgentTask -> EventM Name AppState ()
startLLMLesson chan task = do
    s <- get
    let settings  = asSettings s
        level     = fromMaybe 1 (settingsKoreanLevel settings)
        persona   = Persona { personaName  = settingsPersonaName  settings
                            , personaStyle = settingsPersonaStyle settings }
        chat      = initialLLMChatState task persona
        brief     = studentBrief s
        sysPrompt = agentSystemPrompt persona task (settingsLanguage settings) level brief
        cfg       = providerFromSettings settings
    put s { asScreen = LLMChatScreen, asLLMChat = Just chat, asMessage = Nothing }
    liftIO $ void $ forkIO $ do
        let openingMsg = OllamaMessage { role = "user", content = "[Begin lesson]" }
        result <- cpStream cfg sysPrompt [openingMsg] (\tok -> writeBChan chan (LLMToken tok))
        case result of
            Left err   -> writeBChan chan (LLMStreamError err)
            Right full -> writeBChan chan (LLMStreamDone full)

-- | Handle events on the LLM chat screen.
-- Async events are mode-independent; key events are routed by llmInputMode.
handleLLMChatEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
-- Async response arrived from the background thread
handleLLMChatEvent chan (AppEvent (LLMResponse result)) = do
    s <- get
    case asLLMChat s of
        Nothing   -> pure ()
        Just chat -> case result of
            Left err ->
                modify $ \st -> st
                    { asLLMChat = Just chat { llmWaiting = False, llmError = Just err } }
            Right resp -> do
                let spoken       = isSpokenOccasion resp
                    assistantMsg = LLMMessage { llmRole = "assistant", llmContent = resp
                                              , llmIsSpoken = spoken }
                    newMsgs      = llmMessages chat ++ [assistantMsg]
                    detectedLevel = parseAssessmentLevel resp
                    newSettings   = case detectedLevel of
                        Nothing  -> asSettings s
                        Just lvl -> (asSettings s) { settingsKoreanLevel = Just lvl }
                when (isJust detectedLevel) $
                    liftIO $ saveSettings newSettings
                modify $ \st -> st
                    { asLLMChat  = Just chat { llmMessages = newMsgs, llmWaiting = False }
                    , asSettings = newSettings
                    }
                vScrollToEnd (viewportScroll ChatHistoryViewport)
                let settings = asSettings s
                    cfg      = providerFromSettings settings
                    lang     = settingsLanguage settings
                    oMsgs    = map (\m -> OllamaMessage (llmRole m) (llmContent m)) newMsgs
                liftIO $ void $ forkIO $ do
                    extracted <- extractVocabFromConversation cfg lang oMsgs
                    case extracted of
                        Right ws | not (null ws) -> writeBChan chan (LLMExtraction ws)
                        _                        -> pure ()
-- Streaming token arrived: append to partial buffer and scroll
handleLLMChatEvent _ (AppEvent (LLMToken tok)) = do
    modify $ \s -> case asLLMChat s of
        Nothing   -> s
        Just chat -> s { asLLMChat = Just chat
            { llmPartial = Just (fromMaybe "" (llmPartial chat) <> tok) } }
    vScrollToEnd (viewportScroll ChatHistoryViewport)
-- Stream complete: commit partial to messages, clear streaming state, run post-processing
handleLLMChatEvent chan (AppEvent (LLMStreamDone fullText)) = do
    s <- get
    case asLLMChat s of
        Nothing   -> pure ()
        Just chat -> do
            let spoken        = isSpokenOccasion fullText
                assistantMsg  = LLMMessage { llmRole = "assistant", llmContent = fullText
                                           , llmIsSpoken = spoken }
                newMsgs       = llmMessages chat ++ [assistantMsg]
                detectedLevel = parseAssessmentLevel fullText
                newSettings   = case detectedLevel of
                    Nothing  -> asSettings s
                    Just lvl -> (asSettings s) { settingsKoreanLevel = Just lvl }
            when (isJust detectedLevel) $
                liftIO $ saveSettings newSettings
            modify $ \st -> st
                { asLLMChat  = Just chat { llmMessages = newMsgs
                                         , llmWaiting  = False
                                         , llmPartial  = Nothing }
                , asSettings = newSettings
                }
            vScrollToEnd (viewportScroll ChatHistoryViewport)
            let cfg   = providerFromSettings (asSettings s)
                lang  = settingsLanguage (asSettings s)
                oMsgs = map (\m -> OllamaMessage (llmRole m) (llmContent m)) newMsgs
            liftIO $ void $ forkIO $ do
                extracted <- extractVocabFromConversation cfg lang oMsgs
                case extracted of
                    Right ws | not (null ws) -> writeBChan chan (LLMExtraction ws)
                    _                        -> pure ()
-- Stream error: clear streaming state, show error
handleLLMChatEvent _ (AppEvent (LLMStreamError err)) =
    modify $ \s -> case asLLMChat s of
        Nothing   -> s
        Just chat -> s { asLLMChat = Just chat
            { llmWaiting = False, llmPartial = Nothing, llmError = Just err } }
-- Route key events by input mode
handleLLMChatEvent chan ev = do
    s <- get
    case asLLMChat s of
        Nothing   -> pure ()
        Just chat -> case llmInputMode chat of
            NormalMode -> handleChatNormal chan ev
            InsertMode -> handleChatInsert chan ev

-- | Normal mode: navigation, send, mode switch, keyboard toggle.
handleChatNormal :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleChatNormal chan (VtyEvent (V.EvKey V.KEnter [])) = sendChatMessage chan
handleChatNormal chan (VtyEvent (V.EvKey V.KEsc [])) = do
    s <- get
    case asLLMChat s of
        Just chat | not (null (llmMessages chat)) -> do
            let settings = asSettings s
                cfg      = providerFromSettings settings
                lang     = settingsLanguage settings
                oMsgs    = map (\m -> OllamaMessage (llmRole m) (llmContent m))
                               (llmMessages chat)
            liftIO $ void $ forkIO $ do
                result <- summarizeSession cfg lang oMsgs
                case result of
                    Right noteText -> writeBChan chan (LLMSummary noteText)
                    Left _         -> pure ()
        _ -> pure ()
    modify $ \st -> st { asScreen = MainMenuScreen, asLLMChat = Nothing }
handleChatNormal _ (VtyEvent (V.EvKey (V.KChar 'i') [])) = do
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmInputMode = InsertMode } }
    vty <- getVtyHandle
    liftIO $ do
        (w, h) <- V.displayBounds (V.outputIface vty)
        V.update vty $ V.picForImage $ V.backgroundFill w h
handleChatNormal _ (VtyEvent (V.EvKey (V.KChar 'K') [])) = do
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmShowKeyboard = not (llmShowKeyboard c) } }
    -- The ~10-row layout shift leaves ghost rows when vty diffs old→new.
    -- Write a blank picture first so vty's baseline is empty; the next
    -- Brick render then diffs empty→new and sends a complete repaint.
    vty <- getVtyHandle
    liftIO $ do
        (w, h) <- V.displayBounds (V.outputIface vty)
        V.update vty $ V.picForImage $ V.backgroundFill w h
handleChatNormal _ (VtyEvent (V.EvKey V.KUp [])) =
    vScrollBy (viewportScroll ChatHistoryViewport) (-1)
handleChatNormal _ (VtyEvent (V.EvKey V.KDown [])) =
    vScrollBy (viewportScroll ChatHistoryViewport) 1
handleChatNormal _ (VtyEvent (V.EvKey (V.KChar 'k') [])) =
    vScrollBy (viewportScroll ChatHistoryViewport) (-1)
handleChatNormal _ (VtyEvent (V.EvKey (V.KChar 'j') [])) =
    vScrollBy (viewportScroll ChatHistoryViewport) 1
handleChatNormal _ _ = pure ()

-- | Insert mode: typing, backspace, newline, return to normal.
handleChatInsert :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleChatInsert _ (VtyEvent (V.EvKey V.KEsc [])) = do
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmInputMode = NormalMode } }
    vty <- getVtyHandle
    liftIO $ do
        (w, h) <- V.displayBounds (V.outputIface vty)
        V.update vty $ V.picForImage $ V.backgroundFill w h
handleChatInsert _ (VtyEvent (V.EvKey V.KEnter [])) =
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmInput = llmInput c <> "\n" } }
handleChatInsert _ (VtyEvent (V.EvKey (V.KChar ch) [])) =
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmInput = llmInput c <> T.singleton ch } }
handleChatInsert _ (VtyEvent (V.EvKey V.KBS [])) =
    modify $ \s -> case asLLMChat s of
        Nothing -> s
        Just c  -> s { asLLMChat = Just c { llmInput = T.dropEnd 1 (llmInput c) } }
handleChatInsert _ _ = pure ()

-- | Send the current input as a user message.
sendChatMessage :: BChan AppEvent -> EventM Name AppState ()
sendChatMessage chan = do
    s <- get
    case asLLMChat s of
        Nothing   -> pure ()
        Just chat ->
            let input = T.strip (llmInput chat)
            in if T.null input || llmWaiting chat
               then pure ()
               else do
                    let userMsg   = LLMMessage { llmRole = "user", llmContent = input
                                               , llmIsSpoken = False }
                        newMsgs   = llmMessages chat ++ [userMsg]
                        settings  = asSettings s
                        level     = fromMaybe 1 (settingsKoreanLevel settings)
                        brief     = studentBrief s
                        sysPrompt = agentSystemPrompt (llmPersona chat) (llmTask chat)
                                        (settingsLanguage settings) level brief
                        cfg       = providerFromSettings settings
                        oMsgs     = map (\m -> OllamaMessage (llmRole m) (llmContent m)) newMsgs
                    modify $ \st -> st
                        { asLLMChat = Just chat
                            { llmMessages  = newMsgs
                            , llmInput     = ""
                            , llmWaiting   = True
                            , llmError     = Nothing
                            , llmInputMode = NormalMode
                            }
                        }
                    liftIO $ void $ forkIO $ do
                        res <- cpStream cfg sysPrompt oMsgs (\tok -> writeBChan chan (LLMToken tok))
                        case res of
                            Left err   -> writeBChan chan (LLMStreamError err)
                            Right full -> writeBChan chan (LLMStreamDone full)

-- | Handle settings screen events.
handleSettingsEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
-- Esc: cancel goal editing when active, otherwise leave the settings screen
handleSettingsEvent _ (VtyEvent (V.EvKey V.KEsc [])) = do
    s <- get
    case asGoalEdit s of
        Just _  -> modify $ \st -> st { asGoalEdit = Nothing }
        Nothing -> modify $ \st -> st { asScreen = MainMenuScreen }
-- Enter: confirm the goal edit when active, otherwise leave the settings screen
handleSettingsEvent _ (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    case asGoalEdit s of
        Just (field, buf) -> commitGoalEdit field buf
        Nothing           -> modify $ \st -> st { asScreen = MainMenuScreen }
-- Characters: digits extend the goal buffer while editing; otherwise 'l'
-- toggles language, 'p' opens persona, 'g'/'m' start goal editing
handleSettingsEvent chan (VtyEvent (V.EvKey (V.KChar c) [])) = do
    s <- get
    case asGoalEdit s of
        Just (field, buf)
            | isDigit c   -> modify $ \st -> st { asGoalEdit = Just (field, buf <> T.singleton c) }
            | otherwise   -> pure ()
        Nothing -> case c of
            'l' -> do
                let old = asSettings s
                    new = old { settingsLanguage = case settingsLanguage old of
                                    English -> Swedish
                                    Swedish -> English
                              }
                liftIO $ saveSettings new
                modify $ \st -> st { asSettings = new }
            'p' -> modify $ \st -> st { asScreen = PersonaScreen }
            'g' -> startGoalEdit GoalEditReviews
            'm' -> startGoalEdit GoalEditMinutes
            'e' -> openEnginePicker chan
            _   -> pure ()
-- Backspace trims the goal buffer while editing
handleSettingsEvent _ (VtyEvent (V.EvKey V.KBS [])) =
    modify $ \s -> case asGoalEdit s of
        Nothing           -> s
        Just (field, buf) -> s { asGoalEdit = Just (field, T.dropEnd 1 buf) }
handleSettingsEvent _ _ = pure ()

-- | Seed the goal edit buffer from the configured goal.
startGoalEdit :: GoalEditField -> EventM Name AppState ()
startGoalEdit field = do
    s <- get
    let goal = settingsSessionGoal (asSettings s)
        seed = case field of
            GoalEditReviews -> T.pack (show (sgReviewTarget goal))
            GoalEditMinutes -> T.pack (show (sgMinuteBudget goal))
    modify $ \st -> st { asGoalEdit = Just (field, seed) }

-- | Parse and validate the edited goal field; persist on success.
commitGoalEdit :: GoalEditField -> Text -> EventM Name AppState ()
commitGoalEdit field buf = do
    s <- get
    let settings = asSettings s
        goal = settingsSessionGoal settings
    case readMaybe (T.unpack buf) :: Maybe Int of
        Nothing ->
            modify $ \st -> st { asMessage = Just "Goal must be a number" }
        Just newValue ->
            let (reviews, minutes) = case field of
                    GoalEditReviews -> (newValue, sgMinuteBudget goal)
                    GoalEditMinutes -> (sgReviewTarget goal, newValue)
            in case validateSessionGoal reviews minutes of
                Left err ->
                    modify $ \st -> st { asMessage = Just err }
                Right newGoal -> do
                    let newSettings = settings { settingsSessionGoal = newGoal }
                    liftIO $ saveSettings newSettings
                    modify $ \st -> st
                        { asSettings = newSettings
                        , asGoalEdit = Nothing
                        , asMessage  = Just "Daily goal saved"
                        }

-- | Handle persona screen events.
handlePersonaEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handlePersonaEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = SettingsScreen }
-- [N] prompts inline editing of persona name via llmInput as scratch buffer
handlePersonaEvent (VtyEvent (V.EvKey (V.KChar 'n') [])) = do
    s <- get
    let name = settingsPersonaName (asSettings s)
    modify $ \st -> st { asPersonaEdit = Just (PersonaEditName, name) }
handlePersonaEvent (VtyEvent (V.EvKey (V.KChar 't') [])) = do
    s <- get
    let editStyle = settingsPersonaStyle (asSettings s)
    modify $ \st -> st { asPersonaEdit = Just (PersonaEditStyle, editStyle) }
-- While editing: character input, backspace, enter to confirm, esc to cancel
handlePersonaEvent (VtyEvent (V.EvKey (V.KChar c) [])) =
    modify $ \s -> case asPersonaEdit s of
        Nothing         -> s
        Just (field, t) -> s { asPersonaEdit = Just (field, t <> T.singleton c) }
handlePersonaEvent (VtyEvent (V.EvKey V.KBS [])) =
    modify $ \s -> case asPersonaEdit s of
        Nothing         -> s
        Just (field, t) -> s { asPersonaEdit = Just (field, T.dropEnd 1 t) }
handlePersonaEvent (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    case asPersonaEdit s of
        Nothing -> pure ()
        Just (field, value) -> do
            let old = asSettings s
                new = case field of
                    PersonaEditName  -> old { settingsPersonaName  = value }
                    PersonaEditStyle -> old { settingsPersonaStyle = value }
            liftIO $ saveSettings new
            modify $ \st -> st { asSettings = new, asPersonaEdit = Nothing }
handlePersonaEvent _ = pure ()

-- | Update SRS state for a vocabulary card after review
-- 1. Get current state from asVocabStates (or initialize new)
-- 2. Call SM-2 algorithm to calculate new state
-- 3. Update asVocabStates in memory
-- 4. Persist via runJsonRepository
-- 5. Log the activity
updateCardSRS :: VocabularyId -> Quality -> ExerciseType -> Int -> EventM Name AppState ()
updateCardSRS vocabId' quality exType timeSpent = do
    s <- get

    -- Get current time
    utcNow <- liftIO getCurrentTime
    let now = utcToLocalTime utc utcNow

    -- Get or initialize vocabulary state
    let vocabStates = asVocabStates s
        currentState = case Map.lookup vocabId' vocabStates of
            Just state -> state
            Nothing -> newVocabularyState vocabId' now

    -- Calculate new SRS state using the configured scheduler (SM-2 or FSRS)
    let scheduler = algorithmFromScheduler (settingsSrsAlgorithm (asSettings s))
        srsResult = calculateReview scheduler currentState quality now
        newState = applySRSResult currentState quality now srsResult

    -- Update in-memory state
    let newVocabStates = Map.insert vocabId' newState vocabStates

    -- Recalculate due cards
    let newDueCards = Map.keys $ Map.filter isDue newVocabStates
        isDue state = vstNextReviewDate state <= now

    modify $ \st -> st
        { asVocabStates = newVocabStates
        , asDueCards = newDueCards
        }

    -- Persist to JSON
    liftIO $ runJsonRepository $ saveVocabState newState

    -- Log activity
    let performance = Performance
            { perfAccuracy = Percentage (if quality >= Good then 100 else 0)
            , perfTimeSpent = timeSpent
            , perfWpm = Nothing
            }
        activity = ActivityEntry
            { actDate = now
            , actExerciseType = exType
            , actVocabularyId = Just vocabId'
            , actPerformance = performance
            , actSuccess = quality >= Good
            , actNotes = Nothing
            }
    liftIO $ runJsonRepository $ logActivity activity

-- | Handle progress screen events
handleProgressEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleProgressEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleProgressEvent (VtyEvent (V.EvKey V.KEnter [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleProgressEvent _ = pure ()

-- | Handle stats screen events
handleStatsEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleStatsEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleStatsEvent (VtyEvent (V.EvKey V.KUp [])) =
    modify $ \s -> s { asStatsSelectedDay = max 0 (asStatsSelectedDay s - 1) }
handleStatsEvent (VtyEvent (V.EvKey (V.KChar 'k') [])) =
    modify $ \s -> s { asStatsSelectedDay = max 0 (asStatsSelectedDay s - 1) }
handleStatsEvent (VtyEvent (V.EvKey V.KDown [])) = do
    s <- get
    let maxIdx = max 0 (Set.size (Set.fromList (map (localDay . actDate) (asActivities s))) - 1)
    modify $ \st -> st { asStatsSelectedDay = min maxIdx (asStatsSelectedDay st + 1) }
handleStatsEvent (VtyEvent (V.EvKey (V.KChar 'j') [])) = do
    s <- get
    let maxIdx = max 0 (Set.size (Set.fromList (map (localDay . actDate) (asActivities s))) - 1)
    modify $ \st -> st { asStatsSelectedDay = min maxIdx (asStatsSelectedDay st + 1) }
handleStatsEvent (VtyEvent (V.EvKey V.KEnter [])) = do
    s <- get
    if null (asActivities s)
        then pure ()
        else modify $ \st -> st { asScreen = DayDetailScreen }
handleStatsEvent _ = pure ()

-- | Handle day detail screen events
handleDayDetailEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleDayDetailEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = StatsScreen }
handleDayDetailEvent (VtyEvent (V.EvKey V.KEnter [])) =
    modify $ \s -> s { asScreen = StatsScreen }
handleDayDetailEvent _ = pure ()

-- | Handle the vocabulary review screen: j/k and the arrows move through the
-- saved words, Enter opens a word's definitions, Esc returns to the menu.
handleVocabularyEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleVocabularyEvent chan (VtyEvent (V.EvKey V.KEnter [])) = openWordFromVocab chan
handleVocabularyEvent _ (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleVocabularyEvent _ (VtyEvent (V.EvKey (V.KChar 'q') [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleVocabularyEvent _ (VtyEvent (V.EvKey V.KUp [])) =
    modify $ \s -> s { asVocabCursor = max 0 (asVocabCursor s - 1) }
handleVocabularyEvent _ (VtyEvent (V.EvKey (V.KChar 'k') [])) =
    modify $ \s -> s { asVocabCursor = max 0 (asVocabCursor s - 1) }
handleVocabularyEvent _ (VtyEvent (V.EvKey V.KDown [])) = do
    s <- get
    let maxIdx = max 0 (length (asVocabCards s) - 1)
    modify $ \st -> st { asVocabCursor = min maxIdx (asVocabCursor st + 1) }
handleVocabularyEvent _ (VtyEvent (V.EvKey (V.KChar 'j') [])) = do
    s <- get
    let maxIdx = max 0 (length (asVocabCards s) - 1)
    modify $ \st -> st { asVocabCursor = min maxIdx (asVocabCursor st + 1) }
handleVocabularyEvent _ _ = pure ()

-- | Enter on a vocabulary word: open its definition view and fetch it from
-- KRDICT (async, result arrives as a KrdictLookupDone channel event).
openWordFromVocab :: BChan AppEvent -> EventM Name AppState ()
openWordFromVocab chan = do
    s <- get
    case asVocabCards s of
        []    -> pure ()
        cards -> submitWordLookup chan (cards !! idx)
            where idx = max 0 (min (length cards - 1) (asVocabCursor s))

-- | Switch to the word-definition view and submit the KRDICT fetch.
submitWordLookup :: BChan AppEvent -> VocabularyCard -> EventM Name AppState ()
submitWordLookup chan card = do
    let word = korean card
    s <- get
    let wd = initialWordDefState word (Map.lookup word (asWordDefs s))
    modify $ \st -> st { asScreen = VocabWordScreen, asVocabWord = Just wd }
    liftIO $ void $ forkIO $ do
        mKey <- lookupEnv "KRDICT_API_KEY"
        result <- case mKey of
            Nothing -> return
                (Left (KrdictApiError (T.pack "KRDICT_API_KEY is not set. Put your key in .envrc.local and run: direnv allow")))
            Just key -> lookupCached (T.pack key) word
        writeBChan chan (KrdictLookupDone (case result of
            Left  e -> Left (krdictErrorText e)
            Right w -> Right w))

-- | Handle the word-definition view: the async KRDICT result arrives on the
-- shared channel, after which j/k move the definition highlight, Enter or
-- Space saves the highlighted one for this word, and Esc returns to the list.
handleWordDefEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
-- Async result: fold it into the view state.
handleWordDefEvent _ (AppEvent (KrdictLookupDone outcome)) = do
    s <- get
    case asVocabWord s of
        Nothing -> pure ()
        Just wd -> modify $ \st -> st
                     { asVocabWord = Just (applyWordDefOutcome outcome wd) }
handleWordDefEvent _ (VtyEvent (V.EvKey (V.KChar 'j') [])) = bumpDefCursor 1
handleWordDefEvent _ (VtyEvent (V.EvKey V.KDown  []))      = bumpDefCursor 1
handleWordDefEvent _ (VtyEvent (V.EvKey (V.KChar 'k') [])) = bumpDefCursor (-1)
handleWordDefEvent _ (VtyEvent (V.EvKey V.KUp   []))       = bumpDefCursor (-1)
handleWordDefEvent _ (VtyEvent (V.EvKey (V.KChar ' ') [])) = saveSelectedDefinition
handleWordDefEvent _ (VtyEvent (V.EvKey V.KEnter  []))     = saveSelectedDefinition
handleWordDefEvent chan (VtyEvent (V.EvKey (V.KChar 's') [])) = do
    s <- get
    case asVocabWord s of
        Just wd -> speakText chan (wdsWord wd)
        Nothing -> pure ()
handleWordDefEvent _ (VtyEvent (V.EvKey V.KEsc  [])) =
    modify $ \st -> st { asScreen = VocabularyScreen, asVocabWord = Nothing }
handleWordDefEvent _ _ = pure ()

-- | Move the definition highlight by one (clamped).
bumpDefCursor :: Int -> EventM Name AppState ()
bumpDefCursor delta = do
    s <- get
    case asVocabWord s of
        Nothing -> pure ()
        Just wd -> modify $ \st -> st
                     { asVocabWord = Just (moveDefCursor delta wd) }

-- | Save the highlighted definition as the saved one for this word: persist
-- to disk and update the in-memory map, with a confirmation note.
saveSelectedDefinition :: EventM Name AppState ()
saveSelectedDefinition = do
    s <- get
    case asVocabWord s of
        Nothing -> pure ()
        Just wd ->
            let (wd', mPref) = saveDefHighlighted wd
                word         = wdsWord wd
            in case mPref of
                Nothing -> modify $ \st -> st { asVocabWord = Just wd' }
                Just pref -> do
                    liftIO $ saveWordDefinition word pref
                    let note = "Saved definition #" <> T.pack (show (wdSenseOrder pref))
                    modify $ \st -> st
                        { asWordDefs  = Map.insert word pref (asWordDefs st)
                        , asVocabWord = Just wd' { wdsNote = Just note }
                        }

-- | Handle help screen events
handleHelpEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleHelpEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleHelpEvent (VtyEvent (V.EvKey V.KEnter [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleHelpEvent (VtyEvent (V.EvKey (V.KChar '?') [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleHelpEvent _ = pure ()

-- | Handle quit confirmation events
handleQuitEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleQuitEvent (VtyEvent (V.EvKey V.KEnter [])) = halt
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'y') [])) = halt
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'Y') [])) = halt
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'q') [])) = halt
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'Q') [])) = halt
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'n') [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleQuitEvent (VtyEvent (V.EvKey (V.KChar 'N') [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleQuitEvent (VtyEvent (V.EvKey V.KEsc [])) =
    modify $ \s -> s { asScreen = MainMenuScreen }
handleQuitEvent _ = pure ()

-- | Start typing practice - go to level selector
startTypingPractice :: EventM Name AppState ()
startTypingPractice = do
    s <- get
    let vocabWords = asTypingWords s
    if null vocabWords
        then modify $ \st -> st { asMessage = Just "No typing vocabulary loaded!" }
        else do
            -- Create initial typing state for level selection
            case headMay mainLevels of
                Nothing -> modify $ \st -> st { asMessage = Just "Error loading levels" }
                Just level -> do
                    let ts = initialTypingState level Echo [] vocabWords
                    modify $ \st -> st
                        { asScreen = TypingLevelSelectScreen
                        , asTyping = Just ts
                            { typSelectedLevel = tlNumber level
                            , typLevelSelectMode = TopLevelSelect
                            , typSelectedIndex = 0
                            }
                        , asMessage = Nothing
                        }

-- | Handle level selection events
handleLevelSelectEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleLevelSelectEvent (VtyEvent (V.EvKey V.KEsc [])) = handleLevelSelectEsc
handleLevelSelectEvent (VtyEvent (V.EvKey V.KUp [])) = navigateLevelUp
handleLevelSelectEvent (VtyEvent (V.EvKey (V.KChar 'k') [])) = navigateLevelUp
handleLevelSelectEvent (VtyEvent (V.EvKey V.KDown [])) = navigateLevelDown
handleLevelSelectEvent (VtyEvent (V.EvKey (V.KChar 'j') [])) = navigateLevelDown
handleLevelSelectEvent (VtyEvent (V.EvKey V.KEnter [])) = handleLevelSelectEnter
handleLevelSelectEvent _ = pure ()

-- | Handle Esc in level selector (back or exit)
handleLevelSelectEsc :: EventM Name AppState ()
handleLevelSelectEsc = do
    s <- get
    case asTyping s of
        Nothing -> modify $ \st -> st { asScreen = MainMenuScreen }
        Just ts -> case typLevelSelectMode ts of
            TopLevelSelect ->
                -- At top level, exit to main menu
                modify $ \st -> st { asScreen = MainMenuScreen, asTyping = Nothing }
            SubLevelSelect _ ->
                -- In sub-level, go back to top level
                modify $ \st -> st
                    { asTyping = Just ts
                        { typLevelSelectMode = TopLevelSelect
                        , typSelectedIndex = 0  -- Reset to first main level
                        }
                    }

-- | Navigate up in current level list
navigateLevelUp :: EventM Name AppState ()
navigateLevelUp = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> do
            let currentIdx = typSelectedIndex ts
            when (currentIdx > 0) $
                modify $ \st -> st { asTyping = Just ts { typSelectedIndex = currentIdx - 1 } }

-- | Navigate down in current level list
navigateLevelDown :: EventM Name AppState ()
navigateLevelDown = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> do
            let currentIdx = typSelectedIndex ts
                maxIdx = case typLevelSelectMode ts of
                    TopLevelSelect -> length mainLevels - 1
                    SubLevelSelect parentLevel -> length (getSubLevels parentLevel) - 1
            when (currentIdx < maxIdx) $
                modify $ \st -> st { asTyping = Just ts { typSelectedIndex = currentIdx + 1 } }

-- | Handle Enter in level selector (drill-in or start)
handleLevelSelectEnter :: EventM Name AppState ()
handleLevelSelectEnter = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> case typLevelSelectMode ts of
            TopLevelSelect -> do
                -- Get the selected main level
                let idx = typSelectedIndex ts
                case safeIndex mainLevels idx of
                    Nothing -> pure ()
                    Just level -> do
                        let levelNum = tlNumber level
                        if hasSubLevels levelNum
                            then
                                -- Drill into sub-levels
                                modify $ \st -> st
                                    { asTyping = Just ts
                                        { typLevelSelectMode = SubLevelSelect levelNum
                                        , typSelectedIndex = 0
                                        }
                                    }
                            else
                                -- Start the level directly
                                startLevelSession level ts
            SubLevelSelect parentLevel -> do
                -- Get the selected sub-level
                let subs = getSubLevels parentLevel
                    idx = typSelectedIndex ts
                case safeIndex subs idx of
                    Nothing -> pure ()
                    Just level -> startLevelSession level ts

-- | Safe index into list
safeIndex :: [a] -> Int -> Maybe a
safeIndex [] _ = Nothing
safeIndex (x:_) 0 = Just x
safeIndex (_:xs) n = if n < 0 then Nothing else safeIndex xs (n - 1)

-- | Safe head
headMay :: [a] -> Maybe a
headMay [] = Nothing
headMay (x:_) = Just x

-- | Start a typing practice session at the given level
startLevelSession :: TypingLevel -> TypingState -> EventM Name AppState ()
startLevelSession level ts = do
    let levelNum = tlNumber level
        -- Filter words for this exact level
        levelWords = filter (\w -> twLevel w == levelNum) (typWords ts)
    if null levelWords
        then modify $ \st -> st { asMessage = Just $ "No words for level " <> tlName level }
        else do
            utcNow <- liftIO getCurrentTime
            let prompts = createSessionPrompts Echo (take 20 levelWords)
                newTs = ts
                    { typLevel = level
                    , typPrompts = prompts
                    , typCurrentIndex = 0
                    , typTypedJamo = []
                    , typCharStatuses = []
                    , typStartTime = Nothing
                    , typStats = emptyTypingStats
                    , typSessionStart = Just utcNow
                    }
            modify $ \st -> st
                { asScreen = TypingPracticeScreen
                , asTyping = Just newTs
                }

-- | Handle typing practice events
handleTypingEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleTypingEvent (VtyEvent (V.EvKey V.KEsc [])) = endTypingPractice
handleTypingEvent (VtyEvent (V.EvKey (V.KChar '?') [])) = toggleHints
handleTypingEvent (VtyEvent (V.EvKey (V.KChar '\t') [])) = skipTypingWord
handleTypingEvent (VtyEvent (V.EvKey V.KBS [])) = handleTypingBackspace
handleTypingEvent (VtyEvent (V.EvKey (V.KChar c) [])) = handleTypingKeypress c
handleTypingEvent _ = pure ()

-- | Handle a keypress in typing mode
handleTypingKeypress :: Char -> EventM Name AppState ()
handleTypingKeypress c = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> case qwertyToJamo c of
            Nothing -> pure ()  -- Not a Korean key
            Just jamo -> do
                let currentPrompt = getCurrentTypingPrompt ts
                case currentPrompt of
                    Nothing -> advanceTypingWord  -- No more prompts
                    Just prompt -> do
                        let expected = tpExpectedJamo prompt
                        let typed = typTypedJamo ts
                        let newTyped = typed ++ [jamo]
                        let statuses = validateTyping expected newTyped
                        let isCorrect = length newTyped <= length expected &&
                                       statuses !! (length newTyped - 1) == Correct

                        -- Update stats
                        let stats = typStats ts
                        let newStats = if isCorrect
                                then stats { tsStreak = tsStreak stats + 1 }
                                else stats { tsStreak = 0 }

                        let newTs = ts
                                { typTypedJamo = newTyped
                                , typCharStatuses = statuses
                                , typLastKeyCorrect = Just isCorrect
                                , typStats = newStats
                                }

                        modify $ \st -> st { asTyping = Just newTs }

                        -- Check if word is complete
                        when (length newTyped >= length expected) $ do
                            let allCorrect = all (== Correct) statuses
                            updateTypingStatsAndAdvance allCorrect

-- | Handle backspace in typing mode
handleTypingBackspace :: EventM Name AppState ()
handleTypingBackspace = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> do
            let typed = typTypedJamo ts
            when (not $ null typed) $ do
                let newTyped = init typed
                let currentPrompt = getCurrentTypingPrompt ts
                let statuses = case currentPrompt of
                        Just prompt -> validateTyping (tpExpectedJamo prompt) newTyped
                        Nothing -> []
                modify $ \st -> st
                    { asTyping = Just ts
                        { typTypedJamo = newTyped
                        , typCharStatuses = statuses
                        , typLastKeyCorrect = Nothing
                        }
                    }

-- | Get current typing prompt
getCurrentTypingPrompt :: TypingState -> Maybe TypingPrompt
getCurrentTypingPrompt ts
    | typCurrentIndex ts < length (typPrompts ts) =
        Just (typPrompts ts !! typCurrentIndex ts)
    | otherwise = Nothing

-- | Update stats and advance to next word
updateTypingStatsAndAdvance :: Bool -> EventM Name AppState ()
updateTypingStatsAndAdvance wasCorrect = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> do
            let stats = typStats ts
            let newStats = stats
                    { tsWordsCompleted = tsWordsCompleted stats + 1
                    , tsCorrectWords = if wasCorrect
                        then tsCorrectWords stats + 1
                        else tsCorrectWords stats
                    , tsAccuracy = let total = tsWordsCompleted stats + 1
                                       correct = if wasCorrect
                                           then tsCorrectWords stats + 1
                                           else tsCorrectWords stats
                                   in (fromIntegral correct / fromIntegral total) * 100
                    }
            modify $ \st -> st { asTyping = Just ts { typStats = newStats } }
            advanceTypingWord

-- | Skip current word
skipTypingWord :: EventM Name AppState ()
skipTypingWord = updateTypingStatsAndAdvance False

-- | Advance to next typing word
advanceTypingWord :: EventM Name AppState ()
advanceTypingWord = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> do
            let newIdx = typCurrentIndex ts + 1
            if newIdx >= length (typPrompts ts)
                then endTypingPractice
                else modify $ \st -> st
                    { asTyping = Just ts
                        { typCurrentIndex = newIdx
                        , typTypedJamo = []
                        , typCharStatuses = []
                        , typStartTime = Nothing
                        , typLastKeyCorrect = Nothing
                        }
                    }

-- | Toggle hints display
toggleHints :: EventM Name AppState ()
toggleHints = do
    s <- get
    case asTyping s of
        Nothing -> pure ()
        Just ts -> modify $ \st -> st
            { asTyping = Just ts { typShowHints = not (typShowHints ts) }
            }

-- | End typing practice and return to level selector
endTypingPractice :: EventM Name AppState ()
endTypingPractice = do
    s <- get
    case asTyping s of
        Nothing -> modify $ \st -> st { asScreen = MainMenuScreen }
        Just ts -> do
            utcNow <- liftIO getCurrentTime
            let now = utcToLocalTime utc utcNow
            let stats = typStats ts
                levelNum = tlNumber (typLevel ts)
                accuracy = tsAccuracy stats
                completedEnough = tsWordsCompleted stats >= 5  -- Minimum words to count
                accuracyPassed = accuracy >= 80.0
                shouldMarkComplete = completedEnough && accuracyPassed

            -- Mark level as completed if criteria met
            when shouldMarkComplete $ do
                liftIO $ runJsonRepository $ markLevelCompleted levelNum
                -- Update local progress
                let oldProgress = asTypingProgress s
                    newProgress = oldProgress
                        { tpCompletedLevels = Set.insert levelNum (tpCompletedLevels oldProgress)
                        }
                modify $ \st -> st { asTypingProgress = newProgress }

            -- Log activity so typing sessions count toward the streak
            when completedEnough $ do
                let elapsedSeconds = case typSessionStart ts of
                        Nothing    -> 0 :: Double
                        Just start -> realToFrac (diffUTCTime utcNow start)
                    wpm = if elapsedSeconds > 0
                            then round ((fromIntegral (tsWordsCompleted stats) / elapsedSeconds) * 60 :: Double)
                            else (0 :: Int)
                    performance = Performance
                        { perfAccuracy  = Percentage accuracy
                        , perfTimeSpent = round elapsedSeconds
                        , perfWpm       = if wpm > 0 then Just wpm else Nothing
                        }
                    activity = ActivityEntry
                        { actDate         = now
                        , actExerciseType = Typing
                        , actVocabularyId = Nothing
                        , actPerformance  = performance
                        , actSuccess      = shouldMarkComplete
                        , actNotes        = Just (tlName (typLevel ts))
                        }
                liftIO $ runJsonRepository $ logActivity activity

            let completionNote = if shouldMarkComplete then " ★ Level complete!" else ""
                msg = "Session complete! "
                    <> T.pack (show $ tsCorrectWords stats)
                    <> "/"
                    <> T.pack (show $ tsWordsCompleted stats)
                    <> " words | Accuracy: "
                    <> T.pack (show (round accuracy :: Int))
                    <> "%"
                    <> completionNote

            -- Return to level selector (not main menu)
            modify $ \st -> st
                { asScreen = TypingLevelSelectScreen
                , asTyping = Just ts
                    { typPrompts = []
                    , typCurrentIndex = 0
                    , typTypedJamo = []
                    , typCharStatuses = []
                    }
                , asMessage = Just msg
                }

-- ---------------------------------------------------------------------------
-- Story screen (graded stories: generate, read, read again, trend)
-- ---------------------------------------------------------------------------

-- | Open the story screen: load the library and reading log from disk. With
-- no stories yet, kick off generation; otherwise open the newest story and
-- start the reading timer.
startStoryScreen :: BChan AppEvent -> EventM Name AppState ()
startStoryScreen chan = do
    s <- get
    (lib, readings) <- liftIO $ (,) <$> loadStoryLibrary <*> loadStoryReadings
    now <- liftIO $ utcToLocalTime utc <$> getCurrentTime
    let stories = Map.elems (unStoryLibrary lib)
    case stories of
        [] -> do
            put s { asScreen = StoryScreen
                  , asStory = Just initialStoryState
                      { ssLibrary = lib, ssReadings = readings, ssGenerating = True }
                  , asMessage = Nothing }
            generateStory chan
        _  -> do
            let newest = maximumBy (comparing psCreatedAt) stories
            put s { asScreen = StoryScreen
                  , asStory = Just initialStoryState
                      { ssLibrary = lib
                      , ssReadings = readings
                      , ssCurrent = Just newest
                      , ssStartedAt = Just now   -- timer starts on open
                      }
                  , asMessage = Nothing }

-- | Fork an Ollama call that writes a graded story seeded with the learner's
-- known vocabulary. Tokens stream back via LLMToken; completion via
-- LLMStreamDone.
generateStory :: BChan AppEvent -> EventM Name AppState ()
generateStory chan = do
    s <- get
    let settings  = asSettings s
        level     = fromMaybe 1 (settingsKoreanLevel settings)
        persona   = Persona { personaName  = settingsPersonaName  settings
                            , personaStyle = settingsPersonaStyle settings }
        learned   = take 40 $ map korean
            [ c | c <- asVocabCards s, Map.member (vocabId c) (asVocabStates s) ]
        knownWords = if null learned then take 20 (map korean (asVocabCards s)) else learned
        brief     = studentBrief s
        sysPrompt = generateStoryPrompt persona (settingsLanguage settings) level knownWords brief
        cfg       = providerFromSettings settings
    liftIO $ void $ forkIO $ do
        result <- cpStream cfg sysPrompt
            [OllamaMessage { role = "user", content = "[Begin story]" }]
            (\tok -> writeBChan chan (LLMToken tok))
        case result of
            Left err   -> writeBChan chan (LLMStreamError err)
            Right full -> writeBChan chan (LLMStreamDone full)

-- | Log the in-flight reading (if the timer is running): append a
-- ReadingRecord to the per-story log (persisted) and a Reading activity.
finishCurrentReading :: EventM Name AppState ()
finishCurrentReading = do
    s <- get
    now <- liftIO $ utcToLocalTime utc <$> getCurrentTime
    case asStory s of
        Just st
            | Just startedAt <- ssStartedAt st
            , Just story    <- ssCurrent st -> do
                let record   = finishReading (psStoryId story) startedAt now (psText story)
                    readings' = recordReading record (ssReadings st)
                liftIO $ saveStoryReadings readings'
                liftIO $ runJsonRepository $ logActivity
                    (readingActivityEntry now (rrDurationSecs record) (rrCharCount record))
                modify $ \s' -> s' { asStory = fmap
                    (\st' -> st' { ssReadings = readings', ssStartedAt = Nothing })
                    (asStory s') }
            | otherwise -> pure ()
        Nothing -> pure ()

-- | Handle events on the story screen.
handleStoryEvent :: BChan AppEvent -> BrickEvent Name AppEvent -> EventM Name AppState ()
-- Async generation events
handleStoryEvent _ (AppEvent (LLMToken tok)) = modify $ \s -> case asStory s of
    Just st | ssGenerating st -> s { asStory = Just st { ssPartial = ssPartial st <> tok } }
    _ -> s
handleStoryEvent _ (AppEvent (LLMStreamDone full)) = do
    s <- get
    now <- liftIO $ utcToLocalTime utc <$> getCurrentTime
    case asStory s of
        Nothing -> pure ()
        Just st -> do
            let sid   = StoryId $ "story-" <> T.pack (formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now)
                story = PersistedStory { psStoryId = sid, psText = full, psCreatedAt = now }
                lib'  = saveStory story (ssLibrary st)
            liftIO $ saveStoryLibrary lib'
            modify $ \s' -> s' { asStory = fmap (\st' -> st'
                { ssLibrary = lib'
                , ssCurrent = Just story
                , ssStartedAt = Just now   -- timer starts when the story opens
                , ssGenerating = False
                , ssPartial = ""
                , ssScroll = 0
                , ssError = Nothing
                , ssCursor = 0             -- reset the unknown-word cursor
                }) (asStory s') }
handleStoryEvent _ (AppEvent (LLMStreamError err)) = modify $ \s -> case asStory s of
    Just st -> s { asStory = Just st { ssGenerating = False, ssError = Just err } }
    Nothing -> s
-- Keys
handleStoryEvent chan (VtyEvent (V.EvKey V.KEsc [])) = do
    finishCurrentReading   -- log the reading on exit
    modify $ \s -> s { asScreen = MainMenuScreen, asStory = Nothing }
handleStoryEvent chan (VtyEvent (V.EvKey V.KEnter [])) = readAgainStory
handleStoryEvent _    (VtyEvent (V.EvKey (V.KChar 'r') [])) = readAgainStory
handleStoryEvent chan (VtyEvent (V.EvKey (V.KChar 'g') [])) = do
    modify $ \s -> s { asStory = fmap (\st -> st
        { ssGenerating = True, ssPartial = "", ssError = Nothing }) (asStory s) }
    generateStory chan
handleStoryEvent _ (VtyEvent (V.EvKey (V.KChar 'j') [])) = scrollStory 1
handleStoryEvent _ (VtyEvent (V.EvKey V.KDown []))       = scrollStory 1
handleStoryEvent _ (VtyEvent (V.EvKey (V.KChar 'k') [])) = scrollStory (-1)
handleStoryEvent _ (VtyEvent (V.EvKey V.KUp []))         = scrollStory (-1)
-- OUT-35: cycle the unknown-word cursor, then open KRDICT pre-filled.
handleStoryEvent _ (VtyEvent (V.EvKey (V.KChar 'n') [])) = moveStoryCursor 1
handleStoryEvent _ (VtyEvent (V.EvKey (V.KChar 'p') [])) = moveStoryCursor (-1)
handleStoryEvent chan (VtyEvent (V.EvKey (V.KChar ' ') [])) = openStoryWordLookup chan
-- OUT-35/listening: speak the whole story.
handleStoryEvent chan (VtyEvent (V.EvKey (V.KChar 's') [])) = do
    s <- get
    case asStory s of
        Just st | Just story <- ssCurrent st -> speakText chan (psText story)
        _ -> pure ()
handleStoryEvent _ _ = pure ()

-- | "Read again": log the reading that just finished, then restart the
-- timer on the same story.
readAgainStory :: EventM Name AppState ()
readAgainStory = do
    finishCurrentReading
    s <- get
    now <- liftIO $ utcToLocalTime utc <$> getCurrentTime
    case asStory s of
        Just st | isJust (ssCurrent st) ->
            modify $ \s' -> s' { asStory = fmap (\st' -> st'
                { ssStartedAt = Just now, ssScroll = 0 }) (asStory s') }
        _ -> pure ()

scrollStory :: Int -> EventM Name AppState ()
scrollStory n = modify $ \s -> s { asStory = fmap (\st -> st
    { ssScroll = max 0 (ssScroll st + n) }) (asStory s) }

-- | Unknown-word headwords of the current story, in reading order.
storyUnknownWords :: AppState -> [Text]
storyUnknownWords s = case asStory s of
    Just st | Just story <- ssCurrent st ->
        let knownSet = Set.fromList (map korean (asVocabCards s))
        in unknownWords (segmentStory knownSet (psText story))
    _ -> []

-- | Move the unknown-word cursor (clamped to the list).
moveStoryCursor :: Int -> EventM Name AppState ()
moveStoryCursor delta = modify $ \s -> case asStory s of
    Just st ->
        let ws = storyUnknownWords s
            n  = length ws
            cur = ssCursor st
            clamped
                | n == 0    = 0
                | otherwise = max 0 (min (n - 1) (cur + delta))
        in s { asStory = Just st { ssCursor = clamped } }
    Nothing -> s

-- | Open the KRDICT lookup screen pre-filled with the word under the
-- story cursor, carrying the story sentence so the saved card gets it as an
-- example sentence (OUT-35: discover -> save -> review).
openStoryWordLookup :: BChan AppEvent -> EventM Name AppState ()
openStoryWordLookup chan = do
    s <- get
    case asStory s of
        Just st | Just story <- ssCurrent st -> do
            let ws   = storyUnknownWords s
                idx  = max 0 (min (ssCursor st) (length ws - 1))
            case lookup idx (zip [0 ..] ws) of
                Nothing -> pure ()
                Just w -> do
                    let sentence = storySentenceFor (psText story) w
                        lk = initialLookupState
                            { lkInput         = decomposeKorean w
                            , lkStorySentence = sentence
                            }
                    modify $ \st' -> st'
                        { asScreen = LookupScreen
                        , asLookup = Just lk
                        }
                    submitLookupQuery chan lk
        _ -> pure ()

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Map a TOPIK level integer (1-6) to TOPIK_Level, defaulting to One.
intToLevel :: Int -> TOPIK_Level
intToLevel 2 = Two
intToLevel 3 = Three
intToLevel 4 = Four
intToLevel 5 = Five
intToLevel 6 = Six
intToLevel _ = One

