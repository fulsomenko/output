{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Output.TUI.Types
    ( -- * Widget Names
      Name(..)
      -- * Screens
    , Screen(..)
      -- * Drill State
    , DrillState(..)
    , DrillMode(..)
    , exerciseTypeToDrillMode
    , initialDrillState
      -- * Typing State
    , TypingState(..)
    , TypingStats(..)
    , LevelSelectMode(..)
    , initialTypingState
    , emptyTypingStats
      -- * Session Stats
    , SessionStats(..)
    , emptySessionStats
      -- * LLM Chat
    , InputMode(..)
    , LLMMessage(..)
    , LLMChatState(..)
    , initialLLMChatState
      -- * Persona Edit
    , PersonaEditField(..)
      -- * Goal Edit
    , GoalEditField(..)
      -- * Dictionary Lookup
    , LookupStatus(..)
    , LookupState(..)
    , initialLookupState
    , lookupQuery
    , lookupResults
    , applyJamo
    , popJamo
    , submitLookup
    , retargetLookup
    , applyLookupOutcome
    , moveCursor
    , isSavedWord
    , saveHighlighted
      -- * Engine Picker
    , PickerPhase(..)
    , ModelFetchStatus(..)
    , PickerState(..)
    , initialPickerState
    , moveEngineCursor
    , beginFetchModels
    , applyModelFetch
    , moveModelCursor
    , pickModel
    , applyLoadedDetection
    , isLoadedEngine
      -- * Word Definition View
    , WordDefStatus(..)
    , WordDefState(..)
    , initialWordDefState
    , applyWordDefOutcome
    , wordDefSenses
    , moveDefCursor
    , saveDefHighlighted
      -- * Story Screen
    , StoryState(..)
    , initialStoryState
      -- * Application State
    , AppState(..)
    , AppEvent(..)
    , initialAppState
      -- * Attribute Names
    , titleAttr
    , menuAttr
    , menuSelectedAttr
    , promptAttr
    , inputAttr
    , correctAttr
    , incorrectAttr
    , hintAttr
    , statsAttr
    , keyboardAttr
    , keyHighlightAttr
    , keyDisabledAttr
    , aiAttr
    ) where

import Data.Text (Text)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Time (UTCTime, LocalTime)
import Brick (AttrName, attrName)
import GHC.Generics (Generic)

import Output.Domain.Types
import Output.Domain.Activity (ActivityEntry)
import Output.Domain.Exercise (ExercisePrompt)
import Output.Domain.Jamo (Jamo, composeJamoSequence, decomposeKorean)
import Output.Domain.TypingLevel (TypingLevel)
import Output.Domain.TypingWord (TypingWord)
import Output.Domain.TypingExercise (TypingExerciseType, TypingPrompt, CharStatus)
import Output.Domain.Settings (AppSettings, defaultSettings)
import Output.Domain.Reading (StoryReadings, emptyReadings)
import Output.Domain.StorySession (StoryLibrary, PersistedStory (..), emptyStoryLibrary)
import Output.Domain.DailySession (SessionProgress)
import Output.Dict.Krdict
    ( KrdictWord (..)
    , KrdictSense (..)
    , displayWordEntry
    , orderedSenses
    )
import Output.LLM.Agent (AgentTask(..))
import Output.LLM.Persona (Persona)
import Output.LLM.Extractor (ExtractedWord)
import Output.LLM.Grader (Verdict)
import Output.LLM.Engine (Engine (..))
import Output.TUI.Menu (MenuCursor (..), initialMenuCursor)
import Output.Domain.StudentProfile (StudentProfile)

-- | Widget names for focus management
data Name
    = MenuList
    | ExerciseInput
    | ProgressView
    | HelpView
    | TypingInput
    | KeyboardView
    | LevelSelector
    | ChatHistoryViewport
    | LookupViewport
    | VocabularyViewport
    | VocabWordViewport
    | StoryViewport
    deriving (Show, Eq, Ord)

-- | Application screens
data Screen
    = MainMenuScreen
    | DrillScreen
    | TypingPracticeScreen
    | TypingLevelSelectScreen
    | ProgressScreen
    | StatsScreen
    | DayDetailScreen
    | HelpScreen
    | QuitConfirmScreen
    | LLMChatScreen
    | SettingsScreen
    | PersonaScreen
    | LookupScreen
    | VocabularyScreen
    | VocabWordScreen
    | StoryScreen
    | OnboardingScreen
    | EnginePickerScreen
    deriving (Show, Eq)

-- | Mode of the drill exercise
data DrillMode
    = WritingMode       -- User types Korean translation
    | ReadingMode       -- User sees Korean, self-grades understanding
    | TypingMode        -- User types Korean with real-time feedback
    | DefinitionRecallMode  -- User types the headword from its Korean definition
    deriving (Show, Eq, Generic)

-- | Map an exercise type to the drill mode that renders/grades it. Used by
-- the Today's Session screen, whose plan mixes exercise types round-robin.
exerciseTypeToDrillMode :: ExerciseType -> DrillMode
exerciseTypeToDrillMode Reading          = ReadingMode
exerciseTypeToDrillMode Writing          = WritingMode
exerciseTypeToDrillMode Typing           = TypingMode
exerciseTypeToDrillMode DefinitionRecall = DefinitionRecallMode

-- | State for an active drill session
data DrillState = DrillState
    { dsExercises :: [ExercisePrompt]    -- All exercises in the session
    , dsCurrentIndex :: Int               -- Current exercise index
    , dsUserInput :: Text                 -- Current user input
    , dsShowResult :: Maybe Bool          -- Nothing = not answered, Just = show result
    , dsCorrectCount :: Int               -- Running correct count
    , dsTotalCount :: Int                 -- Running total count
    , dsMode :: DrillMode                 -- Current drill mode
    , dsRevealAnswer :: Bool              -- For reading mode: reveal answer
    , dsCardStartTime :: Maybe UTCTime   -- When current card was shown (for time tracking)
    , dsVerdict :: Maybe Verdict         -- LLM grading verdict (writing/definition-recall 'g')
    } deriving (Show, Eq, Generic)

-- | Create initial drill state
initialDrillState :: DrillMode -> [ExercisePrompt] -> DrillState
initialDrillState mode exercises = DrillState
    { dsExercises = exercises
    , dsCurrentIndex = 0
    , dsUserInput = ""
    , dsShowResult = Nothing
    , dsCorrectCount = 0
    , dsTotalCount = 0
    , dsMode = mode
    , dsRevealAnswer = False
    , dsCardStartTime = Nothing
    , dsVerdict = Nothing
    }

-- | Statistics for typing practice
data TypingStats = TypingStats
    { tsWPM :: Double              -- Words per minute
    , tsAccuracy :: Double         -- Accuracy percentage
    , tsStreak :: Int              -- Current correct streak
    , tsErrorMap :: Map Jamo Int   -- Error count per jamo
    , tsWordsCompleted :: Int      -- Total words completed
    , tsCorrectWords :: Int        -- Words typed correctly
    } deriving (Show, Eq, Generic)

-- | Empty typing stats
emptyTypingStats :: TypingStats
emptyTypingStats = TypingStats
    { tsWPM = 0
    , tsAccuracy = 100
    , tsStreak = 0
    , tsErrorMap = Map.empty
    , tsWordsCompleted = 0
    , tsCorrectWords = 0
    }

-- | Mode for level selection UI
data LevelSelectMode
    = TopLevelSelect      -- Viewing main levels (Level 1, 2, 3...)
    | SubLevelSelect Int  -- Viewing sub-levels of a parent level
    deriving (Show, Eq, Generic)

-- | State for typing practice mode
data TypingState = TypingState
    { typLevel :: TypingLevel               -- Current level
    , typExerciseType :: TypingExerciseType -- Type of exercise
    , typPrompts :: [TypingPrompt]          -- All prompts for session
    , typCurrentIndex :: Int                -- Current prompt index
    , typTypedJamo :: [Jamo]                -- Current input as jamo
    , typCharStatuses :: [CharStatus]       -- Per-character feedback
    , typStartTime :: Maybe UTCTime         -- When current word started
    , typStats :: TypingStats               -- Session statistics
    , typShowHints :: Bool                  -- Whether to show hints
    , typLastKeyCorrect :: Maybe Bool       -- Result of last keypress
    , typWords :: [TypingWord]              -- Available words for this level
    , typSelectedLevel :: Int               -- Level selection (for level select screen)
    , typLevelSelectMode :: LevelSelectMode -- Top-level or sub-level view
    , typSelectedIndex :: Int               -- Index in current level list
    , typSessionStart :: Maybe UTCTime      -- When this typing session began (for WPM/time)
    } deriving (Show, Eq, Generic)

-- | Create initial typing state
initialTypingState :: TypingLevel -> TypingExerciseType -> [TypingPrompt] -> [TypingWord] -> TypingState
initialTypingState level exType prompts twWords = TypingState
    { typLevel = level
    , typExerciseType = exType
    , typPrompts = prompts
    , typCurrentIndex = 0
    , typTypedJamo = []
    , typCharStatuses = []
    , typStartTime = Nothing
    , typStats = emptyTypingStats
    , typShowHints = True
    , typLastKeyCorrect = Nothing
    , typWords = twWords
    , typSelectedLevel = 1
    , typLevelSelectMode = TopLevelSelect
    , typSelectedIndex = 0
    , typSessionStart = Nothing
    }

-- | Session statistics for today's practice
data SessionStats = SessionStats
    { ssCardsReviewed :: Int      -- Cards reviewed this session
    , ssCorrectCount :: Int       -- Correct answers this session
    , ssNewCardsLearned :: Int    -- New cards encountered this session
    , ssSessionStart :: LocalTime -- When this session started
    } deriving (Show, Eq, Generic)

-- | Empty session stats (for new session)
emptySessionStats :: LocalTime -> SessionStats
emptySessionStats now = SessionStats
    { ssCardsReviewed = 0
    , ssCorrectCount = 0
    , ssNewCardsLearned = 0
    , ssSessionStart = now
    }

-- | A single message in an LLM conversation.
data LLMMessage = LLMMessage
    { llmRole      :: Text
    , llmContent   :: Text
    , llmIsSpoken  :: Bool  -- True = AI requested spoken/listening practice
    } deriving (Show, Eq, Generic)

-- | State for an active LLM chat session.
data LLMChatState = LLMChatState
    { llmTask         :: AgentTask
    , llmPersona      :: Persona
    , llmMessages     :: [LLMMessage]
    , llmInput        :: Text
    , llmWaiting      :: Bool         -- True while waiting for Ollama
    , llmPartial      :: Maybe Text   -- Nothing = pre-stream; Just t = streaming in progress
    , llmError        :: Maybe Text   -- Last error from Ollama, if any
    , llmInputMode    :: InputMode    -- Normal (navigate) or Insert (type)
    , llmShowKeyboard :: Bool         -- Whether to show the keyboard reference
    } deriving (Show, Eq, Generic)

initialLLMChatState :: AgentTask -> Persona -> LLMChatState
initialLLMChatState task persona = LLMChatState
    { llmTask         = task
    , llmPersona      = persona
    , llmMessages     = []
    , llmInput        = ""
    , llmWaiting      = True    -- AI sends the opening message immediately
    , llmPartial      = Nothing
    , llmError        = Nothing
    , llmInputMode    = NormalMode
    , llmShowKeyboard = True
    }

-- | Vim-style input mode for the chat screen.
data InputMode = NormalMode | InsertMode
    deriving (Show, Eq, Generic)

-- | Which persona field is being edited on the persona screen.
data PersonaEditField = PersonaEditName | PersonaEditStyle
    deriving (Show, Eq)

-- | Which part of the daily goal is being edited on the settings screen.
data GoalEditField = GoalEditReviews | GoalEditMinutes
    deriving (Show, Eq)

-- | Status of the dictionary lookup screen.
data LookupStatus
    = LookupIdle                      -- No lookup run yet
    | LookupLoading                   -- Request in flight
    | LookupResults [KrdictWord]      -- Fetched word entries
    | LookupError Text                -- Failure message
    deriving (Show, Eq)

-- | Live state of the dictionary lookup screen.
--
-- Two input modes, mirroring the chat screen: InsertMode types the query in
-- two-beolsik; NormalMode browses the results (j/k or the arrows move the
-- cursor, Space or Enter saves the highlighted word). 'lkSaved' tracks the
-- headwords saved this session so the UI can badge them as saved.
data LookupState = LookupState
    { lkInput       :: [Jamo]           -- ^ Jamo typed so far (two-beolsik order)
    , lkStatus      :: LookupStatus
    , lkNote        :: Maybe Text       -- ^ Feedback note (e.g. a save result)
    , lkMode        :: InputMode        -- ^ InsertMode = typing query; NormalMode = browsing
    , lkCursor      :: Int              -- ^ 0-based index of the highlighted result
    , lkSaved       :: [Text]           -- ^ Headwords saved this session (drives the badge)
    , lkSuggestions :: [Text]           -- ^ "Did you mean" words when a lookup finds nothing
    , lkStorySentence :: Maybe Text     -- ^ story sentence attached to saved
                                        --   cards when the lookup was opened
                                        --   from the story screen (OUT-35)
    } deriving (Show, Eq)

-- | Fresh lookup state: empty input, ready to type.
initialLookupState :: LookupState
initialLookupState = LookupState
    { lkInput       = []
    , lkStatus      = LookupIdle
    , lkNote        = Nothing
    , lkMode        = InsertMode
    , lkCursor      = 0
    , lkSaved       = []
    , lkSuggestions = []
    , lkStorySentence = Nothing
    }

-- | The currently typed word, composed in real time from the jamo.
lookupQuery :: LookupState -> Text
lookupQuery = composeJamoSequence . lkInput

-- | The words currently on screen (empty unless the status holds a result set).
lookupResults :: LookupState -> [KrdictWord]
lookupResults s = case lkStatus s of
    LookupResults w -> w
    _               -> []

-- | Append one jamo to the input.
applyJamo :: LookupState -> Jamo -> LookupState
applyJamo s j = s { lkInput = lkInput s ++ [j] }

-- | Remove the last jamo from the input (no-op when empty).
popJamo :: LookupState -> LookupState
popJamo s
    | null (lkInput s)  = s
    | otherwise         = s { lkInput = init (lkInput s) }

-- | Enter is pressed while typing: reset to loading, drop any stale note and
-- start selection over for the next result set.
submitLookup :: LookupState -> LookupState
submitLookup s = s
    { lkStatus      = LookupLoading
    , lkNote        = Nothing
    , lkCursor      = 0
    , lkSaved       = []
    , lkSuggestions = []
    }

-- | Replace the input with `target` (decomposed back into jamo) and reset the
-- per-lookup transient fields, so a caller can re-submit the lookup for that
-- word. Used to adopt a "did you mean" suggestion.
retargetLookup :: Text -> LookupState -> LookupState
retargetLookup target s = s
    { lkInput       = decomposeKorean target
    , lkStatus      = LookupIdle
    , lkNote        = Nothing
    , lkMode        = InsertMode
    , lkCursor      = 0
    , lkSaved       = []
    , lkSuggestions = []
    , lkStorySentence = Nothing
    }

-- | Apply a finished lookup outcome, switching to NormalMode so the user can
-- browse and save the results (or read the error / suggestion).
applyLookupOutcome :: Either Text [KrdictWord] -> LookupState -> LookupState
applyLookupOutcome (Right wds) s =
    s { lkStatus = LookupResults wds, lkNote = Nothing, lkMode = NormalMode, lkCursor = 0, lkSaved = [] }
applyLookupOutcome (Left err)   s =
    s { lkStatus = LookupError err,   lkNote = Nothing, lkMode = NormalMode, lkCursor = 0, lkSaved = [] }

-- | Move the highlight by 'delta' (pass +1 for j / down, -1 for k / up),
-- clamped to the visible results. A no-op when there is no result set.
moveCursor :: Int -> LookupState -> LookupState
moveCursor delta s
    | null rs   = s
    | otherwise = s { lkCursor = clamp 0 (n - 1) (lkCursor s + delta) }
  where
    rs    = lookupResults s
    n     = length rs
    clamp lo hi x = max lo (min hi x)

-- | Whether a result's headword was already saved this session (drives the badge).
isSavedWord :: LookupState -> KrdictWord -> Bool
isSavedWord s w = kwWord w `elem` lkSaved s

-- | Record the highlighted word as saved and advance the cursor to the next
-- result (clamped at the end). Returns the saved word so the caller can
-- persist it. A no-op when there is no result set.
saveHighlighted :: LookupState -> (LookupState, Maybe KrdictWord)
saveHighlighted s
    | null rs   = (s, Nothing)
    | otherwise =
        let i      = max 0 (min (n - 1) (lkCursor s))
            w      = rs !! i
            saved' = if kwWord w `elem` lkSaved s
                         then lkSaved s
                         else lkSaved s ++ [kwWord w]
        in ( s { lkSaved  = saved'
              , lkCursor = min (n - 1) (i + 1)
              }
           , Just w
           )
  where
    rs = lookupResults s
    n  = length rs

-- | Which pane of the engine/model picker is active.
data PickerPhase
    = PickerEngines            -- ^ Browsing the engine registry
    | PickerFetchingModels     -- ^ Model fetch in flight for the selected engine
    | PickerModels             -- ^ Browsing the selected engine's models
    deriving (Show, Eq)

-- | Result of fetching the selected engine's model list.
data ModelFetchStatus
    = ModelFetchIdle           -- ^ Nothing fetched yet
    | ModelFetchLoading        -- ^ Request in flight
    | ModelFetchOk [Text]      -- ^ Models the engine serves
    | ModelFetchError Text     -- ^ Engine offline / fetch failed
    deriving (Show, Eq)

-- | Live state of the engine/model picker: the engine registry, the highlighted
-- engine, the selected engine, and its model list (loading / ready / offline).
-- The TUI screen is thin IO over these pure transitions.
data PickerState = PickerState
    { pkEngines        :: [Engine]         -- ^ Engine registry
    , pkPhase          :: PickerPhase
    , pkEngineCursor   :: Int              -- ^ 0-based highlighted engine
    , pkSelectedEngine :: Maybe Engine     -- ^ Engine whose models are shown
    , pkModelStatus    :: ModelFetchStatus
    , pkModelCursor    :: Int              -- ^ 0-based highlighted model
    , pkLoaded         :: Maybe (Engine, Text)  -- ^ Detected currently-loaded engine + its first model
    } deriving (Show, Eq)

-- | Fresh picker state: engine registry loaded, nothing selected.
initialPickerState :: [Engine] -> PickerState
initialPickerState engines = PickerState
    { pkEngines        = engines
    , pkPhase          = PickerEngines
    , pkEngineCursor   = 0
    , pkSelectedEngine = Nothing
    , pkModelStatus    = ModelFetchIdle
    , pkModelCursor    = 0
    , pkLoaded         = Nothing
    }

-- | Move the engine highlight by 'delta' (j/down = +1, k/up = -1), clamped to
-- the registry. A no-op when the registry is empty.
moveEngineCursor :: Int -> PickerState -> PickerState
moveEngineCursor delta s
    | null (pkEngines s) = s
    | otherwise          = s { pkEngineCursor = clampCursor (length (pkEngines s)) (pkEngineCursor s + delta) }

-- | Enter on an engine: select it and start fetching its models. A no-op when
-- the registry is empty.
beginFetchModels :: PickerState -> PickerState
beginFetchModels s = case elemAt (pkEngineCursor s) (pkEngines s) of
    Nothing -> s
    Just e  -> s { pkPhase          = PickerFetchingModels
                 , pkSelectedEngine = Just e
                 , pkModelStatus    = ModelFetchLoading
                 , pkModelCursor    = 0
                 }

-- | Apply a finished model fetch, switching to the model phase either way
-- (models on success, an error message when the engine is offline).
applyModelFetch :: Either Text [Text] -> PickerState -> PickerState
applyModelFetch (Right ms) s =
    s { pkModelStatus = ModelFetchOk ms,     pkPhase = PickerModels, pkModelCursor = 0 }
applyModelFetch (Left err)  s =
    s { pkModelStatus = ModelFetchError err, pkPhase = PickerModels, pkModelCursor = 0 }

-- | Move the model highlight by 'delta', clamped to the fetched models. A
-- no-op when no models are loaded.
moveModelCursor :: Int -> PickerState -> PickerState
moveModelCursor delta s = case pkModelStatus s of
    ModelFetchOk ms | not (null ms) ->
        s { pkModelCursor = clampCursor (length ms) (pkModelCursor s + delta) }
    _ -> s

-- | The highlighted engine+model when a model is selected — what the caller
-- persists as the new target. 'Nothing' unless models are loaded.
pickModel :: PickerState -> Maybe (Engine, Text)
pickModel s = do
    e  <- pkSelectedEngine s
    ms <- case pkModelStatus s of
            ModelFetchOk ms' | not (null ms') -> Just ms'
            _                                 -> Nothing
    m  <- elemAt (pkModelCursor s) ms
    Just (e, m)

-- | Record the result of loaded-engine detection: which engine (if any) is
-- currently holding the GPU and the first model it serves. 'Nothing' clears it.
applyLoadedDetection :: Maybe (Engine, Text) -> PickerState -> PickerState
applyLoadedDetection loaded s = s { pkLoaded = loaded }

-- | True when the given engine is the one currently loaded, compared by name
-- (the registry's dedup key). Used to mark the loaded engine in the picker.
isLoadedEngine :: Engine -> PickerState -> Bool
isLoadedEngine e s = maybe False (\(le, _) -> engineName le == engineName e) (pkLoaded s)

-- | Safe list indexing ('Nothing' when out of range) — avoids partial '!!'.
elemAt :: Int -> [a] -> Maybe a
elemAt i xs
    | i < 0     = Nothing
    | otherwise = listToMaybe (drop i xs)

-- | Clamp a cursor into [0, n-1].
clampCursor :: Int -> Int -> Int
clampCursor n x = max 0 (min (n - 1) x)

-- | Status of the vocabulary word definition view.
data WordDefStatus
    = WDLoading                 -- Request in flight
    | WDResults [KrdictWord]    -- Fetched word entries
    | WDFailed Text             -- Failure message
    deriving (Show, Eq)

-- | Live state of the vocabulary word definition view: the word being shown,
-- its KRDICT entries, the highlighted definition ('wdsCursor') and the
-- saved definition ('wdsSaved') for this word.
data WordDefState = WordDefState
    { wdsWord   :: Text              -- Korean word being shown
    , wdsStatus :: WordDefStatus
    , wdsCursor :: Int               -- 0-based index of the highlighted definition
    , wdsNote   :: Maybe Text        -- Feedback note (e.g. save result)
    , wdsSaved  :: Maybe WordDefinition -- Saved definition for this word
    } deriving (Show, Eq)

-- | Fresh word-definition state before the fetch result has arrived.
initialWordDefState :: Text -> Maybe WordDefinition -> WordDefState
initialWordDefState word saved = WordDefState
    { wdsWord   = word
    , wdsStatus = WDLoading
    , wdsCursor = 0
    , wdsNote   = Nothing
    , wdsSaved  = saved
    }

-- | Apply a finished fetch of the word-definition.
applyWordDefOutcome :: Either Text [KrdictWord] -> WordDefState -> WordDefState
applyWordDefOutcome (Right wds) s =
    s { wdsStatus = WDResults wds, wdsNote = Nothing, wdsCursor = 0 }
applyWordDefOutcome (Left err)   s =
    s { wdsStatus = WDFailed err,   wdsNote = Nothing }

-- | The definitions shown for this word (saved one first, if present).
wordDefSenses :: WordDefState -> [KrdictSense]
wordDefSenses s = case wdsStatus s of
    WDResults wds -> case displayWordEntry (wdsWord s) (wdsSaved s) wds of
        Just e -> orderedSenses e (wdsSaved s)
        Nothing -> []
    _ -> []

-- | Move the definition highlight by 'delta' (clamped). A no-op when there
-- are no definitions.
moveDefCursor :: Int -> WordDefState -> WordDefState
moveDefCursor delta s
    | null rs   = s
    | otherwise = s { wdsCursor = clamp 0 (n - 1) (wdsCursor s + delta) }
  where
    rs    = wordDefSenses s
    n     = length rs
    clamp lo hi x = max lo (min hi x)

-- | Record the highlighted definition as the saved one for this word and
-- jump the highlight back to the top (where the saved one now sits).
-- Returns the saved definition so the caller can persist it. A no-op when
-- there are no definitions.
saveDefHighlighted :: WordDefState -> (WordDefState, Maybe WordDefinition)
saveDefHighlighted s
    | null rs   = (s, Nothing)
    | otherwise =
        let entry = case wdsStatus s of
                WDResults wds -> fromMaybe (error "unreachable: no entry") (displayWordEntry (wdsWord s) (wdsSaved s) wds)
                _             -> error "unreachable: no results"
            i     = max 0 (min (n - 1) (wdsCursor s))
            pref  = WordDefinition (kwTargetCode entry) (ksOrder (rs !! i))
        in ( s { wdsSaved  = Just pref
               , wdsCursor = 0
               , wdsNote   = Just "Saved."
               }
           , Just pref
           )
  where
    rs = wordDefSenses s
    n  = length rs

-- | Graded-story reading session: the story library, the reading log, the
-- story currently on screen, and the reading timer (starts on open, stops
-- on exit or "read again").
data StoryState = StoryState
    { ssLibrary    :: StoryLibrary          -- persisted story texts
    , ssReadings   :: StoryReadings         -- per-story reading log
    , ssCurrent    :: Maybe PersistedStory  -- story on screen (Nothing = none yet)
    , ssStartedAt  :: Maybe LocalTime       -- timer start; Nothing = not reading
    , ssScroll     :: Int                   -- viewport scroll offset
    , ssGenerating :: Bool                  -- True while the AI writes a new story
    , ssPartial    :: Text                  -- partial story text while streaming
    , ssError      :: Maybe Text            -- last generation error
    , ssCursor     :: Int                   -- index into the unknown-word list
                                            -- (OUT-35 highlighting)
    } deriving (Show, Eq)

initialStoryState :: StoryState
initialStoryState = StoryState
    { ssLibrary    = emptyStoryLibrary
    , ssReadings   = emptyReadings
    , ssCurrent    = Nothing
    , ssStartedAt  = Nothing
    , ssScroll     = 0
    , ssGenerating = False
    , ssPartial    = ""
    , ssError      = Nothing
    , ssCursor     = 0
    }

-- | Custom events for the application
data AppEvent
    = Tick
    | LLMResponse   (Either Text Text)    -- Async reply from lesson AI (non-streaming, kept for compat)
    | LLMToken      Text                  -- Incremental streaming token from Ollama
    | LLMStreamDone Text                  -- Stream complete; carries full accumulated text
    | LLMStreamError Text                 -- Stream failed; carries error message
    | LLMExtraction [ExtractedWord]       -- Vocabulary extracted from last turn
    | LLMSummary    Text                  -- Session summary from summarization agent
    | KrdictLookupDone (Either Text [KrdictWord])  -- Async dictionary lookup result
    | SpeakDone (Maybe Text)                       -- TTS finished; Just err = failed
    | GradedDone (Either Text Verdict)             -- LLM grading result; Left err = model failed
    | ModelFetchDone (Either Text [Text])          -- Async model-list fetch result for the picker
    | LoadedDetectionDone (Maybe (Engine, Text))   -- Async result: which engine is currently loaded
    deriving (Show, Eq)

-- | Main application state
data AppState = AppState
    { asScreen :: Screen
    , asDrill :: Maybe DrillState
    , asTyping :: Maybe TypingState         -- Typing practice state
    , asMenuCursor :: MenuCursor            -- Grouped-menu cursor (section or item)
    , asVocabCards :: [VocabularyCard]      -- Loaded vocabulary
    , asProgress :: Maybe UserProgress      -- User's progress (legacy)
    , asMessage :: Maybe Text               -- Status message
    , asTypingWords :: [TypingWord]         -- Typing vocabulary words
    , asTypingProgress :: TypingProgress    -- Typing level completion status
    -- SRS-related state
    , asVocabStates :: Map VocabularyId VocabularyState  -- Live SRS states
    , asDueCards :: [VocabularyId]          -- Cards due for review
    , asSessionStats :: Maybe SessionStats  -- Today's session stats
    , asAboutToForget :: [VocabularyId]     -- Due cards the last session did not cover
    , asMasteredAtSessionStart :: Int       -- Mastered-word count when the current drill session began (rank milestone)
    , asDailyStreak :: Int                  -- Current streak in days
    , asStreakGrace :: Bool                 -- Streak survived a single missed day
    , asActivities :: [ActivityEntry]       -- Full activity log
    , asStatsSelectedDay :: Int             -- Selected day index in stats screen
    , asVocabCursor :: Int                  -- Selected index in the vocabulary screen
    -- LLM / AI lessons
    , asLLMChat       :: Maybe LLMChatState             -- Active AI lesson chat
    , asSettings      :: AppSettings                    -- Language, level, Ollama config
    , asPersonaEdit   :: Maybe (PersonaEditField, Text) -- Active persona field edit
    , asGoalEdit      :: Maybe (GoalEditField, Text)    -- Active daily-goal field edit
    , asStudentProfile :: Maybe StudentProfile          -- Cumulative student brief
    , asLookup :: Maybe LookupState                      -- Active dictionary lookup session
    , asVocabWord :: Maybe WordDefState                  -- Active vocabulary word-definition view
    , asWordDefs :: Map Text WordDefinition              -- Saved definitions per word
    , asStory :: Maybe StoryState                        -- Active graded-story reading session
    , asDailySession :: Maybe SessionProgress            -- Daily goal + progress (persists)
    , asPicker       :: Maybe PickerState                -- Active engine/model picker session
    } deriving (Show, Eq)

-- | Initial application state
initialAppState :: AppState
initialAppState = AppState
    { asScreen = MainMenuScreen
    , asDrill = Nothing
    , asTyping = Nothing
    , asMenuCursor = initialMenuCursor
    , asVocabCards = []
    , asProgress = Nothing
    , asMessage = Nothing
    , asTypingWords = []
    , asTypingProgress = emptyTypingProgress
    -- SRS defaults
    , asVocabStates = Map.empty
    , asDueCards = []
    , asSessionStats = Nothing
    , asAboutToForget = []
    , asMasteredAtSessionStart = 0
    , asDailySession = Nothing
    , asDailyStreak = 0
    , asStreakGrace = False
    , asActivities = []
    , asStatsSelectedDay = 0
    , asVocabCursor = 0
    -- LLM defaults
    , asLLMChat        = Nothing
    , asSettings       = defaultSettings
    , asPersonaEdit    = Nothing
    , asGoalEdit       = Nothing
    , asStudentProfile = Nothing
    , asLookup         = Nothing
    , asVocabWord      = Nothing
    , asWordDefs       = Map.empty
    , asStory          = Nothing
    , asPicker         = Nothing
    }

-- | Attribute names for styling
titleAttr :: AttrName
titleAttr = attrName "title"

menuAttr :: AttrName
menuAttr = attrName "menu"

menuSelectedAttr :: AttrName
menuSelectedAttr = attrName "menuSelected"

promptAttr :: AttrName
promptAttr = attrName "prompt"

inputAttr :: AttrName
inputAttr = attrName "input"

correctAttr :: AttrName
correctAttr = attrName "correct"

incorrectAttr :: AttrName
incorrectAttr = attrName "incorrect"

hintAttr :: AttrName
hintAttr = attrName "hint"

statsAttr :: AttrName
statsAttr = attrName "stats"

keyboardAttr :: AttrName
keyboardAttr = attrName "keyboard"

keyHighlightAttr :: AttrName
keyHighlightAttr = attrName "keyHighlight"

keyDisabledAttr :: AttrName
keyDisabledAttr = attrName "keyDisabled"

aiAttr :: AttrName
aiAttr = attrName "ai"
