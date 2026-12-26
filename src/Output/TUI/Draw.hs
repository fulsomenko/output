{-# LANGUAGE OverloadedStrings #-}

module Output.TUI.Draw
    ( drawUI
    ) where

import Brick
import Brick.Widgets.Border
import Brick.Widgets.Border.Style
import Brick.Widgets.Center
import qualified Data.Text as T
import Data.Text (Text)
import Data.List (sortBy, nub, intersperse)
import Data.Maybe (catMaybes)
import Data.Time (localDay)
import Data.Time.Calendar (Day, diffDays, fromGregorian)
import Data.Time.Format (formatTime, defaultTimeLocale)

import Output.TUI.Types
import Output.TUI.Menu
    ( MenuAction (..)
    , MenuCursor (..)
    , menuSections
    , sectionName
    , sectionNameAt
    , sectionItemsAt
    )
import Output.TUI.Onboarding (onboardingHints)
import Output.Algorithm.SessionPlan (defaultNewCardCap)
import Output.Dict.Krdict (KrdictSense(..), KrdictTranslation(..), KrdictWord(..), englishTranslation, displayWordEntry, orderedSenses)
import Output.Domain.Exercise (ExercisePrompt(..))
import Output.Domain.Pronunciation (pronunciationTable, annotatePronunciation)
import Output.Domain.Heatmap (heatmapGrid, heatmapIntensity)
import Output.Domain.Ranks (rankProgress, RankProgress(..), journeyNext, JourneyNext(..))
import Output.Domain.Reading (readingsFor, readingTrend)
import Output.Domain.StorySession (trendLine, PersistedStory (..))
import Output.LLM.Grader (Verdict(..), verdictKindText)
import Output.Domain.StoryHighlight (StorySegment (..), segmentStory)
import Output.Domain.DailySession (SessionProgress (..), SessionGoal (..), goalReached, menuBanner)
import Output.Domain.TypingLevel (levelName)
import Output.Domain.Types (TypingProgress(..), VocabularyCard(..), VocabularyState(..), WordDefinition(..), MasteryLevel(..), ExerciseType(..), TOPIK_Level(..))
import Output.Domain.Activity (ActivityEntry(..), Performance(..), Percentage(..))
import Output.Domain.Settings (AppSettings(..), showLanguage, ProviderKind (..))
import Output.LLM.Engine (Engine (..))
import Output.LLM.Persona (personaName)
import Output.TUI.Widgets.TypingPractice
import Output.TUI.Widgets.Keyboard (KeyboardState(..), drawKeyboard)
import Output.Domain.Jamo (allConsonants, allVowels)
import qualified Data.Set as Set
import qualified Data.Map as Map

-- | Main draw function
drawUI :: AppState -> [Widget Name]
drawUI s = [ui]
  where
    ui = case asScreen s of
        MainMenuScreen -> drawMainMenu s
        DrillScreen -> case asDrill s of
            Just drill -> drawDrill s drill
            Nothing -> drawMainMenu s
        TypingPracticeScreen -> case asTyping s of
            Just ts -> drawTypingPracticeScreen s ts
            Nothing -> drawMainMenu s
        TypingLevelSelectScreen -> case asTyping s of
            Just ts -> drawLevelSelectScreen s ts (asTypingProgress s)
            Nothing -> drawMainMenu s
        ProgressScreen -> drawProgress s
        StatsScreen -> drawStatsScreen s
        DayDetailScreen -> drawDayDetail s
        HelpScreen -> drawHelp s
        OnboardingScreen -> drawOnboarding s
        QuitConfirmScreen -> drawQuitConfirm
        LLMChatScreen -> case asLLMChat s of
            Just chat -> drawLLMChat s chat
            Nothing   -> drawMainMenu s
        SettingsScreen -> drawSettings s
        PersonaScreen  -> drawPersonaScreen s
        StoryScreen -> case asStory s of
            Just st -> drawStory s st
            Nothing -> drawMainMenu s
        LookupScreen   -> case asLookup s of
            Just lk -> drawLookup s lk
            Nothing -> drawMainMenu s
        VocabularyScreen -> drawVocabularyScreen s
        VocabWordScreen  -> case asVocabWord s of
            Just wd -> drawVocabWordScreen s wd
            Nothing -> drawVocabularyScreen s
        EnginePickerScreen -> case asPicker s of
            Just pk -> drawEnginePicker s pk
            Nothing -> drawSettings s

-- | Shared status bar shown at the bottom of every screen
statusBar :: AppState -> Text -> Widget Name
statusBar s hints = vBox
    [ withBorderStyle unicode hBorder
    , padLeftRight 1 $ hBox
        [ withAttr correctAttr $ txt $ "\10003 " <> T.pack (show $ asDailyStreak s) <> " streak"
            <> (if asStreakGrace s then " (grace used)" else "")
        , txt "  ·  "
        , padRight Max $ withAttr statsAttr $ txt $ T.pack (show dueCount) <> " due"
        , withAttr hintAttr $ txt hints
        ]
    ]
  where
    dueCount = length (asDueCards s)

-- | Draw main menu
drawMainMenu :: AppState -> Widget Name
drawMainMenu s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Output - Korean Learning ") $
    vBox
        [ padAll 1 $ drawMenuItems s
        , padLeftRight 1 $ withAttr hintAttr $ txt (menuBanner (asDailySession s) (asDailyStreak s) (asStreakGrace s))
        , fill ' '
        , case asMessage s of
            Just msg -> padLeftRight 1 $ withAttr hintAttr $ txt msg
            Nothing  -> emptyWidget
        , statusBar s "[↑/↓] Navigate  [Enter] Open/Select  [Esc] Back/Quit"
        ]

-- | Draw the grouped main menu: the section list, or one section's items.
drawMenuItems :: AppState -> Widget Name
drawMenuItems s = case asMenuCursor s of
    CursorSections sel ->
        vBox (zipWith (drawSectionRow sel) [0 :: Int ..] (map sectionName menuSections))
    CursorItem sec item ->
        vBox $
            [ withAttr hintAttr $ txt ("  " <> sectionHeading sec <> "   (Esc: back)") ]
            ++ zipWith (drawMenuItem item) [0 :: Int ..] (map (menuActionLabels s) (sectionItemsAt sec))

-- | Heading shown above a section's items.
sectionHeading :: Int -> Text
sectionHeading sec = maybe "Menu" id (sectionNameAt sec)

drawSectionRow :: Int -> Int -> Text -> Widget Name
drawSectionRow sel idx name
    | sel == idx = withAttr menuSelectedAttr $ hBox [txt " → ", txt name]
    | otherwise  = withAttr menuAttr       $ hBox [txt "   ", txt name]

-- | Label and description for one destination. The three dynamic labels
-- (level, today's session, due cards) are computed from live app state.
menuActionLabels :: AppState -> MenuAction -> (Text, Text)
menuActionLabels s act = case act of
    ActAssessLevel      -> (levelLabel, "Let AI determine your Korean TOPIK level")
    ActConversation     -> ("AI: Conversation", "Practice conversation at your level")
    ActVocabularyLesson -> ("AI: Vocabulary", "AI teaches new vocabulary for your level")
    ActSentences        -> ("AI: Sentences", "AI generates practice sentences")
    ActGrammar          -> ("AI: Grammar", "AI explains a Korean grammar point")
    ActStory            -> ("AI: Story", "AI writes a graded story with words you know")
    ActTodaySession     -> (todayLabel, "Walk today's plan: due cards, then new ones")
    ActDueCards         -> (dueLabel, "Practice words due for SRS review")
    ActTypingPractice   -> ("Typing Practice", "Learn Korean keyboard with guided levels")
    ActTypingDrill      -> ("Typing Drill", "Practice typing Korean words")
    ActReadingDrill     -> ("Reading Drill", "Read Korean and self-grade")
    ActWritingDrill     -> ("Writing Drill", "Translate English to Korean")
    ActDefinitionRecall -> ("Definition Recall", "Recall the headword from its Korean definition")
    ActLookup           -> ("Dictionary Lookup", "Look up any word in KRDICT (two-beolsik input)")
    ActMyVocabulary     -> ("My Vocabulary", "View all words you have saved")
    ActProgress         -> ("View Progress", "See your learning statistics")
    ActActivityStats    -> ("Activity Stats", "View history of all practice sessions")
    ActSettings         -> ("Settings", "Language and Ollama configuration")
    ActHelp             -> ("Help", "View keyboard shortcuts")
    ActQuit             -> ("Quit", "Exit the application")
  where
    settings = asSettings s
    dueCount = length (asDueCards s)
    dueLabel = "Review Due Cards (" <> T.pack (show dueCount) <> ")"
    -- Preview of today's plan (the selection itself happens in planSession):
    -- due cards first, then up to defaultNewCardCap new cards within the cap.
    unlearnedCount = length [ () | c <- asVocabCards s
                                 , not (Map.member (vocabId c) (asVocabStates s)) ]
    newCount = min (min defaultNewCardCap (max 0 (sgReviewTarget (settingsSessionGoal settings) - dueCount))) unlearnedCount
    todayLabel = "Today's Session (" <> T.pack (show dueCount) <> " due, "
                 <> T.pack (show newCount) <> " new)"
    levelLabel = case settingsKoreanLevel settings of
        Nothing  -> "AI: Assess My Level"
        Just lvl -> "AI: Assess My Level  [TOPIK " <> T.pack (show lvl) <> "]"

drawMenuItem :: Int -> Int -> (Text, Text) -> Widget Name
drawMenuItem selected idx (name, desc)
    | selected == idx = withAttr menuSelectedAttr $
        hBox [txt " → ", txt name, txt " - ", txt desc]
    | otherwise = withAttr menuAttr $
        hBox [txt "   ", txt name, txt " - ", txt desc]

-- | Draw drill screen
drawDrill :: AppState -> DrillState -> Widget Name
drawDrill s drill =
    withBorderStyle unicodeBold $
    vBox
        [ borderWithLabel (withAttr titleAttr $ txt $ " " <> modeLabel <> " ") $
            padAll 2 $ vBox
                [ drawProgress' drill
                , dailyGoalLine
                , hBorder
                , padTop (Pad 1) $ drawExercise s drill
                , padTop (Pad 1) $ drawInput drill
                , padTop (Pad 1) $ drawFeedback drill
                , fill ' '
                ]
        , statusBar s drillHints
        ]
  where
    dailyGoalLine = case asDailySession s of
        Just p ->
            let target = sgReviewTarget (spGoal p)
                done = spReviewed p
            in padBottom (Pad 1) $ withAttr (if goalReached p then correctAttr else hintAttr) $ txt $
                "Daily goal: " <> T.pack (show done) <> "/" <> T.pack (show target)
                    <> " reviews · " <> T.pack (show (sgMinuteBudget (spGoal p))) <> " min"
                    <> (if goalReached p then " — reached!" else "")
        Nothing -> emptyWidget
    modeLabel = case dsMode drill of
        WritingMode         -> "Writing Practice"
        ReadingMode         -> "Reading Practice"
        TypingMode          -> "Typing Practice"
        DefinitionRecallMode -> "Definition Recall"
    drillHints = case dsMode drill of
        ReadingMode -> "[Space] Reveal  [1-4] Rate  [Esc] Exit"
        _ -> case dsShowResult drill of
            Nothing -> "[Enter] Submit  [Esc] Exit"
            Just _  -> "[Enter] Next  [Esc] Exit"

-- | Draw progress bar for drill
drawProgress' :: DrillState -> Widget Name
drawProgress' drill = hBox
    [ txt "Progress: "
    , txt $ T.pack $ show (dsCurrentIndex drill + 1)
    , txt " / "
    , txt $ T.pack $ show (length $ dsExercises drill)
    , fill ' '
    , txt "Score: "
    , withAttr correctAttr $ txt $ T.pack $ show (dsCorrectCount drill)
    , txt " / "
    , txt $ T.pack $ show (dsTotalCount drill)
    ]

-- | Draw current exercise
-- Korean text is annotated with cached pronunciations (sound changes) —
-- display-only, built from already-loaded cards (no network at render).
drawExercise :: AppState -> DrillState -> Widget Name
drawExercise s drill = case currentExercise of
    Nothing -> txt "No more exercises!"
    Just prompt -> vBox
        [ withAttr promptAttr $ txt $ promptLabel (dsMode drill)
        , padTop (Pad 1) $ txtWrap $ annotatePronunciation pronTable (epQuestion prompt)
        , if dsRevealAnswer drill
            then padTop (Pad 1) $ vBox
                [ withAttr hintAttr $ txt $ "Answer: " <> epExpectedAnswer prompt
                , exampleBlock prompt
                ]
            else emptyWidget
        ]
  where
    pronTable = pronunciationTable (asVocabCards s)
    currentExercise = if dsCurrentIndex drill < length (dsExercises drill)
        then Just $ dsExercises drill !! dsCurrentIndex drill
        else Nothing
    promptLabel WritingMode = "Translate to Korean:"
    promptLabel ReadingMode = "What does this mean?"
    promptLabel TypingMode  = "Type this in Korean:"
    exampleBlock prompt
        | dsMode drill /= ReadingMode      = emptyWidget
        | null (epExampleSentences prompt) = emptyWidget
        | otherwise = padTop (Pad 1) $ vBox $
            (withAttr promptAttr $ txt "Example:")
            : zipWith renderExample
                (epExampleSentences prompt)
                (epExampleTranslations prompt ++ repeat "")
    renderExample ko en = padLeft (Pad 2) $ vBox
        [ txt $ annotatePronunciation pronTable ko
        , withAttr hintAttr $ txt en
        ]

-- | Draw input field
drawInput :: DrillState -> Widget Name
drawInput drill = case dsMode drill of
    ReadingMode -> emptyWidget
    _ -> hCenter $
        hLimit 50 $
        vLimit 3 $
        withBorderStyle unicode $
        borderWithLabel (txt " Your Answer ") $
        padAll 1 $
        case dsShowResult drill of
            Nothing   -> txt $ dsUserInput drill <> "│"
            Just True -> withAttr correctAttr  $ txt $ dsUserInput drill
            Just False -> withAttr incorrectAttr $ txt $ dsUserInput drill

-- | Draw feedback after answer
drawFeedback :: DrillState -> Widget Name
drawFeedback drill = case dsShowResult drill of
    Nothing    -> emptyWidget
    Just True  -> vBox $
        [ withAttr correctAttr $ txt "✓ Correct! Press Enter to continue" ] ++ verdictLines
    Just False -> vBox $
        [ withAttr incorrectAttr $ txt "✗ Incorrect"
        , case currentExercise of
            Just prompt -> txt $ "Expected: " <> epExpectedAnswer prompt
            Nothing     -> emptyWidget
        , txt "Press Enter to continue"
        ] ++ verdictLines
  where
    currentExercise = if dsCurrentIndex drill < length (dsExercises drill)
        then Just $ dsExercises drill !! dsCurrentIndex drill
        else Nothing
    verdictLines = case dsVerdict drill of
        Nothing -> []
        Just v  -> [ withAttr hintAttr $
            txt $ "LLM: " <> verdictKindText (vdKind v) <> ", suggested rating "
               <> T.pack (show (vdRating v)) <> " — " <> vdReason v ]

-- | Draw progress screen
drawProgress :: AppState -> Widget Name
drawProgress s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Your Progress ") $
    padAll 2 $ vBox
        [ txt "Mastery Breakdown:"
        , padTop (Pad 1) $ vBox
            [ hBox [ txt "  New:          ", withAttr statsAttr  $ txt $ T.pack (show newCount) ]
            , hBox [ txt "  Learning:     ", withAttr hintAttr   $ txt $ T.pack (show learningCount) ]
            , hBox [ txt "  Intermediate: ", withAttr promptAttr $ txt $ T.pack (show intermediateCount) ]
            , hBox [ txt "  Mastered:     ", withAttr correctAttr $ txt $ T.pack (show masteredCount) ]
            ]
        , padTop (Pad 1) $ hBorder
        , padTop (Pad 1) $ hBox
            [ txt "  Rank:           "
            , withAttr titleAttr $ txt (rpName rankInfo)
            , txt $ "  (" <> T.pack (show masteredCount) <> " mastered words)"
            ]
        , padTop (Pad 1) $ drawRankBar rankInfo
        , padTop (Pad 1) $ hBorder
        , padTop (Pad 1) $ txt "Journey:"
        , padTop (Pad 1) $ vBox
            [ hBox [ txt "  Streak:       ", withAttr hintAttr   $ txt (streakText (asDailyStreak s) (asStreakGrace s)) ]
            , hBox [ txt "  Today:        ", withAttr promptAttr $ txt (goalText (asDailySession s)) ]
            , hBox [ txt "  What's next:  ", withAttr correctAttr $ txt (nextText (journeyNext rankInfo (tpCompletedLevels (asTypingProgress s)))) ]
            ]
        , padTop (Pad 1) $ txt $ "Cards due for review: " <> T.pack (show $ length $ asDueCards s)
        , txt $ "Total vocabulary: " <> T.pack (show $ length $ asVocabCards s)
        , fill ' '
        , statusBar s "[Esc] Back"
        ]
  where
    states = Map.elems (asVocabStates s)
    newCount          = length $ filter (\vs -> vstMasteryLevel vs == New)          states
    learningCount     = length $ filter (\vs -> vstMasteryLevel vs == Learning)     states
    intermediateCount = length $ filter (\vs -> vstMasteryLevel vs == Intermediate) states
    masteredCount     = length $ filter (\vs -> vstMasteryLevel vs == Mastered)     states
    rankInfo = rankProgress masteredCount

-- | Text progress bar toward the next vocabulary rank.
drawRankBar :: RankProgress -> Widget Name
drawRankBar ri =
    hBox
        [ txt "  "
        , withAttr correctAttr $ txt bar
        , txt $ "  " <> nextLabel
        ]
  where
    filled = rpPercent ri * 20 `div` 100
    bar    = T.pack (replicate filled '█' ++ replicate (20 - filled) '░')
    nextLabel = case rpToNext ri of
        Nothing -> "Max rank reached!"
        Just n  -> T.pack (show n) <> " words to next rank"

-- | Streak display: "N days" (singular for 1), with a grace marker when the
-- streak survived a single missed day.
streakText :: Int -> Bool -> Text
streakText streak grace =
    T.pack (show streak) <> (if streak == 1 then " day" else " days")
        <> (if grace then " (grace)" else "")

-- | Today's goal progress: "X/Y reviews", with a check when the goal is met.
goalText :: Maybe SessionProgress -> Text
goalText Nothing = "not started"
goalText (Just sp) =
    T.pack (show (spReviewed sp)) <> "/" <> T.pack (show (sgReviewTarget (spGoal sp))) <> " reviews"
        <> (if goalReached sp then " \10003" else "")

-- | The "what's next" nudge for the journey dashboard.
nextText :: JourneyNext -> Text
nextText (NextVocabRank name n) = T.pack (show n) <> " words to " <> name
nextText (NextTypingLevel l)    = levelName l
nextText JourneyComplete        = "Journey complete!"

-- | Draw activity stats screen
drawStatsScreen :: AppState -> Widget Name
drawStatsScreen s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Activity Stats ") $
    padAll 2 $ vBox
        [ if null activities
            then withAttr hintAttr $ txt "No sessions recorded yet — go practice!"
            else vBox
                [ drawHeatmap activities
                , fill ' '
                , vBox $ zipWith (drawDayRow sel) [0..] dayGroups
                ]
        , fill ' '
        , statusBar s "[↑/↓] Navigate  [Enter] Details  [Esc] Back"
        ]
  where
    activities = asActivities s
    dayGroups  = groupActivitiesByDay activities
    sel        = asStatsSelectedDay s

groupActivitiesByDay :: [ActivityEntry] -> [(Day, [ActivityEntry])]
groupActivitiesByDay entries =
    let days = sortBy (\a b -> compare b a) $ nub $ map (localDay . actDate) entries
    in  [(d, filter (\e -> localDay (actDate e) == d) entries) | d <- days]

-- | GitHub-style 12-week activity heatmap, ending on the most recent
-- activity day. Each column is a week; each cell is a day shaded by
-- intensity (empty days render dim). Pure computation lives in
-- Output.Domain.Heatmap; this only renders the matrix.
drawHeatmap :: [ActivityEntry] -> Widget Name
drawHeatmap activities =
    vBox
        [ withAttr hintAttr $ txt " Last 12 weeks "
        , hBox (map drawWeekColumn (heatmapGrid endDate activities))
        ]
  where
    endDate = foldr max (fromGregorian 1 1 1) (map (localDay . actDate) activities)
    drawWeekColumn week = vBox (map drawCell week)
    drawCell cell =
        let intensity = heatmapIntensity cell
        in withAttr (if intensity == 0 then hintAttr else correctAttr) $
           txt (intensityChar intensity)
    intensityChar 0 = " · "
    intensityChar 1 = " ░ "
    intensityChar 2 = " ▒ "
    intensityChar 3 = " ▓ "
    intensityChar _ = " █ "

-- | Draw a generic row with consistent spacing
drawRow :: Bool -> [Widget Name] -> [Widget Name] -> [Widget Name] -> Widget Name
drawRow isSelected left middle right =
    applyIf isSelected (withAttr menuSelectedAttr) $
    hBox $ left ++ [txt "  "] ++ intersperse (txt "  ") middle ++ [padRight Max emptyWidget, txt "  "] ++ right

applyIf :: Bool -> (a -> a) -> a -> a
applyIf True  f x = f x
applyIf False _ x = x

drawDayRow :: Int -> Int -> (Day, [ActivityEntry]) -> Widget Name
drawDayRow selected idx (day, entries) =
    drawRow (selected == idx) [txt dateStr] summaries [txt ""]
  where
    dateStr   = T.pack $ formatTime defaultTimeLocale "%b %d" day
    summaries = catMaybes
        [ drillSummary "Typing"  Typing  entries
        , drillSummary "Reading" Reading entries
        , drillSummary "Writing" Writing entries
        ]

drillSummary :: Text -> ExerciseType -> [ActivityEntry] -> Maybe (Widget Name)
drillSummary label exType entries
    | null group = Nothing
    | otherwise  = Just $ hBox
        [ withAttr promptAttr $ txt $ label <> " \xd7" <> T.pack (show count)
        , txt "  "
        , withAttr accAttr $ txt avgStr
        ]
  where
    group   = filter (\a -> actExerciseType a == exType) entries
    count   = length group
    total   = sum [ v | e <- group, let Percentage v = perfAccuracy (actPerformance e) ]
    avgAcc  = total / fromIntegral count
    avgStr  = T.pack (show (round avgAcc :: Int)) <> "%"
    anySucc = any actSuccess group
    accAttr = if anySucc then correctAttr else hintAttr

-- | Average accuracy across all entries
avgAccuracy :: [ActivityEntry] -> Maybe Double
avgAccuracy [] = Nothing
avgAccuracy es = Just $ total / fromIntegral (length es)
  where total = sum [ v | e <- es, let Percentage v = perfAccuracy (actPerformance e) ]

-- | Day summary: type breakdown, sessions count, avg accuracy, pass count, trend
drawDaySummary :: [ActivityEntry] -> Widget Name
drawDaySummary entries = hBox
    [ hBox $ intersperse (txt "   ") typeSummaries
    , padLeft Max $ hBox
        [ txt $ T.pack (show (length entries)) <> " sessions"
        , txt "  ·  Avg "
        , withAttr accAttr $ txt avgStr
        , txt "  ·  "
        , withAttr correctAttr $ txt $ T.pack (show passCount) <> " passed"
        , txt "  "
        , withAttr trendAttr $ txt trendStr
        ]
    ]
  where
    typeSummaries = catMaybes
        [ drillSummary "Typing"  Typing  entries
        , drillSummary "Reading" Reading entries
        , drillSummary "Writing" Writing entries
        ]
    passCount = length $ filter actSuccess entries
    avg       = avgAccuracy entries
    avgStr    = maybe "—" (\v -> T.pack (show (round v :: Int)) <> "%") avg
    accAttr   = if any actSuccess entries then correctAttr else hintAttr
    sorted    = sortBy (\a b -> compare (actDate a) (actDate b)) entries
    half      = length sorted `div` 2
    (firstH, secondH) = splitAt (max 1 half) sorted
    trendStr  = case (avgAccuracy firstH, avgAccuracy secondH) of
        (Just f, Just s)
            | s > f + 2  -> "↑ trend"
            | s < f - 2  -> "↓ trend"
        _                -> ""
    trendAttr = case (avgAccuracy firstH, avgAccuracy secondH) of
        (Just f, Just s) | s > f + 2 -> correctAttr
                         | s < f - 2 -> incorrectAttr
        _                             -> hintAttr

-- | Day comparisons: vs previous practice day and vs 7-day average
drawDayComparisons :: [(Day, [ActivityEntry])] -> Int -> Day -> Widget Name
drawDayComparisons groups idx today = hBox $ intersperse (txt "   ·   ") comparisons
  where
    todayAvg = avgAccuracy $ concatMap snd $ take 1 $ drop idx groups

    -- Previous practice day
    prevComparison = case drop (idx + 1) groups of
        ((prevDay, prevEntries) : _) ->
            case (todayAvg, avgAccuracy prevEntries) of
                (Just t, Just p) ->
                    let delta = round (t - p) :: Int
                        sign  = if delta >= 0 then "↑ +" else "↓ "
                        label = T.pack $ formatTime defaultTimeLocale "%b %d" prevDay
                        attr  = if delta >= 0 then correctAttr else incorrectAttr
                    in  Just $ hBox [ withAttr attr $ txt $ sign <> T.pack (show (abs delta)) <> "%"
                                    , withAttr hintAttr $ txt $ " vs. " <> label
                                    , txt $ " (" <> T.pack (show (round p :: Int)) <> "%)"
                                    ]
                _ -> Nothing
        _ -> Nothing

    -- 7-day rolling average
    sevenDayEntries = [ e | (d, es) <- groups
                          , diffDays today d >= 1 && diffDays today d <= 7
                          , e <- es ]
    weekComparison = case (todayAvg, avgAccuracy sevenDayEntries) of
        (Just t, Just w) ->
            let delta = round (t - w) :: Int
                sign  = if delta >= 0 then "↑ +" else "↓ "
                attr  = if delta >= 0 then correctAttr else incorrectAttr
            in  Just $ hBox [ withAttr attr $ txt $ sign <> T.pack (show (abs delta)) <> "%"
                            , withAttr hintAttr $ txt " vs. 7-day avg"
                            , txt $ " (" <> T.pack (show (round w :: Int)) <> "%)"
                            ]
        _ -> Nothing

    comparisons = catMaybes [prevComparison, weekComparison]

-- | Draw day detail screen
drawDayDetail :: AppState -> Widget Name
drawDayDetail s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt $ " " <> dateHeader <> " ") $
    padAll 2 $ vBox
        [ drawDaySummary dayEntries
        , padTop (Pad 1) $ drawDayComparisons groups (asStatsSelectedDay s) day
        , padTop (Pad 1) hBorder
        , padTop (Pad 1) $ vBox $ map drawDetailRow dayEntries
        , fill ' '
        , statusBar s "[Esc] Back"
        ]
  where
    groups = groupActivitiesByDay (asActivities s)
    (day, dayEntries) = case drop (asStatsSelectedDay s) groups of
        (x : _) -> x
        []      -> (toEnum 0, [])
    dateHeader = T.pack $ formatTime defaultTimeLocale "%B %d, %Y" day

drawDetailRow :: ActivityEntry -> Widget Name
drawDetailRow entry =
    drawRow False
        [withAttr hintAttr $ txt timeStr]
        ([ withAttr promptAttr $ txt typeStr, txt notesStr ] ++ wpmWidget)
        [withAttr accAttr $ txt accStr, withAttr succAttr $ txt succStr]
  where
    timeStr  = T.pack $ formatTime defaultTimeLocale "%H:%M" (actDate entry)
    typeStr  = case actExerciseType entry of
        Typing  -> "Typing "
        Reading -> "Reading"
        Writing -> "Writing"
    notesStr = maybe "—" id (actNotes entry)
    Percentage accVal = perfAccuracy (actPerformance entry)
    accStr   = T.pack (show (round accVal :: Int)) <> "%"
    succStr  = if actSuccess entry then "✓" else " "
    accAttr  = if actSuccess entry then correctAttr else hintAttr
    succAttr = if actSuccess entry then correctAttr else hintAttr
    wpmWidget = case perfWpm (actPerformance entry) of
        Just w  -> [withAttr statsAttr $ txt $ T.pack (show w) <> "wpm"]
        Nothing -> []

-- | Draw the first-run onboarding screen shown when there is no progress yet.
drawOnboarding :: AppState -> Widget Name
drawOnboarding s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Welcome ") $
    padAll 2 $ vBox
        [ withAttr titleAttr $ txt "Let's set up your Korean learning journey"
        , padTop (Pad 1) $ vBox (map (\h -> txt ("  " <> h)) onboardingHints)
        , fill ' '
        , statusBar s "[Enter] Start first session  [Esc] Skip"
        ]

-- | Draw help screen
drawHelp :: AppState -> Widget Name
drawHelp s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Help ") $
    padAll 2 $ vBox
        [ txt "Keyboard Shortcuts:"
        , padTop (Pad 1) $ vBox
            [ txt "  The main menu is grouped: choose a section, then an item."
            , txt "  ↑/↓ or j/k  - Navigate sections, then items"
            , txt "  Enter       - Open section / Select item"
            , txt "  Esc         - Back to section list / Exit"
            , txt "  ?           - Show this help"
            , txt "  q           - Quit application"
            ]
        , padTop (Pad 2) $ txt "During Writing/Typing Drills:"
        , padTop (Pad 1) $ vBox
            [ txt "  Type        - Enter your answer"
            , txt "  Backspace   - Delete character"
            , txt "  Enter       - Submit answer"
            ]
        , padTop (Pad 2) $ txt "During Reading Drills:"
        , padTop (Pad 1) $ vBox
            [ txt "  Space       - Reveal the translation"
            , txt "  1-4         - Rate difficulty (1=Again, 4=Easy)"
            ]
        , padTop (Pad 2) $ txt "Dictionary Lookup:"
        , padTop (Pad 1) $ vBox
            [ txt "  a-z         - Type Korean (two-beolsik layout)"
            , txt "  Backspace   - Delete the last jamo"
            , txt "  Enter       - Look up in KRDICT"
            ]
        , padTop (Pad 2) $ txt "During Graded Story:"
        , padTop (Pad 1) $ vBox
            [ txt "  Enter/r     - Log reading, read again"
            , txt "  g           - Generate a new story"
            , txt "  s           - Speak the story / word aloud (espeak-ng)"
            , txt "  n/p         - Cycle unknown (highlighted) words"
            , txt "  Space       - Look up the highlighted word in KRDICT"
            , txt "                (saving attaches the story sentence as an example)"
            , txt "  j/k         - Scroll the story"
            , txt "  Esc         - Log reading and go back"
            ]
        , fill ' '
        , statusBar s "[Esc] Back"
        ]

-- | Draw quit confirmation
drawQuitConfirm :: Widget Name
drawQuitConfirm =
    centerLayer $
    withBorderStyle unicodeBold $
    border $
    padAll 2 $ vBox
        [ txt "Are you sure you want to quit?"
        , padTop (Pad 1) $ txt "[Y] Quit  [n] Cancel"
        ]

-- | Draw typing practice screen with frame
drawTypingPracticeScreen :: AppState -> TypingState -> Widget Name
drawTypingPracticeScreen s ts =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Korean Typing Practice ") $
    padAll 1 $ vBox
        [ drawTypingPractice ts
        , statusBar s "[Esc] Exit  [?] Toggle Hints  [Tab] Skip Word"
        ]

-- | Draw level selector screen with frame
drawLevelSelectScreen :: AppState -> TypingState -> TypingProgress -> Widget Name
drawLevelSelectScreen s ts progress =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Select Typing Level ") $
    padAll 2 $ vBox
        [ drawLevelSelector ts progress
        , fill ' '
        , statusBar s "[↑/↓] Navigate  [Enter] Select  [Esc] Back"
        ]

-- ---------------------------------------------------------------------------
-- AI Lesson screens
-- ---------------------------------------------------------------------------

-- | Full-key reference keyboard state for the chat screen.
chatKeyboardState :: KeyboardState
chatKeyboardState = KeyboardState
    { ksAvailableKeys = allConsonants `Set.union` allVowels
    , ksNextKey       = Nothing
    , ksLastKeyState  = Nothing
    , ksShowQwerty    = True
    }

-- | Draw the graded-story screen: story text in a viewport, the first-vs-latest
-- chars/min trend when at least one prior reading exists, and generation state.
drawStory :: AppState -> StoryState -> Widget Name
drawStory s st =
    withBorderStyle unicodeBold $
    vBox
        [ borderWithLabel (withAttr titleAttr $ txt " Story ") $
            padAll 1 $
            vBox $ [storyBody] ++ trendWidget ++ errorWidget
        , statusBar s hints
        ]
  where
    hints = case ssGenerating st of
        True  -> "[Esc] Cancel"
        False -> "[Enter/r] Read again  [g] New story  [n/p] New word  [Space] Look up  [s] Speak  [j/k] Scroll  [Esc] Back"

    storyBody
        | ssGenerating st =
            withAttr aiAttr $ txt ("AI is writing your story... " <> ssPartial st)
        | otherwise = case ssCurrent st of
            Just story ->
                -- OUT-35: known words render plain, unknown words are
                -- highlighted; the cursor word gets brackets + title attr.
                let knownSet  = Set.fromList (map korean (asVocabCards s))
                    lineSegs  = map (segmentStory knownSet) (T.lines (psText story))
                    offsets   = scanl (+) 0 (map (length . filter (not . segKnown)) lineSegs)
                    visible   = drop (max 0 (ssScroll st)) (zip lineSegs offsets)
                in vBox (map renderLine visible)
            Nothing -> txt "No story yet — press [g] to generate one."

    renderLine (segs, offset) =
        hBox $ intersperse (txt " ") $ zipWith wordWidget [offset ..] segs
    wordWidget gi seg
        | segKnown seg = txt (segWord seg)
        | gi == ssCursor st = withAttr titleAttr $ txt ("[" <> segWord seg <> "]")
        | otherwise = withAttr aiAttr $ txt (segWord seg)

    trendWidget = case ssCurrent st of
        Just story -> case readingTrend (readingsFor (psStoryId story) (ssReadings st)) of
            Just trend ->
                [ padTop (Pad 1) $
                    withAttr statsAttr $ txt ("Trend: " <> trendLine trend)
                ]
            Nothing -> []
        Nothing -> []

    errorWidget = case ssError st of
        Just err -> [padTop (Pad 1) $ withAttr incorrectAttr $ txt ("Error: " <> err)]
        Nothing  -> []

-- | Draw the LLM chat screen for AI-powered lessons.
drawLLMChat :: AppState -> LLMChatState -> Widget Name
drawLLMChat s chat =
    withBorderStyle unicodeBold $
    vBox $
        [ borderWithLabel (withAttr titleAttr $ txt " Conversation ") $
            viewport ChatHistoryViewport Vertical $
            padAll 1 $
            vBox (map drawMsg (llmMessages chat) ++ partialWidget ++ [drawStatus])
        , drawChatInput chat
        ]
        ++ (if llmShowKeyboard chat then [drawKeyboard chatKeyboardState] else [])
        ++ [statusBar s hints]
  where
    hints = case llmInputMode chat of
        NormalMode -> "[i] Insert  [Enter] Send  [K] Keyboard  [j/k] Scroll  [Esc] Exit"
        InsertMode -> "[Esc] Normal mode  [Enter] New line"

    drawMsg msg =
        padBottom (Pad 1) $ case llmRole msg of
            "user" ->
                hBox [ withAttr promptAttr $ txt "You: "
                     , txtWrap (llmContent msg)
                     ]
            _ ->
                vBox [ hBox [ withAttr aiAttr $ txt (personaName (llmPersona chat) <> ": ")
                            , txtWrap (llmContent msg)
                            ]
                     , if llmIsSpoken msg
                           then withAttr hintAttr $ txt
                                "  [Native speaker practice — mark resolved with a real speaker]"
                           else emptyWidget
                     ]

    partialWidget = case llmPartial chat of
        Nothing -> []
        Just t  ->
            [ padBottom (Pad 1) $
              hBox [ withAttr aiAttr $ txt (personaName (llmPersona chat) <> ": ")
                   , txtWrap t
                   ]
            ]

    drawStatus
        | llmWaiting chat && llmPartial chat == Nothing =
            withAttr hintAttr $ txt $ "⟳ " <> personaName (llmPersona chat) <> " is thinking..."
        | otherwise = case llmError chat of
            Just err -> withAttr incorrectAttr $ txtWrap $ "Error: " <> err
            Nothing  -> emptyWidget

drawChatInput :: LLMChatState -> Widget Name
drawChatInput chat =
    borderWithLabel (modeLabel <+> txt " Message ") $
    padAll 1 $
    vBox (zipWith renderLine [0..] inputLines)
  where
    inputLines = T.splitOn "\n" (llmInput chat)
    lineCount  = length inputLines
    renderLine i ln =
        let content = if i == lineCount - 1 then ln <> cursor else ln
        in padRight Max $ txt (if T.null content then " " else content)
    cursor = case llmInputMode chat of
        InsertMode -> "│"
        NormalMode -> ""
    modeLabel = case llmInputMode chat of
        NormalMode -> withAttr hintAttr  $ txt " N "
        InsertMode -> withAttr promptAttr $ txt " I "


-- ---------------------------------------------------------------------------
-- Dictionary lookup (KRDICT)
-- ---------------------------------------------------------------------------

-- | Draw the dictionary lookup screen: composed query input plus KRDICT results.
drawLookup :: AppState -> LookupState -> Widget Name
drawLookup s lk =
    withBorderStyle unicodeBold $
    vBox
        [ borderWithLabel (withAttr titleAttr $ txt " Dictionary Lookup ") $
            viewport LookupViewport Vertical $
            padAll 1 $ vBox
                [ hBox
                    [ withAttr promptAttr $ txt (lookupQuery lk <> cursor)
                    , padRight Max emptyWidget
                    , withAttr hintAttr $ txt "(two-beolsik)"
                    ]
                , padTop (Pad 1) $ drawLookupStatus (vocabHeadwords s) lk
                ]
        , fill ' '
        , statusBar s hint
        ]
  where
    vocabHeadwords s = map korean (asVocabCards s)
    cursor = if lkStatus lk == LookupLoading then "" else "│"
    hint
        | lkMode lk == NormalMode =
            "[j/k] move  [Space/Enter] save  [i] edit  [Esc] back"
        | otherwise =
            "[type] two-beolsik  [⌫] delete  [Enter] look up  [Esc] back"

-- | Draw the idle/loading/error/results status area of the lookup screen.
--
-- 'savedWords' is the headword list of the user's saved vocabulary bank; a
-- word already in it is marked with a small "saved" indicator.
drawLookupStatus :: [Text] -> LookupState -> Widget Name
drawLookupStatus savedWords lk = case lkStatus lk of
    LookupIdle    -> withAttr hintAttr $
        txt "Type a Korean word (two-beolsik) and press Enter to look it up."
    LookupLoading -> withAttr hintAttr $ txt "⏳ Looking up in KRDICT..."
    LookupError e -> case lkSuggestions lk of
        [] -> withAttr incorrectAttr $ txtWrap $ "Error: " <> e
        wds -> vBox
            [ withAttr incorrectAttr $ txtWrap $ "Error: " <> e
            , padTop (Pad 1) $ hBox
                [ withAttr hintAttr $ txt "Did you mean  "
                , hBox (intersperse (withAttr hintAttr $ txt "  ·  ") (map suggestionWidget wds))
                , withAttr hintAttr $ txt "      [Enter] look up first   [i] type it yourself"
                ]
            ]
    LookupResults wds ->
        vBox
            [ if null wds
                then withAttr hintAttr $ txt "No results."
                else vBox $ [ drawLookupWord (i == lkCursor lk) (isSaved (kwWord w)) w
                            | (i, w) <- zip [0 ..] wds ]
            , if null wds
                then emptyWidget
                else padTop (Pad 1) $ withAttr statsAttr $ txt $
                    "Saved " <> T.pack (show (length (filter (isSaved . kwWord) wds)))
                    <> " of " <> T.pack (show (length wds))
            , padTop (Pad 1) $ case lkNote lk of
                Just n  -> withAttr hintAttr $ txt n
                Nothing -> emptyWidget
            ]
  where
    isSaved w = w `elem` savedWords
    -- One "did you mean" suggestion: the headword in green when it is already in
    -- the bank, otherwise the neutral hint colour.
    suggestionWidget w =
        withAttr (if isSaved w then correctAttr else hintAttr) $ txt w

-- | Draw one KRDICT word entry: highlighted headword, a small saved indicator,
-- part of speech, and senses. @isCursor@ marks the highlighted (j/k-selected)
-- entry and @isSaved@ marks one already saved to the vocabulary pool.
drawLookupWord :: Bool -> Bool -> KrdictWord -> Widget Name
drawLookupWord isCursor isSaved w =
    padBottom (Pad 2) $ vBox
        [ hBox $ [ withAttr (if isCursor then menuSelectedAttr else promptAttr) $ txt (kwWord w)
                 , txt "  "
                 , withAttr (if isSaved then correctAttr else hintAttr) $ txt mark
                 ]
            ++ concatMap (\t -> [txt "  ·  ", withAttr hintAttr $ txt t]) metaBits
        , vBox (map drawLookupSense (kwSenses w))
        ]
  where
    metaBits = [ t | t <- [kwPos w, kwWordGrade w], not (T.null t) ]
    mark = if isSaved then "●" else " "

-- | Draw one sense: ordered definition plus (if present) the English translation.
drawLookupSense :: KrdictSense -> Widget Name
drawLookupSense sens = vBox
    [ txt $ T.pack (show (ksOrder sens)) <> ". " <> ksDefinition sens
    , padLeft (Pad 3) $ case englishTranslation sens of
        Just  t -> withAttr hintAttr $ txt $ "English: " <> ktWord t <> "  (" <> ktDfn t <> ")"
        Nothing -> withAttr hintAttr $ txt "English: (no translation provided)"
        ]

-- | Draw the settings screen.
drawSettings :: AppState -> Widget Name
drawSettings s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Settings ") $
    vBox
        [ padAll 2 $ vBox
            [ row "Language" (showLanguage (settingsLanguage settings))
            , padTop (Pad 1) $ row "Korean level"
                (maybe "Not assessed — run AI: Assess My Level"
                       (\l -> "TOPIK " <> T.pack (show l))
                       (settingsKoreanLevel settings))
            , padTop (Pad 1) $ withAttr hintAttr hBorder
            , padTop (Pad 1) $ row "Provider" (providerLabel (settingsProvider settings))
            , padTop (Pad 1) $ row "Host"  (settingsOllamaHost settings)
            , padTop (Pad 1) $ row "Model" (settingsOllamaModel settings)
            , padTop (Pad 1) $ withAttr hintAttr hBorder
            , padTop (Pad 1) $ goalRow s
            ]
        , fill ' '
        , case asMessage s of
            Just msg -> padLeftRight 1 $ withAttr hintAttr $ txt msg
            Nothing  -> emptyWidget
        , statusBar s "[L] Language  [P] Persona  [G] Goal reviews  [M] Goal min  [E] Engine/model  [Esc] Back"
        ]
  where
    settings = asSettings s
    row label value = hBox
        [ withAttr hintAttr $ txt $ padRight' 16 label <> "  "
        , withAttr statsAttr $ txt value
        ]
    goalRow st =
        let goal' = settingsSessionGoal (asSettings st)
            bufFor f = case asGoalEdit st of
                Just (g, b) | g == f -> Just b
                _                    -> Nothing
            revDisplay = case bufFor GoalEditReviews of
                Just b  -> b <> "\9474 reviews"
                Nothing -> T.pack (show (sgReviewTarget goal')) <> " reviews"
            minDisplay = case bufFor GoalEditMinutes of
                Just b  -> b <> "\9474 min"
                Nothing -> T.pack (show (sgMinuteBudget goal')) <> " min"
            editing = asGoalEdit st /= Nothing
            valAttr = if editing then promptAttr else statsAttr
        in hBox
            [ withAttr hintAttr $ txt $ padRight' 16 "Daily goal" <> "  "
            , withAttr valAttr $ txt $ revDisplay <> " / " <> minDisplay
            ]
    padRight' n t = t <> T.replicate (max 0 (n - T.length t)) " "
    providerLabel Ollama = "Ollama"
    providerLabel OpenAI = "OpenAI-compatible (llama.cpp)"

-- | Draw the engine/model picker: the engine list (PickerEngines), a loading
-- notice (PickerFetchingModels), or the selected engine's model list / offline
-- error (PickerModels). The highlighted row is marked with a cursor.
drawEnginePicker :: AppState -> PickerState -> Widget Name
drawEnginePicker s pk =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " LLM Engine & Model ") $
    vBox
        [ padAll 2 $ body
        , fill ' '
        , case asMessage s of
            Just msg -> padLeftRight 1 $ withAttr hintAttr $ txt msg
            Nothing  -> emptyWidget
        , statusBar s "[j/k] Move  [Enter] Select  [c] Use loaded  [Esc] Back"
        ]
  where
    body = case pkPhase pk of
        PickerEngines -> vBox $
            [ withAttr hintAttr $ txt "Choose an engine:" ] ++ loadedHint ++
            [ padTop (Pad 1) $ rowLine (i == pkEngineCursor pk) label
            | (i, e) <- zip [0 :: Int ..] (pkEngines pk)
            , let loadedMark = if isLoadedEngine e pk then "▶ " else "  "
                  label = loadedMark <> engineName e <> "   " <> engineHost e <> "   (" <> kindLabel (engineKind e) <> ")"
            ]
        PickerFetchingModels ->
            withAttr hintAttr $ txt $
                "Fetching models from " <> maybe "" engineName (pkSelectedEngine pk) <> " ..."
        PickerModels -> case pkModelStatus pk of
            ModelFetchOk ms
                | null ms   -> withAttr hintAttr $ txt "No models found on this engine."
                | otherwise -> vBox $
                    [ withAttr hintAttr $ txt $
                        "Models on " <> maybe "" engineName (pkSelectedEngine pk) <> ":" ] ++
                    [ padTop (Pad 1) $ rowLine (i == pkModelCursor pk) m
                    | (i, m) <- zip [0 :: Int ..] ms ]
            ModelFetchError err ->
                withAttr incorrectAttr $ txt $ "Engine offline: " <> err
            _ -> withAttr hintAttr $ txt "No models loaded."
    -- A banner naming the engine that is currently holding the GPU, so the
    -- user can target the warm model with [c] instead of cold-loading another.
    loadedHint = case pkLoaded pk of
        Just (e, m) -> [ withAttr hintAttr $ txt $
            "Currently loaded: " <> engineName e <> " / " <> m <> "   [c] use it" ]
        Nothing     -> []
    rowLine selected t =
        let attr   = if selected then menuSelectedAttr else hintAttr
            marker = if selected then "> " else "  "
        in withAttr attr $ txt $ marker <> t
    kindLabel Ollama = "ollama"
    kindLabel OpenAI = "openai"

-- | Draw the persona customisation screen.
drawPersonaScreen :: AppState -> Widget Name
drawPersonaScreen s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " Persona Settings ") $
    vBox
        [ padAll 2 $ vBox
            [ withAttr titleAttr $ txt "Active instructor"
            , padTop (Pad 1) $ fieldRow "Name"  PersonaEditName  (settingsPersonaName  settings)
            , padTop (Pad 1) $ fieldRow "Style" PersonaEditStyle (settingsPersonaStyle settings)
            , padTop (Pad 1) $ withAttr hintAttr hBorder
            , padTop (Pad 1) $ withAttr hintAttr $ txtWrap
                "Changes take effect on the next lesson — active sessions are not affected."
            ]
        , fill ' '
        , statusBar s "[N] Edit name  [T] Edit style  [Enter] Confirm  [Esc] Back"
        ]
  where
    settings = asSettings s
    editing  = asPersonaEdit s
    fieldRow label field savedValue =
        let isEditing = fmap fst editing == Just field
            displayed = case editing of
                Just (f, buf) | f == field -> buf <> "│"
                _                          -> savedValue
            valueWidget
                | isEditing = withAttr promptAttr $ txt displayed
                | otherwise = withAttr statsAttr  $ txt displayed
        in hBox
            [ withAttr hintAttr $ txt $ padRight' 8 label <> "  "
            , valueWidget
            ]
    padRight' n t = t <> T.replicate (max 0 (n - T.length t)) " "

-- | A single row on the vocabulary review screen.
drawVocabularyRow :: Bool -> VocabularyCard -> Widget Name
drawVocabularyRow selected card =
    let korean'  = korean card
        roman'   = romanization card
        english' = T.intercalate ", " (english card)
        level'   = showTopicLevel (topicLevel card)
    in hBox
        [ padRight Max $ txt $ if selected then ">" else " "
        , padRight Max $ withAttr (if selected then menuSelectedAttr else menuAttr) $ txt korean'
        , padRight Max $ withAttr statsAttr $ txt roman'
        , padRight Max $ txt english'
        , withAttr hintAttr $ txt level'
        ]

-- | Render a TOPIK level as a compact label.
showTopicLevel :: TOPIK_Level -> Text
showTopicLevel lvl = "TOPIK " <> T.pack (show (levelToInt lvl))
  where
    levelToInt One   = 1
    levelToInt Two   = 2
    levelToInt Three = 3
    levelToInt Four  = 4
    levelToInt Five  = 5
    levelToInt Six   = 6

-- | Vocabulary review screen: lists every word saved to the bank.
drawVocabularyScreen :: AppState -> Widget Name
drawVocabularyScreen s =
    withBorderStyle unicodeBold $
    borderWithLabel (withAttr titleAttr $ txt " My Vocabulary ") $
    vBox
        [ padAll 1 $ vBox
            [ hBox
                [ withAttr statsAttr $ txt countLabel
                , padRight Max emptyWidget
                , withAttr hintAttr $ txt "korean · romanization · translations · level"
                ]
            , hBorder
            , padTop (Pad 1) $
                if null cards
                then withAttr hintAttr $
                        txt "No words saved yet. Save words from the dictionary lookup to build your bank."
                else viewport VocabularyViewport Vertical $
                        vBox [ drawVocabularyRow (i == asVocabCursor s) c
                             | (i, c) <- zip [0 ..] cards
                             ]
            , fill ' '
            , statusBar s "[j/↓] Next   [k/↑] Previous   [Enter] Definition   [Esc] Back"
            ]
        ]
  where
    cards      = asVocabCards s
    countLabel = "  " <> T.pack (show (length cards)) <> " saved"

-- ---------------------------------------------------------------------------
-- Word definition view (entered from My Vocabulary)
-- ---------------------------------------------------------------------------

-- | Draw the word-definition screen: the selected vocabulary word's KRDICT
-- definitions, with the saved one moved to the top and highlighted.
drawVocabWordScreen :: AppState -> WordDefState -> Widget Name
drawVocabWordScreen s wd =
    withBorderStyle unicodeBold $
    vBox
        [ borderWithLabel (withAttr titleAttr $ txt $ " " <> wdsWord wd <> " · Definition ") $
            viewport VocabWordViewport Vertical $
            padAll 1 $ drawWordDefBody wd
        , fill ' '
        , statusBar s "[j/k] move   [Enter/Space] save definition   [Esc] back to list"
        ]

-- | The body of the word-definition view: loading / error / results.
drawWordDefBody :: WordDefState -> Widget Name
drawWordDefBody wd = case wdsStatus wd of
    WDLoading   -> withAttr hintAttr $ txt "⏳ Looking up in KRDICT..."
    WDFailed e  -> withAttr incorrectAttr $ txtWrap $ "Error: " <> e
    WDResults wds ->
        case displayWordEntry (wdsWord wd) (wdsSaved wd) wds of
            Nothing -> withAttr hintAttr $ txt "No results."
            Just entry ->
                let senses   = orderedSenses entry (wdsSaved wd)
                    metaBits = [ t | t <- [kwPos entry, kwWordGrade entry], not (T.null t) ]
                in vBox
                    [ hBox $ [ withAttr promptAttr $ txt (kwWord entry), txt "  " ]
                        ++ concatMap (\t -> [txt "  ·  ", withAttr hintAttr $ txt t]) metaBits
                    , padTop (Pad 1) $
                        if null senses
                        then withAttr hintAttr $ txt "This entry has no definitions."
                        else vBox [ drawWordDefSense (i == wdsCursor wd) (isSavedSense entry wd s') s'
                                  | (i, s') <- zip [0 ..] senses
                                  ]
                    , padTop (Pad 1) $ case wdsNote wd of
                        Just n  -> withAttr hintAttr $ txt n
                        Nothing -> emptyWidget
                    ]

-- | Whether a sense is this entry's saved definition (drives the ★ mark).
isSavedSense :: KrdictWord -> WordDefState -> KrdictSense -> Bool
isSavedSense entry wd sens =
    case wdsSaved wd of
        Just d -> wdTargetCode d == kwTargetCode entry && wdSenseOrder d == ksOrder sens
        Nothing -> False

-- | Draw one definition line in the word-definition view. The saved one
-- carries a ★; the cursor (j/k) is highlighted across the line.
drawWordDefSense :: Bool -> Bool -> KrdictSense -> Widget Name
drawWordDefSense isCursor isSaved sens =
    applyIf isCursor (withAttr menuSelectedAttr) $
    vBox
        [ hBox
            [ withAttr (if isSaved then correctAttr else hintAttr) $ txt (if isSaved then "★" else " ")
            , txt $ T.pack (show (ksOrder sens)) <> ". " <> ksDefinition sens
            ]
        , padLeft (Pad 3) $ case englishTranslation sens of
            Just  t -> withAttr hintAttr $ txt $ "English: " <> ktWord t <> "  (" <> ktDfn t <> ")"
            Nothing -> withAttr hintAttr $ txt "English: (no translation provided)"
            ]
