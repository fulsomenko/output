{-# LANGUAGE OverloadedStrings #-}

-- | Grouped main-menu structure and two-level navigation.
--
-- The main menu is organised into five sections (Sessions, Practice, AI,
-- Library, Stats). The cursor sits either at the section list or inside one
-- section at an item; 'cursorSelect' drills in or chooses, 'cursorBack'
-- returns to the section list. This module is pure so the grouping and
-- navigation are testable without a terminal.
module Output.TUI.Menu
    ( -- * Menu structure
      MenuAction(..)
    , MenuSection(..)
    , menuSections
    , sectionCount
    , sectionNameAt
    , sectionItemsAt
    , itemCountAt
    , actionAt
      -- * Cursor / navigation
    , MenuCursor(..)
    , initialMenuCursor
    , cursorUp
    , cursorDown
    , cursorSelect
    , cursorBack
    , MenuSelection(..)
    ) where

import Data.Text (Text)

-- | The twenty main-menu destinations, in a stable action-oriented form.
-- Rendering (dynamic labels such as due counts) lives in the TUI; this enum
-- only names the destinations so grouping and navigation stay pure.
data MenuAction
    = ActAssessLevel        -- ^ AI: Assess My Level
    | ActConversation       -- ^ AI: Conversation
    | ActVocabularyLesson   -- ^ AI: Vocabulary
    | ActSentences          -- ^ AI: Sentences
    | ActGrammar            -- ^ AI: Grammar
    | ActStory              -- ^ AI: Story
    | ActTodaySession       -- ^ Today's Session
    | ActDueCards           -- ^ Review Due Cards
    | ActTypingPractice     -- ^ Typing Practice
    | ActTypingDrill        -- ^ Typing Drill
    | ActReadingDrill       -- ^ Reading Drill
    | ActWritingDrill       -- ^ Writing Drill
    | ActDefinitionRecall   -- ^ Definition Recall
    | ActLookup             -- ^ Dictionary Lookup
    | ActMyVocabulary       -- ^ My Vocabulary
    | ActProgress           -- ^ View Progress
    | ActActivityStats      -- ^ Activity Stats
    | ActSettings           -- ^ Settings
    | ActHelp               -- ^ Help
    | ActQuit               -- ^ Quit
    deriving (Show, Eq, Enum, Bounded, Ord)

-- | A named group of menu actions.
data MenuSection = MenuSection
    { sectionName    :: Text
    , sectionActions :: [MenuAction]
    } deriving (Show, Eq)

-- | The five sections in display order. Every one of the twenty destinations
-- appears in exactly one section (see the MenuSpec coverage test).
menuSections :: [MenuSection]
menuSections =
    [ MenuSection "Sessions" [ActTodaySession, ActDueCards]
    , MenuSection "Practice"
        [ ActTypingPractice, ActTypingDrill, ActReadingDrill
        , ActWritingDrill, ActDefinitionRecall ]
    , MenuSection "AI"
        [ ActAssessLevel, ActConversation, ActVocabularyLesson
        , ActSentences, ActGrammar, ActStory ]
    , MenuSection "Library" [ActLookup, ActMyVocabulary]
    , MenuSection "Stats"
        [ ActProgress, ActActivityStats, ActSettings, ActHelp, ActQuit ]
    ]

sectionCount :: Int
sectionCount = length menuSections

sectionNameAt :: Int -> Maybe Text
sectionNameAt i = fmap sectionName (safeIndex menuSections i)

sectionItemsAt :: Int -> [MenuAction]
sectionItemsAt i = maybe [] sectionActions (safeIndex menuSections i)

itemCountAt :: Int -> Int
itemCountAt = length . sectionItemsAt

-- | The action at @section@/@item@, or 'Nothing' if out of range.
actionAt :: Int -> Int -> Maybe MenuAction
actionAt sec item = safeIndex (sectionItemsAt sec) item

-- | Where the cursor sits: at the section list, or inside a section at an item.
data MenuCursor
    = CursorSections Int   -- ^ cursor on section @n@
    | CursorItem Int Int   -- ^ in section @n@, cursor on item @m@
    deriving (Show, Eq)

initialMenuCursor :: MenuCursor
initialMenuCursor = CursorSections 0

-- | Result of confirming the current cursor position.
data MenuSelection
    = OpenSection Int          -- ^ drill into this section
    | ChooseAction MenuAction  -- ^ run this action
    deriving (Show, Eq)

cursorUp :: MenuCursor -> MenuCursor
cursorUp (CursorSections n) = CursorSections (max 0 (n - 1))
cursorUp (CursorItem n m)   = CursorItem n (max 0 (m - 1))

cursorDown :: MenuCursor -> MenuCursor
cursorDown (CursorSections n) = CursorSections (min (sectionCount - 1) (n + 1))
cursorDown (CursorItem n m)   = CursorItem n (min (itemCountAt n - 1) (m + 1))

cursorSelect :: MenuCursor -> Maybe MenuSelection
cursorSelect (CursorSections n) = Just (OpenSection n)
cursorSelect (CursorItem n m)   = fmap ChooseAction (actionAt n m)

-- | 'Nothing' at the section list (the caller quits); otherwise back to the
-- section list with the cursor on the section we just left.
cursorBack :: MenuCursor -> Maybe MenuCursor
cursorBack (CursorSections _) = Nothing
cursorBack (CursorItem n _)   = Just (CursorSections n)

safeIndex :: [a] -> Int -> Maybe a
safeIndex xs i
    | i < 0     = Nothing
    | otherwise = case drop i xs of
        (x:_) -> Just x
        []    -> Nothing