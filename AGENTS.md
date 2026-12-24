# AGENTS.md

## Project: Output

Korean language learning CLI/TUI for learning Korean from scratch. Brick-based
TUI. Features: SRS vocabulary drills (reading/writing), Hangul typing practice
with jamo composition, KRDICT dictionary lookup, and LLM (Ollama) tutor lessons.

## Build & Run

Nix flake + direnv provide the toolchain (`use_flake`). Machine-specific env
vars live in `.envrc.local` (git-ignored; see `.envrc.local.example`).

```bash
cabal build
cabal run output -- tui          # TUI mode (also: --tui, -t). Default is CLI.
cabal run output -- view-progress
cabal run output -- lookup 오이   # KRDICT lookup (needs KRDICT_API_KEY)
cabal test
```

### Environment variables

| Var | Purpose | Default |
|---|---|---|
| `OLLAMA_HOST` | Local Ollama server for LLM tutor | `http://localhost:11434` |
| `OLLAMA_MODEL` | Model to use (e.g. `gemma3:4b`) | set in `.envrc.local` |
| `KRDICT_API_KEY` | 32-char hex key (or path to a file holding it) | required for `lookup` |

## Architecture

```
src/Output/
  Domain/           -- Pure domain types (no IO)
    Types.hs          -- VocabularyCard, UserProgress, VocabularyState, TOPIK_Level, MasteryLevel
    Exercise.hs       -- ExercisePrompt, ExerciseResult, generateExercisePrompt, checkAnswer
    Session.hs        -- Session state, SessionResult
    Activity.hs       -- ActivityEntry, Performance, Percentage logging
    Jamo.hs           -- Hangul jamo system, QWERTY→Hangul mapping, syllable composition
    TypingLevel.hs    -- 8 main + 9 sub levels, unlock criteria
    TypingWord.hs     -- TypingWord, vocabulary loading from JSON
    TypingExercise.hs -- TypingPrompt, validation, WPM calculation
    Progress.hs       -- UserProgress helpers
    Settings.hs       -- AppSettings: language, level, Ollama config
    StudentProfile.hs -- Append-only SessionNote log injected into AI tutor prompts

  Algorithm/        -- Pure algorithms (no IO)
    SRS.hs            -- SRSAlgorithm typeclass, Quality (Again/Hard/Good/Easy), SRSResult
    SpacedRepetition.hs -- SM-2 instance of SRSAlgorithm (calculateReview, initializeCard)
    Streak.hs         -- calculateStreak from ActivityEntry history
    ExerciseGen.hs    -- generateDailyExercises / selectExercisesForDay (NOTE: currently
                       -- dead code — TUI builds its own exercise lists in Events.hs)

  Repository/       -- Persistence (typeclass + implementations)
    Class.hs          -- ActivityRepository, VocabularyRepository, UserProgressRepository
    Json.hs           -- JsonRepository: file-based JSON/JSONL persistence
    Memory.hs         -- MemoryRepository: IORef-based (use this in tests, no file I/O)

  Dict/
    Krdict.hs         -- KRDICT Open API client; saveKrdictWord merges into learned-words.json
    Suggest.hs        -- Local "did-you-mean" suggestions from topik-vocab data

  LLM/
    Client.hs         -- Ollama HTTP client (callOllama, streamOllama)
    Persona.hs        -- Editable teacher personas
    Agent.hs          -- AgentTask (AssessLevel, HaveConversation, GenerateVocabulary,
                       -- GenerateSentences, TeachGrammar) + system prompt assembly
    Extractor.hs      -- Pull vocabulary from AI lesson transcripts
    Summarizer.hs     -- Write SessionNotes into the StudentProfile

  TUI/              -- Brick terminal UI
    Types.hs          -- AppState, Screen, DrillState, TypingState, LookupState, Name, ...
    App.hs            -- App definition, runTUI, attribute map
    Draw.hs           -- drawUI dispatcher + per-screen renderers
    Events.hs         -- handleEvent router + per-screen handlers (largest file; SRS
                       -- updates happen here via calculateReview defaultSM2)
    Widgets/
      Keyboard.hs       -- Visual Korean keyboard with finger coloring
      TypingPractice.hs -- Typing UI, level selector

  CLI.hs            -- Subcommand CLI: tui, view-progress, next-exercises, drill, lookup
  App.hs            -- Shared app logic

app/Main.hs         -- Entry: "tui"/"--tui"/"-t" → TUI, otherwise CLI
test/Main.hs        -- Hspec root; composes specs from test/Output/**/*Spec.hs
```

## Data files (Aeson JSON; paths hardcoded relative to CWD — run from repo root)

```
data/topik-vocab/level1.json … level6.json   -- VocabularyCard[] (curated seed vocab)
data/user-data/user-progress.json            -- UserProgress (streak, level, totals)
data/user-data/vocab-state.json              -- SRS states per VocabularyId
data/user-data/activities.jsonl              -- ActivityEntry log, one JSON per line
data/user-data/learned-words.json            -- Words saved via KRDICT lookup (vocabId ≥ 100001)
data/user-data/typing-progress.json          -- TypingProgress (completedLevels)
```

`data/typing-vocab/` does NOT exist yet; `TypingWord` expects
`level<N>-*.json` files there. Typing practice will find no words until it's
added. `VocabularyCard` shape:

```json
{ "vocabId": 1, "korean": "안녕하세요", "romanization": "annyeonghaseyo",
  "english": ["Hello"], "topicLevel": "One",
  "exampleSentences": ["..."], "exampleTranslations": ["..."] }
```

Words saved by KRDICT lookup often have empty `english`/`exampleSentences` and
no `wordClass`-bearing seed data — retrieval drills on them are degraded.

## Key types

```haskell
data TOPIK_Level = One | Two | Three | Four | Five | Six   -- Aeson: "One".."Six"
newtype VocabularyId = VocabularyId Int
data Quality = Again | Hard | Good | Easy                  -- Algorithm/SRS.hs

data Screen = MainMenuScreen | DrillScreen | TypingPracticeScreen | TypingLevelSelectScreen
            | ProgressScreen | StatsScreen | DayDetailScreen | HelpScreen | QuitConfirmScreen
            | LLMChatScreen | SettingsScreen | PersonaScreen | LookupScreen
            | VocabularyScreen | VocabWordScreen

data AppState = AppState
    { asScreen, asDrill, asTyping, asMenuIndex, asVocabCards, asMessage
    , asTypingWords, asTypingProgress, asVocabStates :: Map VocabularyId VocabularyState
    , asDueCards, asSessionStats, asDailyStreak, asActivities, ...
    , asLLMChat, asSettings, asPersonaEdit, asStudentProfile
    , asLookup, asVocabWord, asWordDefs }
```

## SM-2 (Algorithm/SpacedRepetition.hs)

Use the `SRSAlgorithm` typeclass, not the legacy free functions at the bottom
of that module. `calculateReview defaultSM2 state quality now` returns an
`SRSResult` (next date, interval, ease factor, mastery level). TUI calls it in
`Events.hs`; `ratingToQuality` maps 1–4 self-ratings onto `Quality`.

## Repository pattern

```haskell
-- Repository/Class.hs: typeclasses (VocabularyRepository, UserProgressRepository, ...)
-- Repository/Json.hs:  newtype JsonRepository a; runJsonRepository :: JsonRepository a -> IO a
-- Repository/Memory.hs: IORef-based impl — use in tests instead of real files
```

## Brick patterns

```haskell
app = App { appDraw = drawUI, appHandleEvent = handleEvent, appChooseCursor = neverShowCursor, ... }
-- drawUI dispatches on asScreen; handleEvent routes to per-screen handlers.
-- Handlers use get/modify/put + liftIO (runJsonRepository for persistence).
-- Attributes: titleAttr, menuSelectedAttr, promptAttr, correctAttr,
--             incorrectAttr, hintAttr, accAttr
```

## Git workflow

- One feature branch per card, branched from `master`.
- Land work by **squash-merging into `master`** (one commit per feature), then delete the branch.
- `master` is the integration branch; keep it green (`cabal build` + `cabal test` pass).

## Conventions

- `Text` over `String`
- Explicit export lists in all modules
- `newtype` wrappers for IDs: `VocabularyId`, `Percentage`
- All domain types derive `Generic`, `FromJSON`, `ToJSON`
- Pure logic in `Domain/` and `Algorithm/` — no IO there
- New modules must be added to `output.cabal` `exposed-modules`

## Tests (Hspec)

```bash
cabal test
```

Specs live in `test/Output/<area>/*Spec.hs` exporting `spec :: Spec`.
**A new spec must be registered twice**: imported+described in `test/Main.hs`
AND listed under `other-modules` in `output.cabal`, or it silently won't run.

### TDD workflow (mandatory — Red → Green → Refactor)

1. **Red**: write a failing test specifying the expected behavior. Present tests
   to the user for review before implementing.
2. **Green**: minimum implementation to pass. No over-engineering.
3. **Refactor**: clean up without breaking anything. Not optional.
4. Nothing is done until all tests pass and the refactor step is complete.

Test naming is living documentation: `describe "calculateIntervalDays" $ it
"returns 1 day for first review"`. Never `test1`.

Repository behaviour: test via `MemoryRepository` (IORef) — no real file I/O.

## Don't

- No orphan instances (note: `Algorithm/Streak.hs` defines a local `Down`
  newtype with a hand-rolled `Ord` — prefer `Data.Ord.Down` when touching it)
- No `unsafePerformIO`
- No stringly-typed data
- No `IO` in `Domain/` and `Algorithm/`
- Avoid partial functions (`head`, `!!`) — use safe alternatives

## Known gaps (as of 2026-02)

- `Algorithm/ExerciseGen.hs` is dead code; the TUI hardcodes `take 10 (due ++ new)`
- No daily session loop/goal; no new-word cap
- KRDICT-saved words lack example sentences/glosses → weak retrieval practice
- AI-lesson vocabulary doesn't feed the SRS pool
- `data/typing-vocab/` missing; typing practice has no word source
- Streak reads 0 all morning even after yesterday's practice; no grace day