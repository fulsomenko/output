module Main where

import Test.Hspec
import qualified Output.Algorithm.SpacedRepetitionSpec as SR
import qualified Output.Algorithm.StreakSpec as Streak
import qualified Output.Algorithm.SRSSpec as SRS
import qualified Output.Algorithm.FSRSSpec as FSRS
import qualified Output.Algorithm.SessionPlanSpec as SessionPlan
import qualified Output.Domain.ExerciseContractSpec as ExerciseContract
import qualified Output.Domain.TypesSpec as Types
import qualified Output.Dict.CacheSpec as Cache
import qualified Output.Repository.LearnedWordsSpec as LearnedWords
import qualified Output.Domain.TypingWordSpec as TypingWord
import qualified Output.Domain.TypingVocabSpec as TypingVocab
import qualified Output.Domain.ServicePortsSpec as ServicePorts
import qualified Output.Domain.DefinitionRecallSpec as DefinitionRecall
import qualified Output.Domain.PronunciationSpec as Pronunciation
import qualified Output.Repository.EnrichWordsSpec as EnrichWords
import qualified Output.LLM.GeneratorSpec as Generator
import qualified Output.LLM.BackfillSpec as Backfill
import qualified Output.LLM.GraderSpec as Grader
import qualified Output.Domain.ClozeDrillSpec as ClozeDrill
import qualified Output.Domain.ConjugationDrillSpec as ConjugationDrill
import qualified Output.LLM.ExtractorSpec as Extractor
import qualified Output.Domain.GrammarCardSpec as GrammarCard
import qualified Output.Domain.HeatmapSpec as Heatmap
import qualified Output.Domain.RanksSpec as Ranks
import qualified Output.Domain.GradedStorySpec as GradedStory
import qualified Output.Domain.ReadingSpec as Reading
import qualified Output.Domain.DailySessionSpec as DailySession
import qualified Output.Domain.SettingsSpec as Settings
import qualified Output.Domain.SpeechSpec as Speech
import qualified Output.Domain.StoryHighlightSpec as StoryHighlight
import qualified Output.Domain.StorySessionSpec as StorySession
import qualified Output.LLM.AgentSpec as Agent
import qualified Output.LLM.ProviderSpec as Provider
import qualified Output.LLM.EngineSpec as Engine
import qualified Output.API.ServerSpec as ApiServer
import qualified Output.API.ReviewSpec as ApiReview
import qualified Output.Dict.KrdictSpec as Krdict
import qualified Output.Dict.SuggestSpec as Suggest
import qualified Output.TUI.LookupSpec as Lookup
import qualified Output.TUI.MenuSpec as Menu
import qualified Output.TUI.OnboardingSpec as Onboarding
import qualified Output.TUI.EnginePickerSpec as EnginePicker
import qualified Output.Domain.RomanizationSpec as Romanization
import qualified Output.Domain.VocabImportSpec as VocabImport

main :: IO ()
main = hspec $ do
    describe "SpacedRepetition" SR.spec
    describe "Streak" Streak.spec
    describe "SRS" SRS.spec
    describe "FSRS" FSRS.spec
    describe "SessionPlan" SessionPlan.spec
    describe "ExerciseContract" ExerciseContract.spec
    describe "Types" Types.spec
    describe "Cache" Cache.spec
    describe "LearnedWords" LearnedWords.spec
    describe "TypingWord" TypingWord.spec
    describe "TypingVocab" TypingVocab.spec
    describe "ServicePorts" ServicePorts.spec
    describe "DefinitionRecall" DefinitionRecall.spec
    describe "Pronunciation" Pronunciation.spec
    describe "EnrichWords" EnrichWords.spec
    describe "Generator" Generator.spec
    describe "Backfill" Backfill.spec
    describe "Grader" Grader.spec
    describe "ClozeDrill" ClozeDrill.spec
    describe "ConjugationDrill" ConjugationDrill.spec
    describe "Extractor" Extractor.spec
    describe "GrammarCard" GrammarCard.spec
    describe "Heatmap" Heatmap.spec
    describe "Ranks" Ranks.spec
    describe "GradedStory" GradedStory.spec
    describe "Reading" Reading.spec
    describe "DailySession" DailySession.spec
    describe "Settings" Settings.spec
    describe "Speech" Speech.spec
    describe "StoryHighlight" StoryHighlight.spec
    describe "StorySession" StorySession.spec
    describe "Agent" Agent.spec
    describe "Provider" Provider.spec
    describe "Engine" Engine.spec
    describe "API.Server" ApiServer.spec
    describe "API.Review" ApiReview.spec
    describe "Krdict" Krdict.spec
    describe "Suggest" Suggest.spec
    describe "Lookup" Lookup.spec
    describe "Menu" Menu.spec
    describe "Onboarding" Onboarding.spec
    describe "EnginePicker" EnginePicker.spec
    describe "Romanization" Romanization.spec
    describe "VocabImport" VocabImport.spec
