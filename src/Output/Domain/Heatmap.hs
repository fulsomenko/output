{-# LANGUAGE DeriveGeneric #-}

-- | GitHub-style activity heatmap: group a log of 'ActivityEntry' into a
-- 12-week grid of daily cells (activity count + correct count), plus a 0-4
-- intensity for rendering. Pure — the TUI renders the matrix; this only
-- computes it. Day arithmetic (addDays / the @[start .. end]@ range) handles
-- month and year boundaries and leap years correctly.
module Output.Domain.Heatmap
    ( HeatmapCell(..)
    , heatmapGrid
    , heatmapIntensity
    ) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Map as Map
import Data.Time (Day, addDays, localDay)
import GHC.Generics (Generic)

import Output.Domain.Activity (ActivityEntry(..))

-- | One day in the heatmap.
data HeatmapCell = HeatmapCell
    { hcDate    :: Day   -- ^ the calendar day
    , hcCount   :: Int   -- ^ activities logged that day
    , hcCorrect :: Int   -- ^ of those, how many succeeded
    } deriving (Show, Eq, Generic)

instance FromJSON HeatmapCell
instance ToJSON HeatmapCell

-- | Build the 12-week grid (84 days) ending on @endDate@, oldest week first,
-- each week a list of seven daily cells. Activities are grouped by calendar
-- day; a day with no activity still gets a (zero-count) cell so the grid is
-- always a full 12x7 matrix.
heatmapGrid :: Day -> [ActivityEntry] -> [[HeatmapCell]]
heatmapGrid endDate activities = chunk7 cells
  where
    startDate = addDays (-83) endDate
    cells = [ cellFor d | d <- [startDate .. endDate] ]
    grouped = Map.fromListWith (++) [ (localDay (actDate a), [a]) | a <- activities ]
    cellFor d =
        let acts = Map.findWithDefault [] d grouped
        in HeatmapCell
            { hcDate    = d
            , hcCount   = length acts
            , hcCorrect = length (filter actSuccess acts)
            }
    chunk7 [] = []
    chunk7 xs = take 7 xs : chunk7 (drop 7 xs)

-- | GitHub-style intensity 0..4 for rendering. 0 = no activity that day.
-- Otherwise scaled by activity count and dimmed one level (never below 1)
-- when fewer than half the activities succeeded, so accuracy is visible.
heatmapIntensity :: HeatmapCell -> Int
heatmapIntensity c
    | hcCount c == 0 = 0
    | otherwise      = max 1 (base - (if mostlyFailed then 1 else 0))
  where
    base | hcCount c >= 8 = 4
         | hcCount c >= 4 = 3
         | hcCount c >= 2 = 2
         | otherwise      = 1
    mostlyFailed = hcCorrect c * 2 < hcCount c