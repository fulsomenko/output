{-# LANGUAGE DeriveGeneric #-}

module Output.Algorithm.Streak
    ( StreakResult(..)
    , calculateStreak
    , isConsecutiveDay
    ) where

import Data.Time (LocalTime, toGregorian, localDay)
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)
import Output.Domain.Activity (ActivityEntry(..))

-- | The outcome of a streak calculation: its length and whether the streak
-- survived a single missed day (grace day).
data StreakResult = StreakResult
    { srLength    :: Int
    , srGraceUsed :: Bool
    } deriving (Show, Eq)

-- | Calculate the current daily streak from activity logs.
--
-- The chain starts at the most recent "live" day:
--
-- * today's activity present  → count from today
-- * today absent, yesterday present → count from yesterday (streak still alive)
-- * yesterday also missed → one grace day is tolerated: count from the day
--   before yesterday and flag 'srGraceUsed'
-- * two or more consecutive missed days → streak resets
--
-- A single missed day anywhere inside the chain is bridged as a grace day
-- (flagging 'srGraceUsed'); two or more consecutive missed days break it.
calculateStreak :: LocalTime -> [ActivityEntry] -> StreakResult
calculateStreak currentDate activities = case uniqueDates of
    [] -> StreakResult 0 False
    (newest:_)
        | newest == today     -> let (n, g) = countFrom today uniqueDates     in StreakResult n g
        | newest == yesterday -> let (n, g) = countFrom yesterday uniqueDates in StreakResult n g
        | newest == dayBefore -> StreakResult (fst (countFrom dayBefore uniqueDates)) True
        | otherwise           -> StreakResult 0 False
  where
    sortedActivities = sortBy (comparing (Down . actDate)) activities
    dates = map (extractDate . actDate) sortedActivities
    uniqueDates = dedup dates  -- Keep newest first
    today = extractDate currentDate
    yesterday = prevDay today
    dayBefore = prevDay yesterday

-- | Count a streak chain newest-first from 'start', bridging at most ONE
-- single-day gap (a grace day). Two or more consecutive missed days break the
-- chain. Returns the number of practice days counted and whether a grace day
-- was used to bridge a gap inside the chain.
countFrom :: (Integer, Int, Int) -> [(Integer, Int, Int)] -> (Int, Bool)
countFrom start dates = go start dates (0 :: Int) False
  where
    go _ [] n g = (n, g)
    go expected (d:ds) n g
        | d == expected                = go (prevDay expected) ds (n + 1) g
        | not g, d == prevDay expected = go (prevDay d) ds (n + 1) True  -- bridge one missed day
        | otherwise                    = (n, g)

-- | Extract just the date part from a LocalTime
extractDate :: LocalTime -> (Integer, Int, Int)
extractDate localTime =
    let day = localDay localTime
        (year, month, dayOfMonth) = toGregorian day
    in (year, month, dayOfMonth)

-- | Remove duplicate dates
dedup :: Eq a => [a] -> [a]
dedup [] = []
dedup (x:xs) = x : dedup (dropWhile (== x) xs)

-- | Get the previous day as a tuple
prevDay :: (Integer, Int, Int) -> (Integer, Int, Int)
prevDay (year, month, day)
    | day > 1 = (year, month, day - 1)
    | month > 1 = (year, month - 1, daysInMonth (month - 1) year)
    | otherwise = (year - 1, 12, 31)
  where
    daysInMonth m y
        | m `elem` [1, 3, 5, 7, 8, 10, 12] = 31
        | m `elem` [4, 6, 9, 11] = 30
        | m == 2 && isLeapYear y = 29
        | m == 2 = 28
        | otherwise = 0

-- | Check if it's a leap year
isLeapYear :: Integer -> Bool
isLeapYear year = (year `mod` 4 == 0 && year `mod` 100 /= 0) || (year `mod` 400 == 0)

-- | Check if two dates are consecutive
isConsecutiveDay :: (Integer, Int, Int) -> (Integer, Int, Int) -> Bool
isConsecutiveDay date1 date2 = prevDay date1 == date2
