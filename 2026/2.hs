-- Advent of Code 2026 Day 2
--
-- Part 1: Starting at a red waypoint, what distance would the program cause
-- the robot to travel?
--
-- Part 2: Use the Elves' trick to rearrange the instructions in the program.
-- Starting at a red waypoint, what distance would the rearranged program cause
-- the robot to travel?
--

import Data.List (elemIndex, sortOn)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/2.txt"
  let waypoints = mapMaybe (`elemIndex` "roygbv") $ 'r' : input
  let rearranged = sortOn priority waypoints

  print $ totalDistance waypoints
  print $ totalDistance rearranged

totalDistance :: [Int] -> Int
totalDistance waypoints = sum $ zipWith distance waypoints (drop 1 waypoints)

distance :: Int -> Int -> Int
distance start end
  | end > start = end - start
  | otherwise = 6 - (start - end)

-- reverse order, except for 0, which remains 0
priority :: Int -> Int
priority i = (6 - i) `mod` 6
