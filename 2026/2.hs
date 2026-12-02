-- Advent of Code 2026 Day 1
--
-- Part 1: Starting at a red waypoint, what distance would the program cause
-- the robot to travel?
--

import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/2.txt"
  let waypoints = 0 : mapMaybe parseWaypoint input -- mapMaybe skips Nothings
  let distances = zipWith distance waypoints (drop 1 waypoints)
  let total = sum distances
  print total

parseWaypoint :: Char -> Maybe Int
parseWaypoint char = case char of
  'r' -> Just 0
  'o' -> Just 1
  'y' -> Just 2
  'g' -> Just 3
  'b' -> Just 4
  'v' -> Just 5
  _ -> Nothing

distance :: Int -> Int -> Int
distance start end
  | end == start = 6
  | end > start = end - start
  | otherwise = 6 - (end - start)
