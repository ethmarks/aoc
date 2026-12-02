-- Advent of Code 2026 Day 2
--
-- Part 1: Starting at a red waypoint, what distance would the program cause
-- the robot to travel?
--
-- Part 2: Use the Elves' trick to rearrange the instructions in the program.
-- Starting at a red waypoint, what distance would the rearranged program cause
-- the robot to travel?
--

import Data.Function ((&))
import Data.List (elemIndex, sort)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/2.txt"
  let waypoints = mapMaybe colorToIndex $ 'r' : input
  let distances = zipWith distance waypoints (drop 1 waypoints)
  print $ sum distances

  let priorities = mapMaybe colorToPriority $ 'r' : input
  let maxProgram = sort priorities
  let maxWaypoints = mapMaybe (colorToIndex . priorityToColor) maxProgram
  let maxDistances = zipWith distance maxWaypoints (drop 1 maxWaypoints)
  print $ sum maxDistances

colorToIndex :: Char -> Maybe Int
colorToIndex color = color `elemIndex` "roygbv"

-- reverse rainbow order, but starting at r
priorities = "rvbgyo" :: String

colorToPriority :: Char -> Maybe Int
colorToPriority color = color `elemIndex` priorities

priorityToColor :: Int -> Char
priorityToColor color = priorities !! color

distance :: Int -> Int -> Int
distance start end
  | end > start = end - start
  | otherwise = 6 - (start - end)
