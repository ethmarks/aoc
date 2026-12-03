-- Advent of Code 2026 Day 3
--
-- Part 1: Analyze your map of all the trees in the area. How many squares does
-- the map contain?
--

import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/3.txt"
  let rows = map (map (== '#')) $ lines input
  print $ solve rows

solve :: [[Bool]] -> Int
solve rows =
  sum
    [ 1
    | rowIdx <- [0 .. ((length rows) - 1)],
      let top = (rows !! rowIdx),
      left <- [0 .. length top - 1],
      size <- [1 .. length top - 1 - max rowIdx left],
      let right = left + size,
      let bottom = (rows !! (rowIdx + size)),
      top !! left,
      top !! right,
      bottom !! left,
      bottom !! right
    ]
