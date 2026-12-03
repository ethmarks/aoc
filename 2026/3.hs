-- Advent of Code 2026 Day 3
--
-- Part 1: Analyze your map of all the trees in the area. How many squares does
-- the map contain?
--
-- Part 2: Analyze your map again. Allowing for rotated squares, how many
-- squares does the map contain?
--

import Data.Set qualified as Set

main :: IO ()
main = do
  input <- readFile "2026/3.txt"
  let trees = parse input
  print $ solve trees (== 0) -- dr must be 0 for part 1
  print $ solve trees (>= 0)

type Trees = Set.Set (Int, Int) -- (row, column)

parse :: String -> Trees
parse input =
  Set.fromList
    [ (r, c)
    | r <- [0 .. length rows - 1],
      c <- [0 .. length (rows !! 0) - 1],
      (rows !! r) !! c
    ]
  where
    rows = map (map (== '#')) $ lines input

solve :: Trees -> (Int -> Bool) -> Int
solve trees drCond =
  length
    [ ()
    | (r1, c1) <- Set.toList trees, -- p1
      (r2, c2) <- Set.toList trees, -- p2
      let dr = r2 - r1,
      let dc = c2 - c1,
      drCond dr,
      dc > 0,
      let p3 = (r1 + dr + dc, c1 + dc - dr),
      let p4 = (r1 + dc, c1 - dr),
      Set.member p3 trees,
      Set.member p4 trees
    ]
