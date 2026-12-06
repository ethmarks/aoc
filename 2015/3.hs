-- Advent of Code 2015 Day 3
--
-- Part 1: How many houses receive at least one present?
--
-- Part 2: This year, how many houses receive at least one present?
--

import Data.Function ((&))
import Data.List (scanl')
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents

  let moves = map apply input

  let part1 = S.size $ visited moves

  let (santaMoves, robotMoves) =
        foldr (\x (evens, odds) -> (x : odds, evens)) ([], []) moves

  let part2 = S.size $ S.union (visited santaMoves) (visited robotMoves)

  print part1
  print part2

visited :: [(Int, Int) -> (Int, Int)] -> S.Set (Int, Int)
visited = S.fromList . scanl' (\curr move -> move curr) (0, 0)

apply :: Char -> (Int, Int) -> (Int, Int)
apply '>' (x, y) = (x + 1, y)
apply '<' (x, y) = (x - 1, y)
apply '^' (x, y) = (x, y + 1)
apply 'v' (x, y) = (x, y - 1)
apply _ pos = pos
