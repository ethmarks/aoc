-- Advent of Code 2015 Day 3
--
-- Part 1: How many houses receive at least one present?
--
-- Part 2: This year, how many houses receive at least one present?
--

import Data.Function ((&))
import Data.List (nub, scanl')

main :: IO ()
main = do
  input <- getContents

  let moves = map apply input

  let part1 =
        moves
          & scanl' (\curr move -> move curr) (0, 0)
          & nub
          & length

  let (santaMoves, robotMoves) =
        foldr (\x (evens, odds) -> (x : odds, evens)) ([], []) moves

  let part2 =
        santaHouses ++ robotHouses
          & nub
          & length
        where
          santaHouses = scanl' (\curr move -> move curr) (0, 0) santaMoves
          robotHouses = scanl' (\curr move -> move curr) (0, 0) robotMoves

  print part1
  print part2

apply :: Char -> (Integer, Integer) -> (Integer, Integer)
apply '>' (x, y) = (x + 1, y)
apply '<' (x, y) = (x - 1, y)
apply '^' (x, y) = (x, y + 1)
apply 'v' (x, y) = (x, y - 1)
apply _ pos = pos
