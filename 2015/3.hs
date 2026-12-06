-- Advent of Code 2015 Day 3
--
-- Part 1: How many houses receive at least one present?
--

import Data.Function ((&))
import Data.List (nub)
import GHC.Internal.List (scanl')

main :: IO ()
main = do
  input <- getContents

  let moves = map parse input

  let part1 =
        moves
          & scanl' (\curr move -> move curr) (0, 0)
          & nub
          & length

  print part1

parse :: Char -> (Integer, Integer) -> (Integer, Integer)
parse '>' (x, y) = (x + 1, y)
parse '<' (x, y) = (x - 1, y)
parse '^' (x, y) = (x, y + 1)
parse 'v' (x, y) = (x, y - 1)
parse _ pos = pos
