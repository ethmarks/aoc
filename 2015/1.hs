-- Advent of Code 2015 Day 1
--
-- Part 1: To what floor do the instructions take Santa?
--

import Data.List (sort)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2015/1.txt"
  let part1 = sum $ mapMaybe parse input
  print part1

parse :: Char -> Maybe Int
parse '(' = Just 1
parse ')' = Just (-1)
parse _ = Nothing
