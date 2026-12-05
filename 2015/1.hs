-- Advent of Code 2015 Day 1
--
-- Part 1: To what floor do the instructions take Santa?
--
-- Part 2: What is the position of the character that causes Santa to first
-- enter the basement?
--

import Data.List (findIndex)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2015/1.txt"
  let parsed = mapMaybe parse input

  let part1 = sum parsed
  let part2 = solve parsed

  print part1
  print part2

solve :: [Int] -> Int
solve parsed = case findIndex (== (-1)) (scanl (+) 0 parsed) of
  Just x -> x
  Nothing -> error "never reaches -1, somehow"

parse :: Char -> Maybe Int
parse '(' = Just 1
parse ')' = Just (-1)
parse _ = Nothing
