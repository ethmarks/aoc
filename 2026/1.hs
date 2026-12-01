-- Advent of Code 2026 Day 1
--
-- Part 1: Analyze your list of IDs. What do you get if you multiply together
-- the three IDs which appear most often?
--
-- Part 2: Analyze your list of IDs again. What do you get if you multiply
-- together the three IDs which appear least often?

import Data.Function ((&))
import Data.List (group, sort, sortOn)
import Data.Ord (Down (..))

main :: IO ()
main = do
  input <- readFile "2026/1.txt"
  let freqs = counts . parse $ input
  print $ solve Down freqs -- Down sorts most to least
  print $ solve id freqs -- id sorts least to most

solve :: (Ord a) => (Int -> a) -> [(Integer, Int)] -> Integer
solve orderFn freqs =
  freqs
    & sortOn (orderFn . snd)
    & map fst
    & take 3
    & product

parse :: String -> [Integer]
parse input = map read (lines input)

counts :: (Ord a) => [a] -> [(a, Int)]
counts xs = [(x, 1 + length rest) | (x : rest) <- group (sort xs)]
