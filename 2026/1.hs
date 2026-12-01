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
  print $ answers Down input -- Down sorts most to least
  print $ answers id input -- id sorts least to most

answers :: (Ord a) => (Int -> a) -> String -> Int
answers orderFn input =
  input
    & parse
    & counts
    & (order orderFn)
    & take 3
    & product

parse :: String -> [Int]
parse input = map read (lines input)

counts :: (Ord a) => [a] -> [(a, Int)]
counts xs = [(x, 1 + length rest) | (x : rest) <- group (sort xs)]

order :: (Ord b) => (Int -> b) -> [(a, Int)] -> [a]
order orderFn = map fst . sortOn (orderFn . snd)
