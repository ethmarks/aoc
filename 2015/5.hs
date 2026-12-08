-- Advent of Code 2015 Day 5
--
-- Part 1: How many houses receive at least one present?
--

import Data.Function ((&))

main :: IO ()
main = do
  input <- getContents

  let part1 =
        input
          & lines
          & filter check
          & length

  print part1

substrings :: [(Char, Char)]
substrings = [('a', 'b'), ('c', 'd'), ('p', 'q'), ('x', 'y')]

check :: String -> Bool
check str = and [vowels >= 3, double, not anyDisallowed]
  where
    vowels = length $ filter (`elem` "aeiou") str
    double = or $ zipWith (==) str (drop 1 str)
    anyDisallowed = or $ zipWith isDisallowed str (drop 1 str)

isDisallowed :: Char -> Char -> Bool
isDisallowed a b = (a, b) `elem` substrings
