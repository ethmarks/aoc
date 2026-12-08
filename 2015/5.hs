-- Advent of Code 2015 Day 5
--
-- Part 1: How many strings are nice?
--
-- Part 2: How many strings are nice under these new rules?
--

import Data.Function ((&))
import Data.List (isInfixOf, tails)

main :: IO ()
main = do
  input <- getContents

  let part1 =
        input
          & lines
          & filter check1
          & length

  let part2 =
        input
          & lines
          & filter check2
          & length

  print part1
  print part2

substrings :: [(Char, Char)]
substrings = [('a', 'b'), ('c', 'd'), ('p', 'q'), ('x', 'y')]

check1 :: String -> Bool
check1 str = vowels >= 3 && double && not anyDisallowed
  where
    vowels = length $ filter (`elem` "aeiou") str
    double = or $ zipWith (==) str (drop 1 str)
    anyDisallowed = or $ zipWith isDisallowed str (drop 1 str)

isDisallowed :: Char -> Char -> Bool
isDisallowed a b = (a, b) `elem` substrings

check2 :: String -> Bool
check2 str = rule1 str && rule2 str

rule1 :: String -> Bool
rule1 str = or [[a, b] `isInfixOf` rest | (a : b : rest) <- tails str]

rule2 :: String -> Bool
rule2 str = or [a == c | (a : _ : c : _) <- tails str]
