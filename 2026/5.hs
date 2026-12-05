-- Advent of Code 2026 Day 5
--
-- Part 1: Considering just the buttons on the Elves' fancy microwave, what is
-- the sum of every number reachable in at most three button presses?
--

import Control.Monad (replicateM)
import Data.Function ((&))
import Data.List (nub)
import Numeric (showOct)

main :: IO ()
main = do
  input <- readFile "2026/5.txt"

  let part1 = sum $ solve input 3

  print part1

solve :: String -> Int -> [Int]
solve input len =
  [ foldl applyButton 0 combination
  | let buttons = words input,
    combination <- replicateM len buttons
  ]
    & nub

applyButton :: Int -> String -> Int
applyButton val "[bksp]" = val `div` 10
applyButton val "[oct]" = read $ showOct val ""
applyButton val ('[' : a : '-' : '>' : b : ']' : []) =
  val
    & show
    & map (\x -> if x == a then b else x)
    & read
applyButton val ('[' : '/' : a : ']' : []) = val `div` (read [a])
applyButton val ('[' : '*' : a : ']' : []) = val * (read [a])
applyButton val ('[' : a : ']' : []) = val * 10 + (read [a])
