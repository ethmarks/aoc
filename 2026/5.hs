-- Advent of Code 2026 Day 5
--
-- Part 1: Considering just the buttons on the Elves' fancy microwave, what is
-- the sum of every number reachable in at most three button presses?
--
-- Part 2: What is the sum of every number reachable in any number of button
-- presses?
--

import Control.Monad (replicateM)
import Data.Function ((&))
import Data.List (nub, (\\))
import Numeric (showOct)

main :: IO ()
main = do
  input <- readFile "2026/5.txt"
  let buttons = words input

  let part1 = solve1 buttons
  let part2 = solve2 buttons

  print part1
  print part2

solve1 :: [String] -> Int
solve1 buttons =
  [ foldl press 0 combination
  | combination <- replicateM 3 buttons
  ]
    & nub
    & sum

solve2 :: [String] -> Int
solve2 buttons =
  ([0], [0])
    & iterate (expand buttons)
    & dropWhile (not . null . snd)
    & (\(x : xs) -> x)
    & fst
    & sum

step :: [String] -> Int -> [Int]
step buttons val =
  [ res
  | button <- buttons,
    let res = press val button,
    res <= 9999
  ]

expand :: [String] -> ([Int], [Int]) -> ([Int], [Int])
expand buttons (seen, frontier) = (seen ++ next, next)
  where
    next = nub (concatMap (step buttons) frontier) \\ seen

press :: Int -> String -> Int
press val "[bksp]" = val `div` 10
press val "[oct]" = read $ showOct val ""
press val ('[' : a : '-' : '>' : b : ']' : []) =
  val
    & show
    & map (\x -> if x == a then b else x)
    & read
press val ('[' : '/' : a : ']' : []) = val `div` (read [a])
press val ('[' : '*' : a : ']' : []) = val * (read [a])
press val ('[' : a : ']' : []) = val * 10 + (read [a])
