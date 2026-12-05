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
  let layers = iterate (expand buttons) ([0], [0])

  let part1 = layers !! 3 & fst & sum
  let part2 =
        layers
          & dropWhile (not . null . snd)
          & (\(x : _) -> x)
          & fst
          & sum

  print part1
  print part2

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
