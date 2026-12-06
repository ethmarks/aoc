-- Advent of Code 2026 Day 5
--
-- Part 1: Considering just the buttons on the Elves' fancy microwave, what is
-- the sum of every number reachable in at most three button presses?
--
-- Part 2: What is the sum of every number reachable in any number of button
-- presses?
--

import Data.Function ((&))
import Data.IntSet qualified as IS
import Data.List (find)
import Data.Maybe (fromJust)
import Numeric (showOct)

main :: IO ()
main = do
  input <- getContents
  let buttons = words input
  let layers = iterate (expand buttons) (IS.singleton 0, IS.singleton 0)

  let part1 = layers !! 3 & fst & IS.toList & sum
  let part2 =
        layers
          & find (IS.null . snd)
          & fromJust
          & fst
          & IS.foldl' (+) 0

  print part1
  print part2

step :: [String] -> Int -> [Int]
step buttons val =
  [ res
  | button <- buttons,
    let res = press val button,
    res <= 9999
  ]

expand :: [String] -> (IS.IntSet, IS.IntSet) -> (IS.IntSet, IS.IntSet)
expand buttons (seen, frontier) = (IS.union seen next, next)
  where
    candidates = IS.fromList (concatMap (step buttons) (IS.toList frontier))
    next = IS.difference candidates seen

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
press _ _ = error "unable to parse button"
