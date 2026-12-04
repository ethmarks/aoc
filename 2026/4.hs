-- Advent of Code 2026 Day 4
--
-- Part 1: Figure out the fewest number of instructions required to reprint
-- each barcode in the list. What is the total number of required instructions?
--

import Control.Monad (join, replicateM)
import Data.Function ((&))
import Data.List (elemIndex, find)
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/4.txt"

  let part1 =
        input
          & lines
          & map solve
          & map length
          & sum
  print part1

solve :: String -> String
solve barcode = case find (check barcode) allPrograms of
  Just x -> x
  Nothing -> error "no matching program was found, somehow"

check :: String -> String -> Bool
check barcode program = and $ zipWith checkDigit barcode (cycle program)

checkDigit :: Char -> Char -> Bool
checkDigit '?' _ = True -- zero means question mark wildcard
checkDigit b p = b == p

allPrograms :: [String]
allPrograms =
  [ xs
  | length <- [1 ..],
    xs <- replicateM length "roygbv"
  ]
