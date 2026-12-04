-- Advent of Code 2026 Day 4
--
-- Part 1: Figure out the fewest number of instructions required to reprint
-- each barcode in the list. What is the total number of required instructions?
--
-- Part 2: What is the fewest number of instructions required to reprint the
-- single giant barcode?
--

import Control.Monad (join, replicateM)
import Data.Function ((&))
import Data.List (find)

main :: IO ()
main = do
  input <- readFile "2026/4.txt"

  let part1 =
        input
          & lines
          & map solve
          & map length
          & sum

  let part2 =
        input
          & lines
          & join
          & solve
          & length

  print part1
  print part2

solve :: String -> String
solve barcode = case find (check barcode) allPrograms of
  Just x -> x
  Nothing -> error "no matching program was found, somehow"

check :: String -> String -> Bool
check barcode program = and $ zipWith checkDigit barcode (cycle program)

checkDigit :: Char -> Char -> Bool
checkDigit '?' _ = True
checkDigit b p = b == p

allPrograms :: [String]
allPrograms =
  [ xs
  | len <- [1 ..],
    xs <- replicateM len "roygbv"
  ]
