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
import Data.List (find, transpose)

main :: IO ()
main = do
  input <- readFile "2026/4.txt"

  let part1 =
        input
          & lines
          & map solve
          & sum

  let part2 =
        input
          & lines
          & join
          & solve

  print part1
  print part2

solve :: String -> Int
solve barcode = case find (checkLen barcode) [1 ..] of
  Just x -> x
  Nothing -> error "no matching program was found, somehow"

checkLen :: String -> Int -> Bool
checkLen barcode len = all checkChunk (transpose $ chunks barcode len)

checkChunk :: String -> Bool
checkChunk = allEqual . filter (/= '?')

allEqual :: (Eq a) => [a] -> Bool
allEqual [] = True
allEqual (x : xs) = all (== x) xs

chunks :: String -> Int -> [String]
chunks [] _ = []
chunks barcode len = take len barcode : chunks (drop len barcode) len

-- brute force method, which is much more fun, but O(6^n)
solveBrute :: String -> Int
solveBrute barcode = case find (checkProgram barcode) allPrograms of
  Just x -> length x
  Nothing -> error "no matching program was found, somehow"

checkProgram :: String -> String -> Bool
checkProgram barcode program = and $ zipWith checkDigit barcode (cycle program)

checkDigit :: Char -> Char -> Bool
checkDigit '?' _ = True
checkDigit b p = b == p

allPrograms :: [String]
allPrograms =
  [ xs
  | len <- [1 ..],
    xs <- replicateM len "roygbv"
  ]
