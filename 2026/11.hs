-- Advent of Code 2026 Day 11
--
-- Part 1: What location ID does the logistics software report for item number
-- 2026?
--
-- Part 2: How many location IDs produce item number 2026?
--

import Data.Function ((&))
import Data.List (sort)

main :: IO ()
main = do
  input <- getContents

  let part1 =
        input
          & lines
          & map run1
          & foldl (\acc fn -> fn acc) 2026

  let part2 =
        input
          & lines
          & map run2
          & foldr (\fn ranges -> merge (concatMap fn ranges)) [(2026, 2026)]
          & map (\(low, high) -> high - low + 1)
          & sum

  print part1
  print part2

type Range = (Int, Int)

solve1 :: [Int -> Int] -> Int -> Int
solve1 programs seed = foldl (\acc fn -> fn acc) seed programs

run1 :: String -> Int -> Int
run1 line acc = case words line of
  ["acc", "=", "acc", "+", n] ->
    acc + read n
  ["acc", "=", n, "-", "acc"] ->
    read n - acc
  ["acc", "=", "acc", "+", n, "if", "acc", op, t] ->
    if readComparison op acc (read t) then acc + read n else acc
  ["acc", "=", n, "-", "acc", "if", "acc", op, t] ->
    if readComparison op acc (read t) then read n - acc else acc

readComparison ">" = (>)
readComparison "<" = (<)

run2 :: String -> Range -> [Range]
run2 line range = case words line of
  ["acc", "=", "acc", "+", n] ->
    [undoPlus (read n) range]
  ["acc", "=", n, "-", "acc"] ->
    [undoMinus (read n) range]
  ["acc", "=", "acc", "+", n, "if", "acc", op, t] ->
    filter valid [trueBranch, falseBranch]
    where
      mathed = undoPlus (read n) range
      trueBranch = (clamp op (read t)) mathed
      falseBranch = (clampInv op (read t)) range
  ["acc", "=", n, "-", "acc", "if", "acc", op, t] ->
    filter valid [trueBranch, falseBranch]
    where
      mathed = undoMinus (read n) range
      trueBranch = (clamp op (read t)) mathed
      falseBranch = (clampInv op (read t)) range

-- acc + n
undoPlus :: Int -> Range -> Range
undoPlus n (low, high) = (low - n, high - n)

-- n - acc
undoMinus :: Int -> Range -> Range
undoMinus n (low, high) = (n - high, n - low)

clamp :: String -> Int -> Range -> Range
clamp ">" n (low, high) = (max low (n + 1), high) -- acc > n
clamp "<" n (low, high) = (low, min high (n - 1)) -- acc < n

clampInv :: String -> Int -> Range -> Range
clampInv ">" n (low, high) = (low, min high n) -- acc <= n
clampInv "<" n (low, high) = (max low n, high) -- acc >= n

valid :: Range -> Bool
valid (low, high) = low <= high

-- merges all adjacent ranges
merge :: [Range] -> [Range]
merge = go . sort
  where
    go [] = []
    go [r] = [r]
    go ((low1, high1) : (low2, high2) : rest)
      | high1 + 1 >= low2 = go ((low1, max high1 high2) : rest)
      | otherwise = (low1, high1) : go ((low2, high2) : rest)
