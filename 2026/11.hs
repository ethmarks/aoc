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

  let instructions =
        input
          & lines
          & map parse

  let part1 =
        instructions
          & map run1
          & foldl' (\acc fn -> fn acc) 2026

  let part2 =
        instructions
          & map run2
          & foldr (\fn ranges -> merge (concatMap fn ranges)) [(2026, 2026)]
          & map (\(low, high) -> high - low + 1)
          & sum

  print part1
  print part2

type Range = (Int, Int)

type Arithmetic = ((Int -> Int -> Int), (Int -> Range -> Range))

type Comparison = ((Int -> Int -> Bool), ((Int -> Range -> Range), (Int -> Range -> Range)))

data Instruction
  = Unconditional Arithmetic Int
  | Conditional Arithmetic Int Comparison Int

solve1 :: [Int -> Int] -> Int -> Int
solve1 programs seed = foldl (\acc fn -> fn acc) seed programs

run1 :: Instruction -> Int -> Int
run1 (Unconditional op n) acc = (fst op) n acc
run1 (Conditional op n cond t) acc = if (fst cond) acc t then (fst op) n acc else acc

run2 :: Instruction -> Range -> [Range]
run2 (Unconditional op n) range = [(snd op) n range]
run2 (Conditional op n cond t) range = filter valid [trueBranch, falseBranch]
  where
    trueBranch = (fst $ snd cond) t $ (snd op) n range
    falseBranch = (snd $ snd cond) t range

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

parse :: String -> Instruction
parse line = case words line of
  ["acc", "=", "acc", "+", n] -> Unconditional ((+), undoPlus) (read n)
  ["acc", "=", n, "-", "acc"] -> Unconditional ((-), undoMinus) (read n)
  ["acc", "=", "acc", "+", n, "if", "acc", ">", t] ->
    Conditional ((+), undoPlus) (read n) ((>), (clampGt, clampGtInv)) (read t)
  ["acc", "=", "acc", "+", n, "if", "acc", "<", t] ->
    Conditional ((+), undoPlus) (read n) ((<), (clampLt, clampLtInv)) (read t)
  ["acc", "=", n, "-", "acc", "if", "acc", ">", t] ->
    Conditional ((-), undoMinus) (read n) ((>), (clampGt, clampGtInv)) (read t)
  ["acc", "=", n, "-", "acc", "if", "acc", "<", t] ->
    Conditional ((-), undoMinus) (read n) ((<), (clampLt, clampLtInv)) (read t)

undoPlus, undoMinus :: Int -> Range -> Range
undoPlus n (low, high) = (low - n, high - n) -- acc + n
undoMinus n (low, high) = (n - high, n - low) -- n - acc

clampGt, clampLt, clampGtInv, clampLtInv :: Int -> Range -> Range
clampGt n (low, high) = (max low (n + 1), high) -- acc > n
clampLt n (low, high) = (low, min high (n - 1)) -- acc < n
clampGtInv n (low, high) = (low, min high n) -- acc <= n
clampLtInv n (low, high) = (max low n, high) -- acc >= n
