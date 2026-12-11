-- Advent of Code 2026 Day 11
--
-- Part 1: What location ID does the logistics software report for item number
-- 2026?
--

import Data.Function ((&))

main :: IO ()
main = do
  input <- getContents

  let programs = map run (lines input)

  let part1 = foldl (\acc fn -> fn acc) 2026 programs

  print part1

run :: String -> Int -> Int
run line acc = case words line of
  ["acc", "=", "acc", "+", n] ->
    acc + read n
  ["acc", "=", n, "-", "acc"] ->
    read n - acc
  ["acc", "=", "acc", "+", n, "if", "acc", op, t] ->
    if readComparison op acc (read t) then acc + read n else acc
  ["acc", "=", n, "-", "acc", "if", "acc", op, t] ->
    if readComparison op acc (read t) then read n - acc else acc
  _ -> error "bleh"

readComparison ">" = (>)
readComparison "<" = (<)
readComparison x = error x
