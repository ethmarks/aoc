-- Advent of Code 2015 Day 2
--
-- Part 1: All numbers in the elves' list are in feet. How many total square
-- feet of wrapping paper should they order?
--
-- Part 2: How many total feet of ribbon should they order?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Function ((&))
import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Text.Read (readMaybe)

main :: IO ()
main = do
  input <- TIO.readFile "2015/2.txt"
  let dims =
        input
          & T.lines
          & mapMaybe (traverse (readMaybe . T.unpack) . T.splitOn "x")

  let part1 = sum $ map solve1 dims
  let part2 = sum $ map solve2 dims

  print part1
  print part2

solve1 :: [Int] -> Int
solve1 [l, w, h] =
  sides
    & map (* 2)
    & sum
    & (+) (minimum sides)
  where
    sides = [l * w, w * h, h * l]

solve2 :: [Int] -> Int
solve2 dims =
  dims
    & sort
    & take 2
    & map (* 2)
    & sum
    & (+) (product dims)
