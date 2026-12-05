-- Advent of Code 2015 Day 2
--
-- Part 1: All numbers in the elves' list are in feet. How many total square
-- feet of wrapping paper should they order?
--
-- Part 2: How many total feet of ribbon should they order?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.List (sort)
import Data.Text (Text, splitOn, unpack)
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.readFile "2015/2.txt"
  let parsed = map parse $ init $ splitOn "\n" input

  let part1 = sum $ map solve1 parsed
  let part2 = sum $ map solve2 parsed

  print $ part1
  print $ part2

solve1 :: [Int] -> Int
solve1 dims = (minimum sides) + sum (map (* 2) sides)
  where
    sides =
      [dims !! 0 * dims !! 1, dims !! 1 * dims !! 2, dims !! 2 * dims !! 0]

solve2 :: [Int] -> Int
solve2 dims = bow + ((sorted !! 0) * 2 + (sorted !! 1) * 2)
  where
    sorted = sort dims
    bow = product dims

parse :: Text -> [Int]
parse str = map (read . unpack) $ splitOn "x" str
