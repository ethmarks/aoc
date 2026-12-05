-- Advent of Code 2015 Day 2
--
-- Part 1: All numbers in the elves' list are in feet. How many total square
-- feet of wrapping paper should they order?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Text (Text, splitOn, unpack)
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.readFile "2015/2.txt"
  let parsed = map parse $ init $ splitOn "\n" input

  let part1 = sum $ map solve parsed

  print $ part1

solve :: [Int] -> Int
solve dims = (minimum sides) + sum (map (* 2) sides)
  where
    sides =
      [dims !! 0 * dims !! 1, dims !! 1 * dims !! 2, dims !! 2 * dims !! 0]

parse :: Text -> [Int]
parse str = map (read . unpack) $ splitOn "x" str
