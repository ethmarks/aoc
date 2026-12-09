-- Advent of Code 2025 Day 9
--
-- Part 1: Using two red tiles as opposite corners, what is the largest area of any rectangle you can make?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.getContents
  let squares = map parse $ T.lines input

  let part1 = solve squares

  print part1

type Square = (Int, Int)

parse :: T.Text -> Square
parse str = (x, y)
  where
    [x, y] = map (read . T.unpack) (take 2 $ T.splitOn "," str)

solve :: [Square] -> Int
solve squares =
  maximum
    [ (abs (bx - ax) + 1) * (abs (by - ay) + 1)
    | (ax, ay) <- squares,
      (bx, by) <- squares
    ]
