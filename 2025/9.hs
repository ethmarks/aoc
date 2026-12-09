-- Advent of Code 2025 Day 9
--
-- Part 1: Using two red tiles as opposite corners, what is the largest area of
-- any rectangle you can make?
--
-- Part 2: Using two red tiles as opposite corners, what is the largest area of
-- any rectangle you can make using only red and green tiles?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Function ((&))
import Data.List (sortOn)
import Data.Ord (Down (..), comparing)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.getContents
  let reds = map parse $ T.lines input

  let part1 = solve1 reds
  let part2 = solve2 reds

  print part1
  print part2

type Pos = (Int, Int)

parse :: T.Text -> Pos
parse str = (x, y)
  where
    [x, y] = map (read . T.unpack) (take 2 $ T.splitOn "," str)

solve1 :: [Pos] -> Int
solve1 reds =
  maximum
    [ (abs (bx - ax) + 1) * (abs (by - ay) + 1)
    | (ax, ay) <- reds,
      (bx, by) <- reds
    ]

solve2 :: [Pos] -> Int
solve2 reds =
  reds
    & candidates
    & sortOn (Down . snd)
    & filter ((checkRect outside) . fst)
    & (\(x : _) -> x)
    & snd
  where
    maxs = maxVals reds
    blocked = border reds
    outside = flood maxs blocked [(0, 0)]

candidates :: [Pos] -> [((Pos, Pos), Int)]
candidates reds =
  [ ((a, b), area a b)
  | a <- reds,
    b <- reds
  ]

area :: Pos -> Pos -> Int
area (ax, ay) (bx, by) = (abs (bx - ax) + 1) * (abs (by - ay) + 1)

checkRect :: S.Set Pos -> (Pos, Pos) -> Bool
checkRect outside ((ax, ay), (bx, by)) =
  not $
    or
      [ S.member (x, y) outside
      | x <- [min ax bx .. max ax bx],
        y <- [min ay by .. max ay by]
      ]

maxVals :: [Pos] -> (Int, Int)
maxVals reds = (maxX, maxY)
  where
    maxX = maximum $ map (fst) reds
    maxY = maximum $ map (snd) reds

border :: [Pos] -> S.Set Pos
border reds = S.fromList $ concatMap segment pairs
  where
    pairs = zip reds (drop 1 reds ++ take 1 reds)
    segment :: (Pos, Pos) -> [Pos]
    segment ((ax, ay), (bx, by))
      | ax == bx = [(ax, y) | y <- [min ay by .. max ay by]]
      | ay == by = [(x, ay) | x <- [min ax bx .. max ax bx]]
      | otherwise = error "diagonal found"

-- there's probably a smarter way to do this than flood fill, but I can't think
-- of it
flood :: Pos -> S.Set Pos -> [Pos] -> S.Set Pos
flood (maxX, maxY) blocked starts = go (S.fromList starts) starts
  where
    inBounds (x, y) = x >= 0 && x <= maxX && y >= 0 && y <= maxY

    go :: S.Set Pos -> [Pos] -> S.Set Pos
    go visited [] = visited
    go visited (p : frontier) = go visited' (nexts ++ frontier)
      where
        nexts =
          [ n
          | n <- neighbors p,
            inBounds n,
            S.notMember n blocked,
            S.notMember n visited
          ]
        visited' = S.union visited $ S.fromList nexts

-- we all love Von Neumann neighborhood
neighbors (x, y) = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
