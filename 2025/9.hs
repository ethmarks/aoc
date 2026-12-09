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
import Data.IntMap qualified as IM
import Data.List (nub, sort, sortOn, tails)
import Data.Ord (Down (..))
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
    & candidates toC
    & sortOn (Down . snd)
    & filter (checkRect outside . fst)
    & (\(x : _) -> x)
    & snd
  where
    cxs = compress . map fst $ reds
    cys = compress . map snd $ reds
    toC (x, y) = (cxs IM.! x, cys IM.! y)
    cReds = map toC reds

    maxs = (IM.size cxs - 1, IM.size cys - 1)
    blocked = greens cReds
    outside = flood maxs blocked [(0, 0)]

candidates :: (Pos -> Pos) -> [Pos] -> [((Pos, Pos), Int)]
candidates toC reds =
  [ ((toC a, toC b), area a b)
  | (a : rest) <- tails reds,
    b <- rest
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

compress :: [Int] -> IM.IntMap Int
compress xs =
  -- using xs because it's standard, but it could also be ys
  xs
    & concatMap (\x -> [x, x + 1])
    & sort
    & nub
    & (\sorted -> (minimum sorted - 1) : sorted)
    & flip zip [0 ..]
    & IM.fromList

greens :: [Pos] -> S.Set Pos
greens cReds = S.fromList $ concatMap segment pairs
  where
    pairs = zip cReds (drop 1 cReds ++ take 1 cReds)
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
neighbors :: Pos -> [Pos]
neighbors (x, y) = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
