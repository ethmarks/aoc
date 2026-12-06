-- Advent of Code 2026 Day 6
--
-- Part 1:
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Function ((&))
import Data.List (find)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.readFile "2026/6.txt"
  let connections = foldl' parse M.empty (T.lines input)

  let part1 =
        connections
          & iterate peel
          & dropWhile (\map -> M.size map > 1)
          & (\(x : _) -> x)
          & M.toList
          & (\(x : _) -> x)
          & fst

  let part2 = grid
        where
          row0 = firstRow connections
          placed = S.fromList row0

          grid :: Grid
          grid =
            iterate (nextRow connections) (placed, row0)
              & take (length row0)
              & map snd
              & zipWith (\rowIdx row -> zipWith (\colIdx cell -> (cell, (rowIdx, colIdx))) [0 ..] row) [0 ..]
              & concat
              & M.fromList

  print part1
  print part2

type Grid = M.Map T.Text (Int, Int)

nextRow :: Connections -> (S.Set T.Text, [T.Text]) -> (S.Set T.Text, [T.Text])
nextRow connections (placed, prevRow) = (placedNext, rowNext)
  where
    down x = placed & S.difference (connections M.! x) & S.findMin
    rowNext = map down prevRow
    placedNext = S.union placed (S.fromList rowNext)

firstRow :: Connections -> [T.Text]
firstRow connections = reverse (go [c1, c0])
  where
    (c0, c0Neighbors) = connections & M.filter (\s -> S.size s == 2) & M.findMin
    c1 = S.findMin c0Neighbors

    degree node = S.size (connections M.! node)

    go (curr : visited)
      | degree curr == 2 = curr : visited
      | otherwise = go (next : curr : visited)
      where
        neighbors = S.toList (connections M.! curr)
        Just next = find (\n -> n `notElem` visited && degree n <= 3) neighbors

type Connections = M.Map T.Text (S.Set T.Text)

peel :: Connections -> Connections
peel m = M.map (S.intersection alive) filtered
  where
    filtered = M.filter (\set -> S.size set == 4) m
    alive = M.keysSet filtered

parse :: Connections -> T.Text -> Connections
parse acc line =
  foldr (\acc connect -> M.insertWith S.union acc (S.singleton node) connect) acc' connects
  where
    [node, rhs] = T.splitOn "-" line
    connects = T.splitOn "," rhs
    acc' = M.insertWith S.union node (S.fromList connects) acc
