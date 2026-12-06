-- Advent of Code 2026 Day 6
--
-- Part 1: Analyze the wire connections described in the instruction manual.
-- What is the ID of the light which is exactly in the middle of the grid?
--
-- Part 2: Once the lighting system is correctly positioned, what are the
-- coordinates of the light with ID 2026?
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Function ((&))
import Data.List (find)
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.getContents

  let connections = foldl' parse M.empty (T.lines input)
  let row0 = firstRow connections
  let rows =
        iterate (nextRow connections) (S.fromList row0, row0)
          & take (length row0)
          & map snd
  let grid :: Grid =
        M.fromList
          [ (cell, (r, c))
          | (r, row) <- zip [0 ..] rows,
            (c, cell) <- zip [0 ..] row
          ]

  let part1 = rows !! midpoint !! midpoint
        where
          midpoint = (length row0 - 1) `div` 2

  let part2 = transform (grid M.! "2026")
        where
          p1 = grid M.! "1"
          p2 = grid M.! "2"
          p3 = grid M.! "3"
          transform =
            symmetries
              & map (apply p1)
              & find (\t -> t p2 == (29, 59) && t p3 == (56, 35))
              & fromJust

  putStrLn $ T.unpack part1
  putStrLn $ show (fst part2) ++ "," ++ show (snd part2)

type Grid = M.Map T.Text (Int, Int)

type Transform = (Int, Int) -> (Int, Int)

type Connections = M.Map T.Text (S.Set T.Text)

symmetries :: [Transform]
symmetries =
  [ \(r, c) -> (r, c),
    \(r, c) -> (r, -c),
    \(r, c) -> (-r, c),
    \(r, c) -> (-r, -c),
    \(r, c) -> (c, r),
    \(r, c) -> (c, -r),
    \(r, c) -> (-c, r),
    \(r, c) -> (-c, -r)
  ]

-- applies the symmetry, then shifts each point so that the "1" node is
-- correctly positioned
apply :: (Int, Int) -> Transform -> Transform
apply p1 sym p = (x + dx, y + dy)
  where
    (x, y) = sym p
    (x1, y1) = sym p1
    (dx, dy) = (47 - x1, 30 - y1)

nextRow :: Connections -> (S.Set T.Text, [T.Text]) -> (S.Set T.Text, [T.Text])
nextRow connections (placed, prevRow) = (placedNext, rowNext)
  where
    down x = placed & S.difference (connections M.! x) & S.findMin
    rowNext = map down prevRow
    placedNext = S.union placed (S.fromList rowNext)

firstRow :: Connections -> [T.Text]
firstRow connections = reverse (go [c1, c0])
  where
    (c0, c0Neighbors) =
      connections
        & M.filter (\s -> S.size s == 2)
        & M.findMin
    c1 = S.findMin c0Neighbors

    degree node = S.size (connections M.! node)

    go (curr : visited)
      | degree curr == 2 = curr : visited
      | otherwise = go (next : curr : visited)
      where
        neighbors = S.toList (connections M.! curr)
        Just next = find (\n -> n `notElem` visited && degree n <= 3) neighbors

parse :: Connections -> T.Text -> Connections
parse acc line =
  foldr (\connect acc -> M.insertWith S.union connect (S.singleton node) acc) acc' connects
  where
    [node, rhs] = T.splitOn "-" line
    connects = T.splitOn "," rhs
    acc' = M.insertWith S.union node (S.fromList connects) acc

-- my original algorithm for part 1, when I was procrastinating on building the
-- grid because I didn't think I needed to
peel :: Connections -> Maybe T.Text
peel connections =
  connections
    & iterate step
    & find ((== 1) . M.size)
    & fmap (fst . M.findMin)
  where
    step :: Connections -> Connections
    step m = M.map (S.intersection alive) filtered
      where
        filtered = M.filter ((== 4) . S.size) m
        alive = M.keysSet filtered
