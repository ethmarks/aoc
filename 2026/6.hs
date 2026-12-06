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
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.readFile "2026/6.txt"
  let connections = foldl' parse M.empty (T.lines input)

  let row0 = firstRow connections
  let grid :: Grid =
        iterate (nextRow connections) (S.fromList row0, row0)
          & take (length row0)
          & map snd
          & coordify
          & concat
          & M.fromList

  let part1 =
        grid
          & M.filter (== (midpoint, midpoint))
          & M.findMin
          & fst
        where
          midpoint = (length row0 - 1) `div` 2

  let part2 = shift p2026
        where
          p2 = grid M.! "2"
          p3 = grid M.! "3"
          p2026 = grid M.! "2026"

          transforms = map (\sym -> transform sym grid) symmetries
          -- running out of synonyms for "transform" lol
          Just shift = find (\move -> move p2 == (29, 59) && move p3 == (56, 35)) transforms

  print part1
  print part2

type Coord = (Int, Int)

type Grid = M.Map T.Text Coord

type Symmetry = Coord -> Coord

type Transform = Coord -> Coord

symmetries :: [Symmetry]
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

transform :: Symmetry -> Grid -> Transform
transform sym grid = \p -> let (x, y) = sym p in (x + dx, y + dy)
  where
    (x1, y1) = sym $ grid M.! "1"
    (dx, dy) = (47 - x1, 30 - y1)

nextRow :: Connections -> (S.Set T.Text, [T.Text]) -> (S.Set T.Text, [T.Text])
nextRow connections (placed, prevRow) = (placedNext, rowNext)
  where
    down x = placed & S.difference (connections M.! x) & S.findMin
    rowNext = map down prevRow
    placedNext = S.union placed (S.fromList rowNext)

coordify :: [[a]] -> [[(a, (Int, Int))]]
coordify list =
  [ [(cell, (r, c)) | (c, cell) <- zip [0 ..] row]
  | (r, row) <- zip [0 ..] list
  ]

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

type Connections = M.Map T.Text (S.Set T.Text)

parse :: Connections -> T.Text -> Connections
parse acc line =
  foldr (\connect acc -> M.insertWith S.union connect (S.singleton node) acc) acc' connects
  where
    [node, rhs] = T.splitOn "-" line
    connects = T.splitOn "," rhs
    acc' = M.insertWith S.union node (S.fromList connects) acc

-- my original algorithm for part 1, when I was procrastinating on building the
-- grid because I didn't think I needed to
peel :: Connections -> T.Text
peel connections =
  connections
    & iterate step
    & dropWhile (\map -> M.size map > 1)
    & hd
    & M.findMin
    & fst
  where
    step :: Connections -> Connections
    step m = M.map (S.intersection alive) filtered
      where
        filtered = M.filter (\set -> S.size set == 4) m
        alive = M.keysSet filtered

-- if -Wall doesn't want me to use `head`, ill just make my own :/
hd :: [a] -> a
hd [] = error "empty list passed to head"
hd (x : _) = x
