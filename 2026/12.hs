-- Advent of Code 2026 Day 12
--
-- Part 1: Then, what is the fewest steps required to get from any empty space
-- in the leftmost column to any empty space in the rightmost column?
--

import Data.Function ((&))
import Data.List (groupBy, tails)
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Tuple (swap)

main :: IO ()
main = do
  input <- getContents

  let rooms =
        input
          & parse
          & M.map solveMundane

  print rooms

data Room = Room
  { rooms :: [[Char]],
    walls :: S.Set Pos,
    mundane :: Distances
  }
  deriving (Show, Eq)

-- mapping start and end positions to distances
type Distances = M.Map (Pos, Pos) Int

type Rooms = M.Map Char Room

type Pos = (Int, Int)

solveMundane :: Room -> Room
solveMundane room = room {mundane = solvedPairs}
  where
    size = length $ rooms room
    port = getPorts size
    pairs = [(a, b) | (a : bs) <- tails port, b <- bs]

    solvedPairs :: Distances
    solvedPairs =
      pairs
        & map (\pair@(start, end) -> (pair, bfs size (walls room) end start))
        & concatMap
          ( \(edge, depth) ->
              maybe [] (\d -> [(edge, d), (swap edge, d)]) depth
          )
        & M.fromList

getPorts :: Int -> [Pos]
getPorts size = [(0, mid), (end, mid), (mid, 0), (mid, end)]
  where
    mid = size `div` 2
    end = size - 1

bfs :: Int -> S.Set Pos -> Pos -> Pos -> Maybe Int
bfs size walls end start = go (S.singleton start) (S.singleton start) 0
  where
    go :: S.Set Pos -> S.Set Pos -> Int -> Maybe Int
    go visited frontier depth
      | S.null frontier = Nothing
      | S.member end frontier = Just depth
      | otherwise = go (S.union visited nexts) nexts (depth + 1)
      where
        nexts :: S.Set Pos
        nexts =
          frontier
            & S.toList
            & concatMap neighbors
            & S.fromList
            & flip S.difference visited
            & flip S.difference walls

    inBounds :: Pos -> Bool
    inBounds (x, y) = x >= 0 && x < size && y >= 0 && y < size

    neighbors :: Pos -> [Pos]
    neighbors (x, y) =
      [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]
        & filter inBounds

parse :: String -> Rooms
parse input =
  input
    & lines
    & blocks
    & go
    & M.fromList
  where
    blocks :: [String] -> [[String]]
    blocks liness =
      liness
        & groupBy (\a b -> null a == null b)
        & filter (not . all null)

    go :: [[String]] -> [(Char, Room)]
    go [] = []
    go ([header] : recursive : mundane : rest) =
      (header !! 6, Room recursive (parseWalls mundane) M.empty) : go rest
    go _ = error "bleh"

    parseWalls :: [String] -> S.Set Pos
    parseWalls grid =
      S.fromList
        [ (x, y)
        | (y, row) <- zip [0 ..] grid,
          (x, '#') <- zip [0 ..] row
        ]
