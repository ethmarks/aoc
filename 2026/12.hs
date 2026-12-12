-- Advent of Code 2026 Day 12
--
-- Part 1: Then, what is the fewest steps required to get from any empty space
-- in the leftmost column to any empty space in the rightmost column?
--

import Data.Function ((&))
import Data.List (groupBy)
import Data.Map qualified as M
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents

  let rooms = parse input

  print rooms

data Room = Room {rooms :: [String], walls :: S.Set Pos}
  deriving (Show, Eq)

type Rooms = M.Map Char Room

type Pos = (Int, Int)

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
      (header !! 6, Room recursive (parseWalls mundane)) : go rest
    go _ = error "bleh"

    parseWalls :: [String] -> S.Set Pos
    parseWalls grid =
      S.fromList
        [ (x, y)
        | (y, row) <- zip [0 ..] grid,
          (x, '#') <- zip [0 ..] row
        ]
