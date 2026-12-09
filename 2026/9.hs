-- Advent of Code 2026 Day 9
--
-- Part 1: Deduce the shapes of as many damaged traces as you can on the soft
-- serve machine's mainboard. How many microseconds would it take to print a
-- partially-repaired mainboard with as many traces as you can deduce?
--

import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- getContents

  let grid = map (mapMaybe parse) $ lines input

  print grid

type Grid = [[Tile]]

data Tile
  = Obstruction -- #
  | Trace -- .
  | Vertical
  | Horizontal -- -
  | TopLeft -- F
  | TopRight -- 7
  | BottomLeft -- L
  | BottomRight -- J
  deriving (Show, Eq, Ord, Enum, Bounded)

parse :: Char -> Maybe Tile
parse '#' = Just Obstruction
parse '.' = Just Trace
parse '|' = Just Vertical
parse '-' = Just Horizontal
parse 'F' = Just TopLeft
parse '7' = Just TopRight
parse 'L' = Just BottomLeft
parse 'J' = Just BottomRight
parse _ = Nothing

-- up down left right
type Socket = (Int, Int, Int, Int)

socket :: Tile -> Socket
socket Obstruction = (0, 0, 0, 0)
socket Trace = (1, 1, 1, 1)
socket Vertical = (1, 1, 0, 0)
socket Horizontal = (0, 0, 1, 1)
socket TopLeft = (0, 1, 0, 1)
socket TopRight = (0, 1, 1, 0)
socket BottomLeft = (1, 0, 0, 1)
socket BottomRight = (1, 0, 1, 0)

superposition :: Tile -> [Tile]
superposition Trace = [Vertical, Horizontal, TopLeft, TopRight, BottomLeft, BottomRight]
superposition a = [a]

microseconds :: Tile -> Int
microseconds Obstruction = 0
microseconds Trace = error "can't print trace"
microseconds Vertical = 2
microseconds Horizontal = 3
microseconds TopLeft = 4
microseconds TopRight = 7
microseconds BottomLeft = 11
microseconds BottomRight = 13
