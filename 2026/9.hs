-- Advent of Code 2026 Day 9
--
-- Part 1: Deduce the shapes of as many damaged traces as you can on the soft
-- serve machine's mainboard. How many microseconds would it take to print a
-- partially-repaired mainboard with as many traces as you can deduce?
--
{-# LANGUAGE LambdaCase #-}

import Data.Function ((&))
import Data.Map qualified as M
import Data.Maybe (fromJust, mapMaybe)

main :: IO ()
main = do
  input <- getContents

  let wave = parse input

  let part1 = solve1 wave

  print part1

type Coord = (Int, Int)

type Wave = M.Map Coord [Tile]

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

solve1 :: Wave -> Int
solve1 wave =
  wave
    & iterate (\w -> M.mapWithKey (step w) w)
    & (\x -> zip x (drop 1 x))
    & dropWhile (uncurry (/=))
    & (\(x : _) -> x) -- head
    & fst
    & M.toList
    & map cost
    & sum

parse :: String -> Wave
parse input =
  M.fromList
    [ ((r, c), superposition tile)
    | (r, line) <- zip [0 ..] (lines input),
      (c, char) <- zip [0 ..] line,
      Just tile <- [parseChar char]
    ]
  where
    parseChar :: Char -> Maybe Tile
    parseChar = \case
      '#' -> Just Obstruction
      '.' -> Just Trace
      '|' -> Just Vertical
      '-' -> Just Horizontal
      'F' -> Just TopLeft
      '7' -> Just TopRight
      'L' -> Just BottomLeft
      'J' -> Just BottomRight
      _ -> Nothing

step :: Wave -> Coord -> [Tile] -> [Tile]
step _ _ [tile] = [tile]
step wave (r, c) candidates = filter compatible candidates
  where
    compatible :: Tile -> Bool
    compatible tile = all (matches tile) directions

    matches :: Tile -> (Coord, Socket -> Int, Socket -> Int) -> Bool
    matches tile ((dr, dc), thisSocket, neighborSocket) =
      case M.lookup (r + dr, c + dc) wave of
        Nothing -> thisVal == 0
        Just neighbors -> thisVal `elem` map (neighborSocket . socket) neighbors
      where
        thisVal = thisSocket (socket tile)

-- all the directions that have to match for two tiles to be compatible
directions :: [(Coord, Socket -> Int, Socket -> Int)]
directions =
  [ ((-1, 0), up, down),
    ((1, 0), down, up),
    ((0, -1), left, right),
    ((0, 1), right, left)
  ]

-- up down left right
data Socket = Socket
  { up :: Int,
    down :: Int,
    left :: Int,
    right :: Int
  }

socket :: Tile -> Socket
socket = \case
  Obstruction -> Socket 0 0 0 0
  Trace -> Socket 1 1 1 1
  Vertical -> Socket 1 1 0 0
  Horizontal -> Socket 0 0 1 1
  TopLeft -> Socket 0 1 0 1
  TopRight -> Socket 0 1 1 0
  BottomLeft -> Socket 1 0 0 1
  BottomRight -> Socket 1 0 1 0

superposition :: Tile -> [Tile]
superposition Trace = [Vertical, Horizontal, TopLeft, TopRight, BottomLeft, BottomRight]
superposition a = [a]

cost :: (Coord, [Tile]) -> Int
cost ((r, c), [tile]) = 1 + r + 1000 * c * microseconds tile
cost (_, _) = 0

microseconds :: Tile -> Int
microseconds = \case
  Obstruction -> 0
  Trace -> 0
  Vertical -> 2
  Horizontal -> 3
  TopLeft -> 5
  TopRight -> 7
  BottomLeft -> 11
  BottomRight -> 13
