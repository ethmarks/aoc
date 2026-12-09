-- Advent of Code 2026 Day 9
--
-- Part 1: Deduce the shapes of as many damaged traces as you can on the soft
-- serve machine's mainboard. How many microseconds would it take to print a
-- partially-repaired mainboard with as many traces as you can deduce?
--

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
    & (\(x : _) -> x)
    & fst
    & M.toList
    & map (\(coord, superpos) -> cost coord superpos)
    & sum

parse :: String -> Wave
parse input =
  M.fromList
    [ ((r, c), superpos)
    | (r, line) <- zip [0 ..] (lines input),
      (c, char) <- zip [0 ..] line,
      let tile = parseChar char,
      tile /= Nothing,
      let superpos = superposition $ fromJust tile
    ]
  where
    parseChar :: Char -> Maybe Tile
    parseChar '#' = Just Obstruction
    parseChar '.' = Just Trace
    parseChar '|' = Just Vertical
    parseChar '-' = Just Horizontal
    parseChar 'F' = Just TopLeft
    parseChar '7' = Just TopRight
    parseChar 'L' = Just BottomLeft
    parseChar 'J' = Just BottomRight
    parseChar _ = Nothing

step :: Wave -> Coord -> [Tile] -> [Tile]
step _ _ [Obstruction] = [Obstruction]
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
  where
    up, down, left, right :: Socket -> Int
    up (u, _, _, _) = u
    down (_, d, _, _) = d
    left (_, _, l, _) = l
    right (_, _, _, r) = r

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

cost :: Coord -> [Tile] -> Int
cost (r, c) [tile] = 1 + r + 1000 * c * microseconds tile
cost _ _ = 0

microseconds :: Tile -> Int
microseconds Obstruction = 0
microseconds Trace = 0
microseconds Vertical = 2
microseconds Horizontal = 3
microseconds TopLeft = 5
microseconds TopRight = 7
microseconds BottomLeft = 11
microseconds BottomRight = 13
