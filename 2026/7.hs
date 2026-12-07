-- Advent of Code 2026 Day 7
--
-- Part 1: As he hands you the document from the inside of his hat,
-- the Elf warns you to be careful; there are a lot of extra
-- unrelated instructions in there for non-shovel things. What are
-- the coordinates of the SHOVEL?
--
-- Part 2: Check your location instructions again. What are the
-- coordinates of the X?
--

import Data.Map qualified as M

main :: IO ()
main = do
  input <- getContents

  let rules = map parse (lines input)
  let resolved = solve rules

  let part1 = resolved M.! (Id "SHOVEL")
  let part2 = resolved M.! (Id "X")

  print part1
  print part2

type Point = (Int, Int)

newtype Id = Id String
  deriving (Show, Eq, Ord)

data Rule
  = At Point
  | Between Id Id
  | From Point Id
  deriving (Show)

solve :: [(Id, Rule)] -> M.Map Id Point
solve rules = go initial
  where
    initial :: M.Map Id Point
    initial = M.fromList $ [(ident, p) | (ident, At p) <- rules]

    go :: M.Map Id Point -> M.Map Id Point
    go known
      | M.size next == M.size known = known
      | otherwise = go next
      where
        next = foldl step known rules

    step :: M.Map Id Point -> (Id, Rule) -> M.Map Id Point
    step m (ident, At p) = M.insert ident p m
    step m (ident, From (dx, dy) ref) =
      case (M.lookup ident m, M.lookup ref m) of
        (Nothing, Just (rx, ry)) -> M.insert ident (rx + dx, ry + dy) m
        (Just (ix, iy), Nothing) -> M.insert ref (ix - dx, iy - dy) m
        _ -> m
    step m (ident, Between a b) =
      case (M.lookup ident m, M.lookup a m, M.lookup b m) of
        -- i = (a+b)/2
        (Nothing, Just (ax, ay), Just (bx, by)) ->
          M.insert ident ((ax + bx) `div` 2, (ay + by) `div` 2) m
        -- a = 2i - b
        (Just (ix, iy), Nothing, Just (bx, by)) ->
          M.insert a (2 * ix - bx, (2 * iy - by)) m
        -- b = 2i - a
        (Just (ix, iy), Just (ax, ay), Nothing) ->
          M.insert b (2 * ix - ax, (2 * iy - ay)) m
        _ -> m

parse :: String -> (Id, Rule)
parse input = case splitTokens input of
  [ident, "is", "at", x, y] ->
    (Id ident, At (parseInt x, parseInt y))
  [ident, "is", x, y, "from", ref] ->
    (Id ident, From (parseInt x, parseInt y) (Id ref))
  [ident, "is", "between", a, "and", b] ->
    (Id ident, Between (Id a) (Id b))
  _ -> error $ "couldn't parse" ++ input

parseInt :: String -> Int
parseInt ('+' : rest) = read rest
parseInt ('-' : rest) = -(read rest)
parseInt s = read s

splitTokens :: String -> [String]
splitTokens = words . map (\c -> if c == ',' then ' ' else c)
