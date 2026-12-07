-- Advent of Code 2026 Day 7
--
-- Part 1: As he hands you the document from the inside of his hat,
-- the Elf warns you to be careful; there are a lot of extra
-- unrelated instructions in there for non-shovel things. What are
-- the coordinates of the SHOVEL?
--

import Data.Map qualified as M

main :: IO ()
main = do
  input <- getContents

  let rules = M.fromList $ map parse (lines input)
  let resolved = solve rules

  let part1 = resolved M.! (Id "SHOVEL")

  print part1

type Point = (Int, Int)

newtype Id = Id String
  deriving (Show, Eq, Ord)

data Rule
  = At Point
  | Between Id Id
  | From Point Id
  deriving (Show)

solve :: M.Map Id Rule -> M.Map Id Point
solve rules = resolved
  where
    resolved = M.map eval rules

    eval :: Rule -> Point
    eval (At p) = p
    eval (From (dx, dy) ref) =
      let (rx, ry) = resolved M.! ref
       in (rx + dx, ry + dy)
    eval (Between a b) =
      let (ax, ay) = resolved M.! a
          (bx, by) = resolved M.! b
       in (((ax + bx) `div` 2), ((ay + by) `div` 2))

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
