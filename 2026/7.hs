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
import Data.Ratio ((%))

main :: IO ()
main = do
  input <- getContents

  let xs = map (parse fst) (lines input)
  let ys = map (parse snd) (lines input)

  print (xs, ys)

type Row = (M.Map String Rational, Rational)

parse :: ((String, String) -> String) -> String -> Row
parse select input = case splitTokens input of
  [ident, "is", "at", x, y] ->
    (M.singleton ident 1, parseInt (select (x, y)) % 1)
  [ident, "is", x, y, "from", ref] ->
    (M.fromList [(ident, 1), (ref, -1)], parseInt (select (x, y)) % 1)
  [ident, "is", "between", a, "and", b] ->
    (M.fromListWith (+) [(ident, 2), (a, -1), (b, -1)], 0)
  _ -> error $ "couldn't parse" ++ input

parseInt :: String -> Integer
parseInt ('+' : rest) = read rest
parseInt ('-' : rest) = -(read rest)
parseInt s = read s

splitTokens :: String -> [String]
splitTokens = words . map (\c -> if c == ',' then ' ' else c)
