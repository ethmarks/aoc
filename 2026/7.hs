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

import Data.Function ((&))
import Data.List (find)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Ratio (numerator, (%))

main :: IO ()
main = do
  input <- getContents

  let xs = map (parse fst) (lines input)
  let ys = map (parse snd) (lines input)

  let solvedXs = solve xs
  let solvedYs = solve ys

  let part1 = (extract solvedXs "SHOVEL", extract solvedYs "SHOVEL")
  let part2 = (extract solvedXs "X", extract solvedYs "X")

  putStrLn $ show (fst part1) ++ "," ++ show (snd part1)
  putStrLn $ show (fst part2) ++ "," ++ show (snd part2)

type Row = M.Map String Rational

-- row, right hand side
type AugRow = (Row, Rational)

extract :: [AugRow] -> String -> Integer
extract solved ident =
  solved
    & find (\(row, _) -> fst (M.findMin row) == ident)
    & fromJust
    & snd
    & numerator

solve :: [AugRow] -> [AugRow]
solve rows = snd $ go (rows, [])
  where
    go :: ([AugRow], [AugRow]) -> ([AugRow], [AugRow])
    go ([], completed) = ([], completed)
    go ((pivotRow : rest), completed)
      | M.null (fst pivotRow) =
          if (snd pivotRow) == 0
            then go (rest, completed)
            else error "inconsistent"
      | otherwise = go (newRest, (normPivotRow : newCompleted))
      where
        (pivotIdent, pivotCoeff) = M.findMin (fst pivotRow)
        normPivotRow = divRow pivotCoeff pivotRow
        newRest = map (subRow pivotIdent normPivotRow) rest
        newCompleted = map (subRow pivotIdent normPivotRow) completed

divRow :: Rational -> AugRow -> AugRow
divRow divisor (row, rhs) = (M.map (\val -> val / divisor) row, rhs / divisor)

subRow :: String -> AugRow -> AugRow -> AugRow
subRow ident (pivotRow, pivotRhs) (targetRow, targetRhs) = (newRow, newRhs)
  where
    factor = M.findWithDefault 0 ident targetRow
    newRow =
      pivotRow
        & M.map (* negate factor)
        & M.unionWith (+) targetRow
        & M.filter (/= 0)
    newRhs = targetRhs - factor * pivotRhs

parse :: ((String, String) -> String) -> String -> AugRow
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
