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

  let xs = solve fst input
  let ys = solve snd input

  let part1 = (extract xs "SHOVEL") ++ "," ++ (extract ys "SHOVEL")
  let part2 = (extract xs "X") ++ "," ++ (extract ys "X")

  putStrLn part1
  putStrLn part2

type Row = M.Map String Rational

-- row, right hand side
type AugRow = (Row, Rational)

extract :: [AugRow] -> String -> String
extract solved ident =
  solved
    & find (\(row, _) -> fst (M.findMin row) == ident)
    & fromJust
    & snd
    & numerator
    & show

solve :: ((String, String) -> String) -> String -> [AugRow]
solve select input =
  input
    & lines
    & map (parse select)
    & gauss []
    & fst

gauss :: [AugRow] -> [AugRow] -> ([AugRow], [AugRow])
gauss completed [] = (completed, [])
gauss completed (pivotRow : rest)
  | M.null (fst pivotRow) = gauss completed rest
  | otherwise = gauss (normPivotRow : eliminate completed) (eliminate rest)
  where
    (pivotIdent, pivotCoeff) = M.findMin (fst pivotRow)
    normPivotRow = divRow pivotCoeff pivotRow
    eliminate = map (subRow pivotIdent normPivotRow)

divRow :: Rational -> AugRow -> AugRow
divRow divisor (row, rhs) = (M.map (\val -> val / divisor) row, rhs / divisor)

subRow :: String -> AugRow -> AugRow -> AugRow
subRow ident (pivotRow, pivotRhs) (targetRow, targetRhs) =
  case M.lookup ident targetRow of
    Nothing -> (targetRow, targetRhs)
    Just factor -> (newRow, newRhs)
      where
        newRhs = targetRhs - factor * pivotRhs
        newRow =
          pivotRow
            & M.map (* negate factor)
            & M.unionWith (+) targetRow
            & M.filter (/= 0)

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
