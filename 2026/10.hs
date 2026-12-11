-- Advent of Code 2026 Day 10
--
-- Part 1: For each region, determine the minimum number of instructions
-- required to move every robot in that region into its own shelter. What do
-- you get if you multiply these values together?
--

import Data.Function ((&))
import Data.List (find, unfoldr)
import Data.Set qualified as S

main :: IO ()
main = do
  input <- getContents

  let regions =
        input
          & lines
          & unfoldr step
          & map unlines
        where
          step [] = Nothing
          step ls = Just . fmap (dropWhile null) $ break null ls

  print $ map parse regions

type Pos = (Int, Int)

solveRegion :: String -> Int
solveRegion input = 1
  where
    (walls, robots, shelters) = parse input

parse :: String -> (S.Set Pos, [Pos], [Pos])
parse input = case find (\(str, _, _, _, _) -> null str) layers of
  Just (_, _, walls, robots, shelters) -> (walls, robots, shelters)
  Nothing -> error "parse's go isn't consuming chars"
  where
    layers = iterate go (input, (0, 0), S.empty, [], [])

    go :: (String, Pos, S.Set Pos, [Pos], [Pos]) -> (String, Pos, S.Set Pos, [Pos], [Pos])
    go (char : rest, (r, c), walls, robots, shelters) = case char of
      '\n' -> (rest, (r + 1, 0), walls, robots, shelters)
      '@' -> (rest, (r, c + 1), walls, (r, c) : robots, shelters)
      'S' -> (rest, (r, c + 1), walls, robots, (r, c) : shelters)
      '#' -> (rest, (r, c + 1), S.insert (r, c) walls, robots, shelters)
      '.' -> (rest, (r, c + 1), walls, robots, shelters)
      x -> error $ "couldn't parse char: " ++ [x]
