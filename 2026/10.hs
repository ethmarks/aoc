-- Advent of Code 2026 Day 10
--
-- Part 1: For each region, determine the minimum number of instructions
-- required to move every robot in that region into its own shelter. What do
-- you get if you multiply these values together?
--

import Data.Function ((&))
import Data.List (find, unfoldr)
import Data.Map qualified as M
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

  let part1 =
        regions
          & map solveRegion
          & product

  print part1

type Pos = (Int, Int)

solveRegion :: String -> Int
solveRegion input =
  robots
    & map solveRobot
    & sum
  where
    (walls, robots, shelters) = parse input

    solveRobot :: Pos -> Int
    solveRobot start =
      start
        & bfs walls shelters
        & M.toList
        & map snd
        & sum

bfs :: S.Set Pos -> S.Set Pos -> Pos -> M.Map Pos Int
bfs walls ends start = go (S.singleton start) (S.singleton start) 0 M.empty
  where
    go :: S.Set Pos -> S.Set Pos -> Int -> M.Map Pos Int -> M.Map Pos Int
    go visited frontier depth paths
      | S.null frontier || M.size paths == S.size ends = paths
      | otherwise =
          go (S.union visited nexts) nexts (depth + 1) (M.union paths findings)
      where
        nexts :: S.Set Pos
        nexts =
          frontier
            & S.toList
            & concatMap neighbors
            & S.fromList
            & flip S.difference visited
            & flip S.difference walls
        findings :: M.Map Pos Int
        findings =
          frontier
            & S.intersection ends
            & M.fromSet (const depth)

    neighbors :: Pos -> [Pos]
    neighbors (x, y) = [(x + 1, y), (x - 1, y), (x, y + 1), (x, y - 1)]

parse :: String -> (S.Set Pos, [Pos], S.Set Pos)
parse input = case find (\(str, _, _, _, _) -> null str) layers of
  Just (_, _, walls, robots, shelters) -> (walls, robots, shelters)
  Nothing -> error "parse's go isn't consuming chars"
  where
    layers = iterate go (input, (0, 0), S.empty, [], S.empty)

    go ::
      (String, Pos, S.Set Pos, [Pos], S.Set Pos) ->
      (String, Pos, S.Set Pos, [Pos], S.Set Pos)
    go (char : rest, (r, c), walls, robots, shelters) = case char of
      '\n' -> (rest, (r + 1, 0), walls, robots, shelters)
      '@' -> (rest, (r, c + 1), walls, (r, c) : robots, shelters)
      'S' -> (rest, (r, c + 1), walls, robots, S.insert (r, c) shelters)
      '#' -> (rest, (r, c + 1), S.insert (r, c) walls, robots, shelters)
      '.' -> (rest, (r, c + 1), walls, robots, shelters)
      x -> error $ "couldn't parse char: " ++ [x]
