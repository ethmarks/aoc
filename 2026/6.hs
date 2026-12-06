-- Advent of Code 2026 Day 6
--
-- Part 1:
--
{-# LANGUAGE OverloadedStrings #-}

import Data.Function ((&))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO

main :: IO ()
main = do
  input <- TIO.readFile "2026/6.txt"
  let connections = foldl' parse M.empty (T.lines input)

  let part1 =
        connections
          & iterate step
          & dropWhile (\map -> M.size map > 1)
          & (\(x : _) -> x)
          & M.toList
          & (\(x : _) -> x)
          & fst

  print part1

type Connections = M.Map T.Text (S.Set T.Text)

step :: Connections -> Connections
step m = M.map (S.intersection alive) filtered
  where
    filtered = M.filter (\set -> S.size set == 4) m
    alive = M.keysSet filtered

parse :: Connections -> T.Text -> Connections
parse acc line =
  foldr (\acc connect -> M.insertWith S.union acc (S.singleton node) connect) acc' connects
  where
    [node, rhs] = T.splitOn "-" line
    connects = T.splitOn "," rhs
    acc' = M.insertWith S.union node (S.fromList connects) acc
