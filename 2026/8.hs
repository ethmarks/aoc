-- Advent of Code 2026 Day 8
--
-- Part 1: Using the seed, password start, and password length given to you
-- by the Elves, what is the password?
--
-- Part 2: Add 100000000000000 to your password start. What is the new password?
--

import Data.Function ((&))
import Data.List (find, stripPrefix)
import Data.Maybe (fromJust)

main :: IO ()
main = do
  input <- getContents

  let [l1, l2, l3] = lines input
      Just seed = stripPrefix "Seed: " l1
      Just startStr = stripPrefix "Password start: " l2
      Just lenStr = stripPrefix "Password length: " l3
      start = read startStr
      len = read lenStr

  let part1 = solve seed (start) len
  let part2 = solve seed (start + 100000000000000) len

  putStrLn part1
  putStrLn part2

solve :: String -> Int -> Int -> String
solve seed start len = [charAt seed i | i <- [start .. start + len - 1]]

charAt :: String -> Int -> Char
charAt seed idx = go idx
  where
    seedLen = length seed

    lenAfter n = seedLen + n * (n + 1) `div` 2

    getStep idx = until (\n -> lenAfter n >= idx) (+ 1) (max 1 quadratic)
      where
        discriminant = fromIntegral (2 * (idx - seedLen)) :: Double
        quadratic = floor ((sqrt (1 + 4 * discriminant) - 1) / 2)

    go :: Int -> Char
    go idx
      | idx <= seedLen = seed !! (idx - 1)
      | otherwise = go sourceIdx
      where
        step = getStep idx
        prevLen = lenAfter (step - 1)
        sourceIdx = prevLen + 2 * step - idx
