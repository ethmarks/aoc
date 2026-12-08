-- Advent of Code 2026 Day 8
--
-- Part 1: Using the seed, password start, and password length given to you
-- by the Elves, what is the password?
--
-- Part 2: Add 100000000000000 to your password start. What is the new password?
--

import Data.List (stripPrefix)
import Data.Maybe (fromJust)

main :: IO ()
main = do
  input <- getContents

  let [l1, l2, l3] = lines input
      seed = fromJust $ stripPrefix "Seed: " l1
      start = read $ fromJust $ stripPrefix "Password start: " l2
      len = read $ fromJust $ stripPrefix "Password length: " l3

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

    idxAt step = seedLen + step * (step + 1) `div` 2

    getStep idx = until ((>= idx) . idxAt) (+ 1) (max 1 approx)
      where
        -- quadratic formula
        d = fromIntegral (2 * (idx - seedLen)) :: Double
        approx = floor ((sqrt (1 + 4 * d) - 1) / 2)

    go :: Int -> Char
    go currIdx
      | currIdx <= seedLen = seed !! (currIdx - 1)
      | otherwise = go sourceIdx
      where
        step = getStep currIdx
        prevIdx = idxAt (step - 1)
        sourceIdx = prevIdx + 2 * step - currIdx
