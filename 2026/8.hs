-- Advent of Code 2026 Day 8
--
-- Part 1: Using the seed, password start, and password length given to you
-- by the Elves, what is the password?
--

import Data.Function ((&))
import Data.List (find)
import Data.Maybe (fromJust)

main :: IO ()
main = do
  input <- getContents

  -- parsing comes later
  let seed = "mqgvswdt"
  let start = 1243
  let len = 16

  let part1 =
        (seed, 1)
          & iterate step
          & find ((>= (start + len)) . length . fst)
          & fromJust
          & fst
          & drop (start - 1)
          & take len

  print part1

step :: (String, Int) -> (String, Int)
step (str, n) = (str ++ newchars, n + 1)
  where
    newchars =
      str
        & drop (n - 1)
        & take n
        & reverse
