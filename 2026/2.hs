-- Advent of Code 2026 Day 1
--
-- Part 1: Starting at a red waypoint, what distance would the program cause
-- the robot to travel?
--

import Data.Function ((&))
import Data.Maybe (mapMaybe)

main :: IO ()
main = do
  input <- readFile "2026/2.txt"
  case tests of
    Nothing -> print $ answer input
    Just err -> putStrLn err

answer :: String -> Int
answer input =
  input
    & mapMaybe parseWaypoint -- mapMaybe skips Nothings
    & (0 :) -- starts at red aka 0
    & (\waypoints -> zipWith distance waypoints (drop 1 waypoints))
    & sum

parseWaypoint :: Char -> Maybe Int
parseWaypoint char = case char of
  'r' -> Just 0
  'o' -> Just 1
  'y' -> Just 2
  'g' -> Just 3
  'b' -> Just 4
  'v' -> Just 5
  _ -> Nothing

distance :: Int -> Int -> Int
distance start end
  | end == start = 6
  | end > start = end - start
  | otherwise = 6 - (start - end)

doTests = True :: Bool

-- in retrospect, these tests were kinda a huge waste of time lol
tests :: Maybe String
tests =
  case failures of
    [] -> Nothing
    _ -> Just ("\n" ++ unlines failures)
  where
    cases =
      [ ("roygbv", 11),
        ("vbgyor", 30),
        ("vvvvvv", 35)
      ]
    failures =
      [ input ++ " is " ++ show actual ++ ", should be " ++ show expected
      | (input, expected) <- cases,
        let actual = answer input,
        actual /= expected,
        doTests
      ]
