-- Advent of Code 2026 Day 1
--
-- Part 1: Starting at a red waypoint, what distance would the program cause
-- the robot to travel?
--

import Data.Function ((&))
import Data.List (elemIndex, (!?))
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
    & mapMaybe colorToNum -- mapMaybe skips Nothings
    & (0 :) -- starts at red aka 0
    & (\waypoints -> zipWith distance waypoints (drop 1 waypoints))
    & sum

colors = "roygbv" :: String

colorToNum :: Char -> Maybe Int
colorToNum char = char `elemIndex` colors

numToColor :: Int -> Char
numToColor num = colors !! num

distance :: Int -> Int -> Int
distance start end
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
