module Day1 where

import Data.List.Split (divvy)
import Paths_AOC2021

countIncrease :: (Ord a) => [a] -> Int
countIncrease = go 0
 where
  go n [] = n
  go n [_] = n
  go n (x : y : xs)
    | y > x = go (n + 1) (y : xs)
    | otherwise = go n (y : xs)

day1 :: IO (String, String)
day1 = do
  input <- map (read @Int) . lines <$> (getDataDir >>= readFile . (++ "/input/input1.txt"))
  let
   !finalAnsa
    = show
    $ countIncrease input
  let
   !finalAnsb
    = show
    $ countIncrease
    $ map sum
    $ divvy 3 1 input
  pure (finalAnsa, finalAnsb)
