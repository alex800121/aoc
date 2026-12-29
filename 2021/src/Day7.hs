module Day7 where

import Data.List (sort)
import Data.List.Split (splitOn)
import Paths_AOC2021

day7 :: IO (String, String)
day7 = do
  input <- sort . map (read @Int) . splitOn "," <$> (getDataDir >>= readFile . (++ "/input/input7.txt"))
  let mid = input !! ((length input `div` 2) - 1)
      span = [head input .. last input]
      sums = map (\x -> sum $ map (\y -> let d = abs (x - y) in (d * (d + 1)) `div` 2) input) span
  let
   !finalAnsa
    = show
    $ sum
    $ map (abs . subtract mid) input
  let
   !finalAnsb
    = show
    $ minimum sums
  pure (finalAnsa, finalAnsb)
