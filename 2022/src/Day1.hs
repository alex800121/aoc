module Day1 (day1) where

import Data.List
import Data.List.Split
import MyLib
import Paths_AOC2022

day1 :: IO (String, String)
day1 = do
  elves <- map (map (read @Int) . lines) . splitOn "\n\n" <$> (getDataDir >>= readFile . (++ "/input/input1.txt"))
  let
   !finalAnsa
    = show
    $ maximum
    $ map sum elves
  let
   !finalAnsb
    = show
    $ sum
    $ take 3
    $ reverse
    $ sort
    $ map sum elves
  pure (finalAnsa, finalAnsb)
