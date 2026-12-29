module Day4 (day4) where

import Data.List
import Data.List.Split
import Data.Tuple
import Paths_AOC2022

contains :: (Ord a) => (a, a) -> (a, a) -> Bool
(x, y) `contains` (z, w) = x <= z && y >= w

overlaps :: (Ord a) => (a, a) -> (a, a) -> Bool
overlaps (x, y) (z, w) = (x <= z && y >= z) || (x <= w && y >= w)

day4 :: IO (String, String)
day4 = do
  let f (x : y : _) = (x, y)
  input <- map (f . map (f . map (read @Int) . splitOn "-") . splitOn ",") . lines <$> (getDataDir >>= readFile . (++ "/input/input4.txt"))
  let
   !finalAnsa
    = show
    $ length
    $ filter (\x -> uncurry contains x || uncurry contains (swap x)) input
  let
   !finalAnsb
    = show
    $ length
    $ filter (\x -> uncurry overlaps x || uncurry overlaps (swap x)) input
  pure (finalAnsa, finalAnsb)
