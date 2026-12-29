module Day3 (day3) where

import Data.Char
import Data.List
import Data.List.Split
import MyLib
import Paths_AOC2022

prioritize :: Char -> Int
prioritize x
  | isUpper x = ord x - 38
  | isLower x = ord x - 96

day3 :: IO (String, String)
day3 = do
  input' <- lines <$> (getDataDir >>= readFile . (++ "/input/input3.txt"))
  let input = map (\x -> let n = length x `div` 2 in splitAt n x) input'
      input2 = map (foldr1 intersect) $ chunksOf 3 input'
  let
   !finalAnsa
    = show
    $ sum
    $ map (prioritize . head . uncurry intersect) input
  let
   !finalAnsb
    = show
    $ sum
    $ map (prioritize . head) input2
  pure (finalAnsa, finalAnsb)
