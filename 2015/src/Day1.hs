module Day1 where

import Paths_AOC2015
import Data.List (elemIndex, scanl')

day1 :: IO (String, String)
day1 = do
  input <- readFile . (++ "/input/input1.txt") =<< getDataDir
  let a = scanl' (\acc -> \case '(' -> acc + 1; ')' -> acc - 1; _ -> acc) 0 input
  let
   finalAnsa =
    show $  last a
  let
   finalAnsb =
    show $  elemIndex (-1) a
  pure (finalAnsa, finalAnsb)
