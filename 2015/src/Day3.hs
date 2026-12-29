module Day3 where

import Data.Bifunctor (Bifunctor (..))
import Data.List (scanl', nub, transpose)
import MyLib
import Paths_AOC2015
import Data.List.Split (divvy)

initPos = (0, 0)

walk = scanl' f initPos
  where
    f acc '>' = first (+ 1) acc
    f acc '<' = first (subtract 1) acc
    f acc '^' = second (subtract 1) acc
    f acc 'v' = second (+ 1) acc
    f acc _ = acc

day3 :: IO (String, String)
day3 = do
  input <- readFile . (++ "/input/input3.txt") =<< getDataDir
  let
   finalAnsa =
    show $  length $ nub $ walk input
  let
   finalAnsb =
    show $  length $ nub $ concatMap walk $ transpose $ divvy 2 2 input
  pure (finalAnsa, finalAnsb)
