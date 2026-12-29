module Day17 where

import Control.Applicative (Alternative (empty))
import Data.List (group, sort, sortBy, tails, uncons)
import Data.Maybe (mapMaybe)
import Paths_AOC2015

fill :: Int -> [Int] -> [[Int]]
fill n xs = go n xs'
  where
    xs' = sortBy (flip compare) xs
    go n _ | n < 0 = empty
    go n _ | n == 0 = pure []
    go n [] = empty
    go n xs = do
      (y, ys) <- mapMaybe uncons $ tails xs
      (y :) <$> go (n - y) ys

day17 :: IO (String, String)
day17 = do
  input <- map (read @Int) . lines <$> (readFile . (++ "/input/input17.txt") =<< getDataDir)
  let a = fill 150 input
  let
   finalAnsa =
    show $  length a
  let
   finalAnsb =
    show $  length $ head $ group $ sort $ map length a
  pure (finalAnsa, finalAnsb)
