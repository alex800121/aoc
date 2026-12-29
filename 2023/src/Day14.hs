{-# LANGUAGE LambdaCase #-}

module Day14 where

import Control.Parallel.Strategies (parMap, rpar)
import Data.Array.IArray qualified as A
import Data.Array.Unboxed (Array)
import Data.Bifunctor (Bifunctor (..))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.List (foldl', transpose, unfoldr)
import Data.List.Split (chunksOf)
import Data.Map.Strict qualified as Map
import Data.Tuple (swap)
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as V
import Data.Vector.Unboxed.Mutable qualified as M
import Data.Word
import Debug.Trace (traceShow)
import MyLib (Direction (..), drawArray, drawGraph, firstCycle, firstCycle', firstRepeat, firstRepeat')
import Paths_AOC2023

readInput' s = (n, V.fromList @Int (concatMap (map (\case '.' -> 0; '#' -> 1; 'O' -> 2)) ss))
 where
  n = length ss
  ss = lines s

showRocks' n len rocks = unlines . f . chunksOf len . map (\case 0 -> '.'; 1 -> '#'; 2 -> 'O') $ V.toList rocks
 where
  counterclockwise = reverse . transpose
  f = (!! (n `mod` 4)) . iterate counterclockwise

calcRocks' n len rocks = V.sum . V.map f $ V.elemIndices 2 rocks
 where
  f = case n of
    0 -> (len -) . (`div` len)
    1 -> (1 +) . (`mod` len)
    2 -> (1 +) . (`div` len)
    3 -> (len -) . (`mod` len)

roll' len !rocks = V.create $ do
  v <- M.replicate (len * len) 0
  let f !x !y !z
        | x >= len = pure ()
        | y >= len = f (x + 1) 0 0
        | c == 0 = f x (y + 1) z
        | c == 1 = M.write v (x * len + len - y - 1) 1 >> f x (y + 1) (y + 1)
        | c == 2 = M.write v (x * len + len - z - 1) 2 >> f x (y + 1) (z + 1)
       where
        c = rocks V.! (x + len * y)
  f 0 0 0
  pure v

cycleRoll' len !rocks = f . f . f . f $ rocks
 where
  f = roll' len

detectCycle xs = go 0 1 xs xs
 where
  go a b (x : xs) (_ : y : ys)
    | x == y = Just (a, b - a)
    | otherwise = go (a + 1) (b + 2) xs ys
  go _ _ _ _ = Nothing
day14 :: IO (String, String)
day14 = do
  input <- getDataDir >>= readFile . (++ "/input/input14.txt")
  -- input <- getDataDir >>= readFile . (++ "/input/test14.txt")
  let (len, rocks0) = readInput' input
      xs0 = iterate (roll' len) rocks0
      ys0 = iterate (cycleRoll' len) rocks0
      Just (y, c) = detectCycle ys0
      n = (1000000000 - y) `mod` c + y
  let
   !finalAnsa
    = show
    . calcRocks' 1 len
    $ xs0 !! 1
  let
   !finalAnsb
    = show
    . calcRocks' 0 len
    $ ys0 !! n
  pure (finalAnsa, finalAnsb)
