module Day20 where

import Data.List (sort)
import Data.List.Split
import Data.Word (Word32, Word64)
import Paths_AOC2016

type ExRange a = (a, a)

findLowest :: (Ord a) => a -> [ExRange a] -> a
findLowest start = go start . sort
  where
    go a [] = a
    go a (x@(m, n) : xs)
      | a < m = a
      | a >= m && a < n = go (snd x) xs
      | otherwise = go a xs

mergeRange :: (Ord a) => [ExRange a] -> [ExRange a]
mergeRange xs = case sort xs of
  [] -> []
  (x : xs) -> go x xs
  where
    go x [] = [x]
    go x (y : ys)
      | snd x >= snd y = go x ys
      | snd x >= fst y = go (fst x, snd y) ys
      | otherwise = x : go y ys

readInput :: String -> ExRange Word64
readInput s | [x, y] <- splitOn "-" s = (read x, read y + 1)

day20 :: IO (String, String)
day20 = do
  input <- map readInput . lines <$> (getDataDir >>= readFile . (++ "/input/input20.txt"))
  let
    finalAnsa
     = show $
      findLowest minBound input
  let
    finalAnsb = show $
      ((fromIntegral (maxBound @Word32) + 1) -) $
        sum $
          map (uncurry subtract) $
            mergeRange input
  pure (finalAnsa, finalAnsb)
