-- adapted from https://github.com/maneatingape/advent-of-code-rust/blob/main/src/year2016/day16.rs

module Day16 (day16) where

import Data.Bits
import Data.List (find, scanl')
import Debug.Trace
import Paths_AOC2016
import Data.List.Split (chunksOf)
import Data.Char (digitToInt)

na = 272
nb = 35651584

convertInput = map (== '1')
step :: [Bool] -> [Bool]
step = (<>) <$> id <*> (False :) . reverse . map not

checkSum :: [Bool] -> [Bool]
checkSum xs = f id xs
  where
    f acc [] = checkSum (acc [])
    f acc [x] = xs
    f acc (x : y : ys) = f (acc . ((x == y) :)) ys

-- >>> map ((,) <$> id <*> calcOnes (scanl' (+) 0 [1, 1, 0])) [0..30]
-- [(0,0),(1,1),(2,2),(3,2),(4,2),(5,3),(6,3),(7,3),(8,3),(9,4),(10,5),(11,5),(12,6),(13,7),(14,7),(15,7),(16,7),(17,8),(18,9),(19,9),(20,9),(21,10),(22,10),(23,10),(24,11),(25,12),(26,13),(27,13),(28,14),(29,15),(30,15)]


-- 1100100011011000110010011101100
-- 1234567890123456789012345678901
--          1         2         3

-- 1100100
-- abc0CBA
-- 1234
--
-- hLen = 3
-- fLen = rLen * 2 + 1 = 7
-- h1
-- f1 = hLen
-- nLen = 6
-- rLen = fLen - nLen
-- r1 = rLen - r0 = rLen - calc rLen
-- n1 = f1 - r1 = hLen - (rLen - calc rLen) = hLen - rLen + calc rLen
calcOnes accumOnes = go0 halfLen hOnes
  where
    go0 hl h1 n
      | n <= halfLen = accumOnes !! n
      | n <= fl = r
      | otherwise = go0 fl f1 n
      where
        fl = hl * 2 + 1
        -- f1 = h1 + hl - h1
        f1 = hl
        rl = fl - n
        r0 = calcOnes accumOnes rl
        -- r1 = remaining - r0
        -- r = f1 - r1
        -- r1 = fl - n - r0
        -- r = f1 - (fl - n - r0)
        -- r = hl - (hl * 2 + 1 - n - r0)
        r = n + r0 - hl - 1
    halfLen = length accumOnes - 1
    hOnes = last accumOnes

checkSum' accumOnes n =
  [ if testBit n 0 then '0' else '1'
  | i <- [0..chunks - 1]
  , let n = calcOnes accumOnes (bn * (i + 1)) - calcOnes accumOnes (bn * i)
  ]
  where
    bn = bit b
    b = countTrailingZeros n
    chunks = n `shiftR` b

day16 :: IO (String, String)
day16 = do
  input <- scanl' (+) 0 . map digitToInt . init <$> (getDataDir >>= readFile . (++ "/input/input16.txt"))
  let
    finalAnsa = checkSum' input na
    finalAnsb = checkSum' input nb
  pure (finalAnsa, finalAnsb)
