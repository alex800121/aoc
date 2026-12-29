{-# LANGUAGE OverloadedStrings #-}

module Day5 (day5) where

import Data.Char
import Data.IntMap (IntMap)
import Data.IntMap qualified as IM
import Data.List
import Data.List.Split
import MyLib
import Paths_AOC2022

type Instruction = (Int, Int, Int)
type Crates = IntMap String

buildCrates :: String -> Crates
buildCrates s = IM.fromList $ map (\(x : xs) -> (digitToInt x, filter isAlpha xs)) $ filter (isDigit . head) $ transpose $ reverse $ lines s

buildIns :: String -> [Instruction]
buildIns = map ((\(_ : x : _ : y : _ : z : _) -> (read x, read y, read z)) . words) . lines

readInsFunc :: (String -> String) -> Crates -> Instruction -> Crates
readInsFunc f c (n, from, to) = IM.insert from fromCrate' $ IM.insert to toCrate' c
 where
  fromCrate = c IM.! from
  toCrate = c IM.! to
  (fromCrate', taken) = splitAt (length fromCrate - n) fromCrate
  toCrate' = toCrate <> f taken

readInsStack = readInsFunc reverse
readInsQueue = readInsFunc id
day5 :: IO (String, String)
day5 = do
  x : y : _ <- splitOn "\n\n" <$> (getDataDir >>= readFile . (++ "/input/input5.txt"))
  let crates = buildCrates x
      instructions = buildIns y
  let
   !finalAnsa
    = map (last . snd)
    $ IM.toList
    $ foldl' readInsStack crates instructions
  let
   !finalAnsb
    = map (last . snd)
    $ IM.toList
    $ foldl' readInsQueue crates instructions
  pure (finalAnsa, finalAnsb)
