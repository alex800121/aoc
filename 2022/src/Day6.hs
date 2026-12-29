module Day6 (day6) where

import Data.List
import Data.List.Split
import Data.Maybe
import Paths_AOC2022 (getDataDir)


day6 :: IO (String, String)
day6 = do
  input <- init <$> (getDataDir >>= readFile . (++ "/input/input6.txt"))
  let
   !finalAnsa
    = show
    $ (+ 4)
    $ fromJust
    $ findIndex ((== 4) . length . nub)
    $ divvy 4 1 input
  let
   !finalAnsb
    = show
    $ (+ 14)
    $ fromJust
    $ findIndex ((== 14) . length . nub)
    $ divvy 14 1 input
  pure (finalAnsa, finalAnsb)
