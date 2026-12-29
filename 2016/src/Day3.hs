module Day3 where
import Paths_AOC2016
import Data.List (sort, transpose)
import Data.List.Split (chunksOf)

day3 :: IO (String, String)
day3 = do
  input <- map (map (read @Int) . words) . lines <$> (getDataDir >>= readFile . (++ "/input/input3.txt"))
  let
   finalAnsa
    = show $
     length $ filter (((>) <$> ((+) <$> head <*> (!! 1)) <*> (!! 2)) . sort) input
  let
   finalAnsb = show $
     length $ filter (((>) <$> ((+) <$> head <*> (!! 1)) <*> (!! 2)) . sort) $ concatMap (chunksOf 3) $ transpose input
  pure (finalAnsa, finalAnsb)
