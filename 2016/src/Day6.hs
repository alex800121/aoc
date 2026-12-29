module Day6 where
import Paths_AOC2016
import Data.List
import Data.Function (on)

day6 :: IO (String, String)
day6 = do
  input <- lines <$> (getDataDir >>= readFile . (++ "/input/input6.txt"))
  let finalAnsa = map (head . maximumBy (compare `on` length) . group . sort) $ transpose input
  let finalAnsb = map (head . minimumBy (compare `on` length) . group . sort) $ transpose input
  pure (finalAnsa, finalAnsb)
