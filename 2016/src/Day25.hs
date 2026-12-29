module Day25 where

import Paths_AOC2016
import Numeric (showBin)
import Data.List (find)

check :: String -> Bool
check ('1' : '0' : xs) = check xs
check [] = True
check _ = False

day25 :: IO (String, String)
day25 = do
  -- input <- (getDataDir >>= readFile . (++ "/input/input25.txt"))
  let finalAnsa = show $ find (check . (`showBin` "") . (+ (182 * 14))) [0..]
  let finalAnsb = "Merry Christmas!!!"
  pure (finalAnsa, finalAnsb)
