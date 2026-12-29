module Day20 where

import Paths_AOC2015
import Data.List (find, findIndex, nub)
import MyLib (sqrtCeiling)

input = 36000000 :: Int

factors :: Integral a => a -> [a]
factors x = nub $ concat $ [[a, b] | a <- [1 .. y], let (b, m) = x `divMod` a, m == 0]
  where
    y = sqrtCeiling x

day20 :: IO (String, String)
day20 = do
  let houseGifts = map ((* 10) . sum . factors) [0 ..]
      houseGifts' = map (\y -> (* 11) . sum . filter ((<= 50) . (y `div`)) . factors $ y) [0 ..]
  let
   finalAnsa =
    show $  findIndex (>= input) houseGifts
  let
   finalAnsb =
    show $  findIndex (>= input) houseGifts'
  pure (finalAnsa, finalAnsb)
