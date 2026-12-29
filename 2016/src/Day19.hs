module Day19 where

import Data.Sequence (Seq (..), (|>))
import Data.Sequence qualified as Seq
import Paths_AOC2016


type Circle = (Int, Seq Int)

day19a :: Seq Int -> Int
day19a (x :<| y :<| xs) = day19a (xs |> x)
day19a (x :<| Empty) = x

day19b :: Seq Int -> Int
day19b (x :<| Empty) = x
day19b (x :<| xs) = day19b (xs' |> x)
  where
    l = Seq.length xs
    xs' = Seq.deleteAt (((l + 1) `div` 2) - 1) xs

day19 :: IO (String, String)
day19 = do
  input <- read <$> (getDataDir >>= readFile . (++ "/input/input19.txt"))
  let initSeq = Seq.fromList [1 .. input]
  let
    finalAnsa
     = show $
      day19a initSeq
  let
    finalAnsb = show $
      day19b initSeq
  pure (finalAnsa, finalAnsb)
