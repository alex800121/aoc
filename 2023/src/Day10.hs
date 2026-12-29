module Day10 where

import Data.Array.IArray qualified as I
import Data.Array.Unboxed (UArray)
import Data.Bifunctor (Bifunctor (..))
import Data.Ix (Ix (inRange))
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import MyLib (Direction (..), drawArray, drawMap, toIndex, (+&))
import Paths_AOC2023

type Index = (Int, Int)

north = (0, -1)

south = (0, 1)

east = (1, 0)

west = (-1, 0)

toDirection :: Index -> Direction
toDirection (0, -1) = North
toDirection (0, 1) = South
toDirection (1, 0) = East
toDirection (-1, 0) = West

direction :: Char -> [Direction]
direction 'S' = [North, South, East, West]
direction '-' = [East, West]
direction '|' = [North, South]
direction 'L' = [North, East]
direction 'F' = [South, East]
direction 'J' = [North, West]
direction '7' = [South, West]
direction _ = []

day10a input = bfs start start [North .. West] input
  where
    start = head [k | (k, 'S') <- I.assocs input]

bfs end start ds input
  | iNext == end = [i]
  | otherwise = i : bfs end iNext [dNext] input
  where
    (dNext, i@(iNext, c)) =
      head
        [ (dNext, (iNext, c))
          | d <- ds,
            let iNext = toIndex d +& start,
            c <- maybeToList (input I.!? iNext),
            dNext <- direction c,
            dNext /= succ (succ d)
        ]

area2 ((a, b) : xs@((c, d) : _)) = a * d - b * c + area2 xs
area2 _ = 0

day10 :: IO (String, String)
day10 = do
  input <- drawArray @UArray . lines <$> (getDataDir >>= readFile . (++ "/input/input10.txt"))
  let path = day10a input
      l = length path
      corners = (:) <$> last <*> id $ map fst $ filter ((`notElem` "-|") . snd) path
  let
   !finalAnsa
    = show
    $ l `div` 2
  let
   !finalAnsb
    = show
    $ ((abs (area2 corners) `div` 2) + 1) - (l `div` 2)
  pure (finalAnsa, finalAnsb)
