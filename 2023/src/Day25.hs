module Day25 where

import Data.Array.IArray qualified as I
import Data.Bifunctor (Bifunctor (..))
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import Data.Graph (buildG)
import Data.IntMap qualified as IM
import Data.IntSet qualified as IS
import Data.List (foldl', nubBy, sort)
import Data.List.Split (splitOn)
import Data.Map.Strict qualified as Map
import Paths_AOC2023

readInput input = g
  where
    allV =
      Map.fromList
        . (`zip` [0 ..])
        . nubOrd
        . concatMap (concatMap words . splitOn ": ")
        $ lines input
    g =
      buildG
        (0, Map.size allV - 1)
        [ (x, y)
          | l <- lines input,
            let [a, b] = splitOn ": " l,
            let x0 = allV Map.! a,
            c <- words b,
            let y0 = allV Map.! c,
            (x, y) <- [(x0, y0), (y0, x0)]
        ]

bfs f g l starts usedNodes usedEdges
  | f nexts = (starts, (nexts, IS.size usedNodes'))
  | otherwise = bfs f g l nexts usedNodes' usedEdges
  where
    usedNodes' = IM.keysSet starts <> usedNodes
    nexts = IM.foldlWithKey' h IM.empty starts
    h n k li = n <> n'
      where
        n' = IM.fromList [(x, k : li) | x <- g I.! k, x `IS.notMember` usedNodes', calcEdge l x k `IS.notMember` usedEdges]

furthest = bfs IM.null

calcEdge l a b = l * a + b

solve g l start end = snd $ foldl' f (IS.empty, 0) [0 .. 3]
  where
    f (e, n) _ =
      first (h e)
        . snd
        $ bfs (\x -> end `IM.member` x || IM.null x) g l (IM.singleton start []) IS.empty e
    h e x = fst $ foldl' (\(acc, a) y -> (IS.insert (calcEdge l a y) acc, y)) (e, end) (x IM.! end)

day25 :: IO (String, String)
day25 = do
  g <- readInput <$> (getDataDir >>= readFile . (++ "/input/input25.txt"))
  let l = length g
      Just ((start, _), _) = IM.minViewWithKey . fst $ furthest g l (IM.singleton 0 []) IS.empty IS.empty
      Just ((end, _), _) = IM.minViewWithKey . fst $ furthest g l (IM.singleton start []) IS.empty IS.empty
      ans = solve g l start end
  let
   !finalAnsa
    = show
    $ ans * (l - ans)
  let
   !finalAnsb
    = "Merry Christmas!!!"
  pure (finalAnsa, finalAnsb)
