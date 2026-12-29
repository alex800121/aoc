module Day22 where
--
-- import Control.Monad (unless)
-- import Control.Monad.ST.Strict (ST, runST)
-- import Data.Array (Array)
-- import Data.Array.IArray (amap)
-- import Data.Array.IArray qualified as I
-- import Data.Array.MArray qualified as MA
-- import Data.Array.ST (STUArray)
-- import Data.Array.Unboxed (UArray)
-- import Data.Bifunctor (Bifunctor (..))
-- import Data.Bits (Bits (..))
-- import Data.Map qualified as Map
-- import Data.PQueue.Prio.Min (MinPQueue (..))
-- import Data.PQueue.Prio.Min qualified as P
-- import Data.Set (Set)
-- import Data.Set qualified as Set
-- import Data.Vector.Mutable (STVector)
-- import Data.Vector.Mutable qualified as MV
-- import Data.Word (Word8)
-- import MyLib (drawGraph)
-- import Paths_AOC2018
-- import Data.List (stripPrefix)
-- import Data.List.Split (splitOn)
--
-- timesX = 16807
--
-- timesY = 48271
--
-- modulo = 20183
--
-- type Index = (Int, Int)
--
-- data Tool = Neither | Torch | Gear deriving (Show, Eq, Ord)
--
-- type M = UArray Index Word8
--
-- type Q = MinPQueue Int (Int, GameState)
--
-- type GameState = (Index, Tool)
--
-- instance Enum Tool where
--   fromEnum Neither = 0
--   fromEnum Torch = 1
--   fromEnum Gear = 2
--   toEnum n = case n `mod` 3 of
--     0 -> Neither
--     1 -> Torch
--     2 -> Gear
--
-- size = 8
-- astarST :: M -> Index -> STUArray s Index Word8 -> STVector s [(Int, GameState)] -> Int -> ST s Int
-- astarST m fin visited q bucket = do
--   s <- MV.unsafeExchange q bucket []
--   if null s then astarST m fin visited q (succ bucket `mod` size) else f visited q s
--   where
--     bm = I.bounds m
--     f visited q [] = astarST m fin visited q bucket
--     f visited q ((r, (i, t)) : xs) | i == fin && t == Torch = pure r
--     f visited q ((r, (i, t)) : xs) = do
--       b <- hasVisited visited i t
--       if b
--         then f visited q xs
--         else do
--           MA.modifyArray' visited i (`setBit` fromEnum t)
--           let n = next' bm m fin r i t
--           mapM_ (g visited q) n
--           f visited q xs
--     g visited q (hue, s@(r, (i, t))) = do
--       b <- hasVisited visited i t
--       unless b $ MV.modify q (s :) (hue `mod` size)
--     hasVisited visited i t = (`testBit` fromEnum t) <$> MA.readArray visited i
--
-- runAStar :: M -> Index -> Int
-- runAStar m fin = runST $ do
--   visited <- MA.newArray (I.bounds m) 0
--   q <- MV.replicate size []
--   MV.write q (hue fin 0 (0, 0) `mod` size) [(0, ((0, 0), Torch))]
--   astarST m fin visited q 0
--
-- astar :: M -> Index -> Set GameState -> Q -> Maybe Int
-- astar m fin visited Empty = Nothing
-- astar m fin visited ((_, (r, (i, t))) :< _) | i == fin && t == Torch = Just r
-- astar m fin visited ((_, (_, start)) :< q') | start `Set.member` visited = astar m fin visited q'
-- astar m fin visited ((_, (r, start@(i, t))) :< q') = astar m fin visited' (P.union q' start')
--   where
--     b = I.bounds m
--     visited' = Set.insert start visited
--     start' = P.fromList $ next b m fin visited' r i t
--
-- next' b m fin r i t =
--   [ (hue fin (r + 7) i, (r + 7, (i, t')))
--   | t' <- [succ t, pred t]
--   , fromEnum t' /= fromIntegral (m I.! i)
--   ]
--     ++ [ (hue fin (r + 1) i', (r + 1, (i', t)))
--        | i' <- map (bimap (+ fst i) (+ snd i)) adjacent
--        , b `I.inRange` i'
--        , fromEnum t /= fromIntegral (m I.! i')
--        ]
-- next b m fin visited r i t =
--   [ (hue fin (r + 7) i, (r + 7, (i, t')))
--   | t' <- [succ t, pred t]
--   , fromEnum t' /= fromIntegral (m I.! i)
--   , (i, t') `Set.notMember` visited
--   ]
--     ++ [ (hue fin (r + 1) i', (r + 1, (i', t)))
--        | i' <- map (bimap (+ fst i) (+ snd i)) adjacent
--        , b `I.inRange` i'
--        , fromEnum t /= fromIntegral (m I.! i')
--        , (i', t) `Set.notMember` visited
--        ]
-- hue (fx, fy) r (x, y) = r + abs (fx - x) + abs (fy - y)
--
-- adjacent = [(0, 1), (0, -1), (1, 0), (-1, 0)]
--
-- x ** y = (x * y) `mod` modulo
--
-- x +* y = (x + y) `mod` modulo
--
--
-- day22 :: IO (String, String)
-- day22 = do
--   [a, b'] <- lines <$> (getDataDir >>= readFile . (++ "/input/input22.txt"))
--   let
--     Just depth = read @Int <$> stripPrefix "depth: " a
--     Just target = (\[a, b] -> (read @Int a, read @Int b)) . splitOn "," <$> stripPrefix "target: " b'
--     b0 = ((0, 0), target)
--     b = ((0, 0), (fst target * 7, snd target * 7))
--     geologicErosionIndex =
--       I.array @Array
--         b
--         [ (i, (g, e))
--         | i@(x, y) <- I.range b
--         , let g = f x y
--         , let e = g +* depth
--         ]
--       where
--         f 0 y = y * timesY
--         f x 0 = x * timesX
--         f x y | (x, y) == target = 0
--         f x y = snd (geologicErosionIndex I.! (x - 1, y)) * snd (geologicErosionIndex I.! (x, y - 1))
--     riskMap :: M
--     riskMap = I.array b (map (second (fromIntegral . (`mod` 3) . snd)) a)
--       where
--         b = I.bounds geologicErosionIndex
--         a = I.assocs geologicErosionIndex
--     !finalAnsa =
--       show
--         . sum
--         . map (fromIntegral :: Word8 -> Int)
--         . I.elems
--         $ I.ixmap b0 id riskMap
--   let
--     !finalAnsb =
--       show $ runAStar riskMap target
--   -- show $ astar riskMap target Set.empty (P.singleton (hue target 0 (0, 0)) (0, ((0, 0), Torch)))
--   pure (finalAnsa, finalAnsb)
{-# LANGUAGE BangPatterns #-}

import Control.Monad (forM_, unless, when)
import Control.Monad.ST (runST)
import Data.Bits
import Data.List (stripPrefix)
import Data.List.Split (splitOn)
import Data.Vector.Mutable qualified as MV
import Data.Vector.Unboxed qualified as V
import Data.Vector.Unboxed.Mutable qualified as U
import Data.Word
import Paths_AOC2018

buildRiskMap ::
  Int ->
  (Int, Int) ->
  (Int, Int) ->
  V.Vector Word8
buildRiskMap depth target (!mx, !my) = runST $ do
  let !stride = my + 1

  erosion <- U.unsafeNew stride
  risk <- U.unsafeNew ((mx + 1) * stride)

  forM_ [0 .. mx] $ \x -> do
    let go !y !up
          | y > my = pure ()
          | otherwise = do
              g <-
                if (x, y) == target
                  || (x == 0 && y == 0)
                  then pure 0
                  else
                    if y == 0
                      then pure (x * 16807)
                      else
                        if x == 0
                          then pure (y * 48271)
                          else do
                            left <- U.unsafeRead erosion y
                            pure (fromIntegral left * up)

              let !e = (g + depth) `rem` 20183

              U.unsafeWrite
                erosion
                y
                (fromIntegral e :: Word16)

              U.unsafeWrite
                risk
                (x * stride + y)
                (fromIntegral (e `rem` 3))

              go (y + 1) e

    go 0 0

  V.unsafeFreeze risk

runAStar ::
  V.Vector Word8 ->
  (Int, Int) ->
  (Int, Int) ->
  Int
runAStar risk (!tx, !ty) (!mx, !my)
  | V.unsafeIndex risk 0 == 1
      || V.unsafeIndex risk target == 1 =
      error "Torch is not allowed"
  | otherwise = runST $ do
      visited <-
        U.replicate
          (V.length risk)
          (0 :: Word8)

      q <- MV.replicate 16 ([] :: [Int])

      let
        push !f !cell !tool = do
          bits <- U.unsafeRead visited cell

          unless (testBit bits tool) $ do
            let !bucket = f .&. 15
                !state = (cell `shiftL` 2) .|. tool

            xs <- MV.unsafeRead q bucket
            MV.unsafeWrite q bucket (state : xs)

        move !f !cell !tool !closer =
          when
            (fromIntegral (V.unsafeIndex risk cell) /= tool)
            $ push
              (f + if closer then 0 else 2)
              cell
              tool

        penalty !t
          | t == 1 = 0
          | otherwise = 7

        go !f = do
          let !bucket = f .&. 15

          xs <- MV.unsafeRead q bucket

          case xs of
            [] -> go (f + 1)
            s : rest -> do
              MV.unsafeWrite q bucket rest

              let !cell = s `shiftR` 2
                  !tool = s .&. 3

              bits <- U.unsafeRead visited cell

              if testBit bits tool
                then go f
                else
                  if cell == target && tool == 1
                    then pure f
                    else do
                      U.unsafeWrite
                        visited
                        cell
                        (setBit bits tool)

                      let
                        (!x, !y) = cell `quotRem` stride

                        !region =
                          fromIntegral (V.unsafeIndex risk cell)

                        !other = 3 - region - tool

                        !switchCost =
                          7 + penalty other - penalty tool

                      -- Switch equipment.
                      push (f + switchCost) cell other

                      -- Move left.
                      when (x > 0) $
                        move
                          f
                          (cell - stride)
                          tool
                          (x > tx)

                      -- Move right.
                      when (x < mx) $
                        move
                          f
                          (cell + stride)
                          tool
                          (x < tx)

                      -- Move up.
                      when (y > 0) $
                        move
                          f
                          (cell - 1)
                          tool
                          (y > ty)

                      -- Move down.
                      when (y < my) $
                        move
                          f
                          (cell + 1)
                          tool
                          (y < ty)

                      go f

      push (tx + ty) 0 1
      go (tx + ty)
  where
    !stride = my + 1
    !target = tx * stride + ty

solve :: Int -> (Int, Int) -> (Int, Int)
solve depth target@(!tx, !ty) =
  let
    !margin = 32
    !d = tx + ty

    bounds k = (tx + k, ty + k)

    !b0 = bounds margin
    risk = buildRiskMap depth target b0

    !stride = snd b0 + 1

    !part1 =
      sum
        [ V.foldl'
            (\acc r -> acc + fromIntegral r)
            0
            (V.slice (x * stride) (ty + 1) risk)
        | x <- [0 .. tx]
        ]

    !upper = runAStar risk target b0

    !part2
      | upper <= d + 2 * (margin + 1) = upper
      | otherwise =
          let
            !k = (upper - d) `quot` 2
            !b = bounds k
           in
            runAStar
              (buildRiskMap depth target b)
              target
              b
   in
    (part1, part2)

day22 :: IO (String, String)
day22 = do
  [a, b] <-
    lines
      <$> (getDataDir >>= readFile . (++ "/input/input22.txt"))

  let
    Just depth =
      read @Int <$> stripPrefix "depth: " a

    Just target =
      (\[x, y] -> (read @Int x, read @Int y))
        . splitOn ","
        <$> stripPrefix "target: " b

    (!ansA, !ansB) = solve depth target

  pure (show ansA, show ansB)
