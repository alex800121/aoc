{-# LANGUAGE BangPatterns #-}

module Day14 where

import Control.Monad.ST.Strict (ST, runST)
import Data.Bits
import Data.Char (digitToInt, intToDigit, isDigit)
import Data.List (foldl')
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word
import Paths_AOC2018

day14 :: IO (String, String)
day14 = do
  test <-
    filter isDigit
      <$> (getDataDir >>= (readFile . (++ "/input/input14.txt")))

  let (ansA, ansB) = solve test

  pure (ansA, show ansB)

solve :: String -> (String, Int)
solve input
  | m == 0 || m > 16 = error "Unsupported pattern length"
  | otherwise = runST $ do
      v <- MV.unsafeNew (max (1024 * 1024) (n + 10))

      MV.unsafeWrite v 0 3
      MV.unsafeWrite v 1 7

      let !r1 = push 0 3
          !r2 = push r1 7
          !p1 = match 1 r1 (-1)
          !p2 = match 2 r2 p1

      go v 0 1 2 r2 p2
  where
    !n = read input :: Int
    !m = length input

    mask :: Word64
    !mask = maxBound `shiftR` (64 - 4 * m)

    target :: Word64
    !target =
      foldl'
        ( \acc c ->
            (acc `shiftL` 4) .|. fromIntegral (digitToInt c)
        )
        0
        input

    push :: Word64 -> Word8 -> Word64
    push !r !d =
      ((r `shiftL` 4) .|. fromIntegral d) .&. mask
    {-# INLINE push #-}

    match :: Int -> Word64 -> Int -> Int
    match !l !r !found
      | found >= 0 = found
      | l >= m && r == target = l - m
      | otherwise = -1
    {-# INLINE match #-}

    go ::
      MV.STVector s Word8 ->
      Int ->
      Int ->
      Int ->
      Word64 ->
      Int ->
      ST s (String, Int)
    go !v !a !b !l !r !found
      -- Both answers are available.
      | l >= n + 10 && found >= 0 = do
          ans <- mapM (MV.unsafeRead v) [n .. n + 9]
          pure
            ( map (intToDigit . fromIntegral) ans
            , found
            )

      -- Double the capacity when necessary.
      | l + 2 > MV.length v = do
          v' <- MV.unsafeGrow v (MV.length v)
          go v' a b l r found
      | otherwise = do
          da <- MV.unsafeRead v a
          db <- MV.unsafeRead v b

          let !s = da + db

          if s >= 10
            then do
              MV.unsafeWrite v l 1
              MV.unsafeWrite v (l + 1) (s - 10)

              let !l' = l + 2
                  !r1 = push r 1
                  !r2 = push r1 (s - 10)

                  !f1 = match (l + 1) r1 found
                  !f2 = match l' r2 f1

              go
                v
                (advance a da l')
                (advance b db l')
                l'
                r2
                f2
            else do
              MV.unsafeWrite v l s

              let !l' = l + 1
                  !r' = push r s
                  !f' = match l' r' found

              go
                v
                (advance a da l')
                (advance b db l')
                l'
                r'
                f'

advance :: Int -> Word8 -> Int -> Int
advance !i !d !l
  | j < l = j
  | k < l = k
  | otherwise = k `rem` l
  where
    !j = i + fromIntegral d + 1
    !k = j - l
{-# INLINE advance #-}

-- {-# LANGUAGE BangPatterns #-}
--
-- module Day14 where
--
-- import Control.Monad (unless)
-- import Control.Monad qualified as MV
-- import Control.Monad.ST.Strict (ST, runST)
-- import Data.Char (digitToInt, intToDigit, isDigit)
-- import Data.Function (fix)
-- import Data.List (elemIndex, findIndex, isPrefixOf, scanl', tails)
-- import Data.STRef.Strict
-- import Data.Sequence (Seq (..))
-- import Data.Sequence qualified as S
-- import Data.Vector.Unboxed qualified as V
-- import Data.Vector.Unboxed.Mutable qualified as MV
-- import Data.Word
-- import Debug.Trace (traceShow)
-- import Paths_AOC2018
--
--
-- size = 25000000
--
-- day14 :: IO (String, String)
-- day14 = do
--   test <- filter isDigit <$> (getDataDir >>= (readFile . (++ "/input/input14.txt")))
--   let testV = V.fromList $ map digitToInt test
--       len = V.length testV
--       (initV, sumV) = runST $ do
--         v <- MV.replicate size (1 :: Word8)
--         v' <- MV.replicate size (0 :: Word32)
--         MV.write v 0 3
--         MV.write v 1 7
--         go 0 1 2 v
--         MV.ifoldM' (\acc i n -> let acc' = (acc * 10 + fromIntegral n) `mod` 1000000 in MV.write v' i acc' >> pure acc') 0 v
--         (,) <$> V.freeze v <*> V.freeze v'
--         where
--           go :: Int -> Int -> Int -> MV.STVector s Word8 -> ST s ()
--           go a b l v = do
--             iA <- MV.read v a
--             iB <- MV.read v b
--             let (!x, !y) = let n = iA + iB in if n >= 10 then (1, n - 10) else (0, n)
--                 !l' = l + 1 + fromIntegral x
--                 !a' = (a + fromIntegral iA + 1) `mod` l'
--                 !b' = (b + fromIntegral iB + 1) `mod` l'
--             unless (l' > size) (MV.write v (l' - 1) y >> go a' b' l' v)
--   let
--     !finalAnsa =
--       map (intToDigit . fromIntegral)
--         . V.toList
--         $ V.slice (read @Int test) 10 initV
--   let
--     !finalAnsb =
--       show
--         . fmap (subtract (len - 1))
--         $ V.elemIndex (read @Word32 test) sumV
--   pure (finalAnsa, finalAnsb)
