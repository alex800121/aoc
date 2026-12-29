{-# LANGUAGE BangPatterns #-}

module Day14 where

import Control.Monad.ST (runST)
import Control.Parallel.Strategies
    (parBuffer, rdeepseq, using)
import qualified Crypto.Hash.MD5 as MD5
import Data.Bits
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Unsafe as B
import Data.ByteString.Base16 (encode)
import Data.Int (Int8)
import Data.Word (Word16)
import qualified Data.Vector.Unboxed.Mutable as U
import Paths_AOC2016

type HashInfo = (Int8, Word16)

window :: Int
window = 1000

-- Generate the raw MD5 digest.
hashAt :: Int -> ByteString -> Int -> ByteString
hashAt rounds salt i
  | rounds < 1 = error "Invalid hash rounds"
  | otherwise =
      go (rounds - 1) $
        MD5.hash (salt <> C8.pack (show i))
  where
    go 0 !h = h
    go !n !h =
      go (n - 1) (MD5.hash (encode h))
{-# INLINE hashAt #-}

-- Find the first triplet and all quintuplets.
-- Input must be a 16-byte MD5 digest.
hashInfo :: ByteString -> HashInfo
hashInfo digest = go 0 (-1) 0 (-1) 0
  where
    go
      :: Int
      -> Int
      -> Int
      -> Int8
      -> Word16
      -> HashInfo
    go !i !prev !count !triple !mask
      | i == 32 = (triple, mask)
      | otherwise =
          let
            !b = B.unsafeIndex digest (i `shiftR` 1)

            !d = fromIntegral $
              if even i
                then b `shiftR` 4
                else b .&. 15

            !count' =
              if d == prev then count + 1 else 1

            !triple'
              | count' == 3 && triple < 0 =
                  fromIntegral d
              | otherwise = triple

            !mask'
              | count' == 5 = setBit mask d
              | otherwise = mask

          in go (i + 1) d count' triple' mask'
{-# INLINE hashInfo #-}

-- Streaming search with bounded memory.
find64 :: [HashInfo] -> Int
find64 infos = runST $ do

  latest5 <- U.replicate 16 (-1 :: Int)
  ring3 <- U.replicate window (-1 :: Int8)

  let
    -- Update only digits with quintuplets.
    update !j !mask
      | mask == 0 = pure ()
      | otherwise = do
          let !d = countTrailingZeros mask

          U.unsafeWrite latest5 d j

          update j (clearBit mask d)

    go !j !slot !found ((!triple, !mask) : rest) = do

      -- Include quintuplets at the upper boundary.
      update j mask

      -- Read the triplet from 1000 indices ago.
      old <- U.unsafeRead ring3 slot

      U.unsafeWrite ring3 slot triple

      valid <-
        if j >= window && old >= 0
          then do
            last5 <- U.unsafeRead latest5
              (fromIntegral old)

            pure (last5 > j - window)
          else pure False

      let
        !found' = if valid then found + 1 else found

        !slot' =
          if slot == window - 1
            then 0
            else slot + 1

      if found' == 64
        then pure (j - window)
        else go (j + 1) slot' found' rest

    go _ _ _ [] = error "Unexpected end of stream"

  go 0 0 (0 :: Int) infos

solve :: Int -> ByteString -> Int
solve rounds salt =
  find64 stream
  where
    infos =
      map (hashInfo . hashAt rounds salt) [0 ..]

    stream
      | rounds == 1 = infos
      | otherwise =
          infos `using` parBuffer 64 rdeepseq

day14 :: IO (String, String)
day14 = do
  [salt] <- C8.words <$>
    (getDataDir >>= B.readFile . (++ "/input/input14.txt"))

  let
    !ansA = solve 1 salt
    !ansB = solve 2017 salt

  pure (show ansA, show ansB)
