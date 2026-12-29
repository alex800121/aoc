{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE LinearTypes #-}

module Day5 where

import Control.Parallel.Strategies
import Crypto.Hash.MD5 hiding (init)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (intToDigit)
import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Vector.Mutable.Linear qualified as VML
import Data.Vector.Mutable.Linear.Internal qualified as VMLI
import Data.Word (Word64, Word8)
import Debug.Trace (traceShow)
import Paths_AOC2016
import Prelude.Linear qualified as PL
import Text.Printf (printf)

buildHash :: ByteString -> Int -> (Word8, Word8, Word8, Word8)
buildHash doorId i = (B.index s 0, B.index s 1, B.index s 2, B.index s 3)
  where
    s = hash (B.append doorId (BC.pack (show i)))

-- test :: ByteString -> String
-- test doorId = VML.constant n0 (0, 0, 0) (go 0 0 0)
--   where
--     go :: Int -> Int -> Word64 -> VML.Vector (Word8, Word8, Word8) %1 -> String
--     go !n !i !l v
--       | n >= 8 = withConsume (PL.consume v) (printf "%08x" l)
--       | otherwise =
--           PL.foldr (\i' v' -> PL.move i' PL.& \(PL.Ur a) -> VML.unsafeSet a (buildHash doorId (i + a)) v') v [0 .. n0 - 1]
--             PL.& \v' -> go1 n i 0 l v'
--     go1 :: Int -> Int -> Int -> Word64 -> VML.Vector (Word8, Word8, Word8) %1 -> String
--     go1 n i j l v
--       | j < n0 =
--           VML.unsafeGet j v
--             PL.& \case
--               (PL.Ur (0, 0, c), v''') | c < 16 -> go (n + 1) (i + n0) (l * 16 + fromIntegral c) v'''
--               (PL.Ur c, v''') -> go1 n i (j + 1) l v'''
--       | otherwise = go n (i + n0) l v
--     withConsume :: () %1 -> a -> a
--     withConsume () x = x

n0 = 1000

day5a doorId =
  [ (z, w `div` 16)
  | i <- [0 ..]
  , let (!x, y, z, w) = buildHash doorId i
  , x == 0
  , y == 0
  , z < 16
  ]

day5 :: IO (String, String)
day5 = do
  -- input <- init <$> (getDataDir >>= readFile . (++ "/input/input5.txt"))
  input <- B.init <$> (getDataDir >>= B.readFile . (++ "/input/input5.txt"))
  let finalAnsa = map (intToDigit . fromIntegral . fst) . take 8 $ day5a input
  -- let finalAnsa = map (intToDigit . fromIntegral . fst) . take 8 $ (day5a input `using` parBuffer n0 rdeepseq)
  -- let finalAnsa = test input
  -- let finalAnsb = ""
  let finalAnsb = mapMaybe (\i -> intToDigit . fromIntegral . snd <$> find ((== i) . fst) (day5a input)) [0 .. 7]
  print (finalAnsa, finalAnsb)
  pure (finalAnsa, finalAnsb)
