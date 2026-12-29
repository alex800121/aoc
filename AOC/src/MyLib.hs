{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StandaloneDeriving #-}

module MyLib where

import Control.Applicative (Alternative (..))
import Control.Arrow
import Control.Monad (foldM, guard, mplus)
import Control.Monad.ST.Strict (runST)
import Data.Array.IArray (IArray, array)
import Data.Bits (Bits (..), FiniteBits (..), xor)
import Data.Char (chr, digitToInt, intToDigit, isHexDigit, ord)
import Data.Foldable (Foldable (foldr'), toList)
import Data.Functor.Identity (runIdentity)
import Data.Ix (Ix (..))
import Data.Kind (Type)
import Data.List (delete, elemIndex, findIndex, foldl', foldl1', group, nub, tails, uncons)
import Data.List.Split (chunksOf)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust, fromMaybe, mapMaybe, maybeToList)
import Data.Proxy (Proxy (..))
import Data.STRef.Strict (STRef, newSTRef, readSTRef)
import Data.Sequence qualified as S
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector.Generic.Mutable qualified as MGV
import Data.Vector.Unboxed qualified as UV
import Data.Vector.Unboxed.Mutable qualified as MUV
import Data.Void (Void)
import Data.WideWord (Word128, showHexWord128)
import Debug.Trace
import GHC.Generics (Generic)
import GHC.IsList (IsList (..), Item (..))
import Text.Megaparsec (Parsec)
import Text.Megaparsec.Char (space)
import Text.Megaparsec.Char.Lexer (decimal, signed)
import Text.Printf

-- >>> printf "%x" (2349234864 :: Int)

calcLargeCycleN :: ([a] -> Maybe (Int, Int, a)) -> Int -> [a] -> Maybe a
calcLargeCycleN f n xs = case f xs of
  Nothing -> Nothing
  Just (_, i, _) | n <= i -> Just $ xs !! n
  Just (c, i, a) -> let n' = ((n - i) `mod` c) + i in Just $ xs !! n'

drawASCII :: (Integral a) => [a] -> String
drawASCII = map (chr . fromIntegral)

pickAnySplit :: [a] -> [(a, [a])]
pickAnySplit = f id
  where
    f _ [] = []
    f g (x : xs) = (x, g xs) : f (g . (x :)) xs

pickAnySplit' :: [a] -> [([a], a, [a])]
pickAnySplit' = f id
  where
    f _ [] = []
    f g (x : xs) = (g [], x, xs) : f (g . (x :)) xs

pickNSplit :: Int -> [a] -> [([a], [a])]
pickNSplit n l
  | n <= 0 = [([], l)]
  | otherwise =
      [ (a : xs, b' <> ys)
      | (b', a, b) <- pickAnySplit' l
      , (xs, ys) <- pickNSplit (n - 1) b
      ]

(+&) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(a, b) +& (c, d) = (a + c, b + d)

(-&) :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
(a, b) -& (c, d) = (a - c, b - d)

-- pickN :: Int -> [a] -> [[a]]
-- pickN n xs
--   | n <= 0 = []
--   | otherwise = [y : ys' | (y, ys) <- pickAnySplit xs, ys' <- pickN (n - 1) ys]

data Tree a = Branch {_value :: a, _children :: [Tree a]} deriving (Show, Eq, Ord)

-- data Tree a = Leaf a | Branch a [Tree a] deriving (Show, Eq, Ord)

instance Functor Tree where
  -- fmap f (Leaf a) = Leaf (f a)
  fmap f (Branch a xs) = Branch (f a) (map (fmap f) xs)

instance Foldable Tree where
  -- foldMap f (Leaf a) = f a
  foldMap f (Branch a xs) = f a `mappend` foldMap (foldMap f) xs

instance Traversable Tree where
  -- traverse f (Leaf a) = Leaf <$> f a
  traverse f (Branch a xs) = Branch <$> f a <*> traverse (traverse f) xs

data Direction = North | East | South | West deriving (Show, Eq, Ord)

toIndex :: Direction -> (Int, Int)
toIndex North = (0, -1)
toIndex South = (0, 1)
toIndex East = (1, 0)
toIndex West = (-1, 0)

instance Enum Direction where
  fromEnum North = 0
  fromEnum East = 1
  fromEnum South = 2
  fromEnum West = 3
  toEnum n = case n `mod` 4 of
    0 -> North
    1 -> East
    2 -> South
    3 -> West

instance Bounded Direction where
  minBound = North
  maxBound = West

instance Ix Direction where
  range (a, b) = f a
    where
      f n
        | n == b = [b]
        | otherwise = n : f (succ n)
  index (a, b) = fromJust . (`elemIndex` range (a, b))
  inRange (a, b) = (`elem` range (a, b))

type Parser = Parsec Void String

emcd :: (Integral a) => a -> a -> (a, a, a)
emcd a 0 = (a, 1, 0)
emcd a b = (g, s, t - (q * s))
  where
    (q, r) = divMod a b
    (g, t, s) = emcd b r

firstRepeat :: (Eq a) => [a] -> Maybe (Int, a)
firstRepeat = g 0 []
  where
    g _ _ [] = Nothing
    g i s (x : xs) = if x `elem` s then Just (i, x) else g (i + 1) (x : s) xs

firstCycle :: (Eq a) => [a] -> Maybe (Int, Int, a)
firstCycle = g 0 []
  where
    g _ _ [] = Nothing
    g i s (x : xs) = case elemIndex x s of
      Nothing -> g (i + 1) (x : s) xs
      Just y -> Just (i - y - 1, i, x)

firstCycle' :: (Ord a) => [a] -> Maybe (Int, Int, a)
firstCycle' = g 0 Map.empty
  where
    g _ _ [] = Nothing
    g i s (x : xs) = case s Map.!? x of
      Nothing -> g (i + 1) (Map.insert x i s) xs
      Just y -> Just (i - y, y, x)

firstRepeat' :: (Ord a) => [a] -> Maybe (Int, a)
firstRepeat' = g 0 Set.empty
  where
    g _ _ [] = Nothing
    g i s (x : xs) = if x `Set.member` s then Just (i, x) else g (i + 1) (Set.insert x s) xs

firstRepeatBy :: (a -> a -> Bool) -> [a] -> Maybe (Int, a)
firstRepeatBy f = g 0 []
  where
    g _ _ [] = Nothing
    g i s (x : xs) = if any (f x) s then Just (i, x) else g (i + 1) (x : s) xs

stablizedBy :: (a -> a -> Bool) -> [a] -> Maybe (Int, a)
stablizedBy f = go 0
  where
    go i (x : y : xs) = if f x y then Just (i + 1, y) else go (i + 1) (y : xs)
    go _ _ = Nothing

stablized :: (Eq a) => [a] -> Maybe (Int, a)
stablized = stablizedBy (==)

signedInteger :: Parser Int
signedInteger = signed space decimal

mapFirst :: (a -> b) -> (a, c) -> (b, c)
mapFirst f (a, c) = (f a, c)

third :: (a, b, c) -> c
third (_, _, x) = x

data KnotList = KnotList {_focus :: Int, _list :: S.Seq Int} deriving (Show, Generic)

type STKnotList s = MUV.STVector s Int

knotHashWord :: String -> Word128
knotHashWord s = process k._list
  where
    inputSuffix = [17, 31, 73, 47, 23]
    initSeq = KnotList 0 $ S.fromList [0 .. 255]
    step skip i = moveFocus (skip + i) . twistKnotList i
    run :: [Int] -> KnotList -> KnotList
    run i k = foldl' (flip (uncurry step)) k l
      where
        l = zip [0 ..] i
    process = foldl' (\acc x -> (acc `shiftL` 8) .|. fromIntegral x) 0 . map (foldl1' xor) . chunksOf 16 . Data.Foldable.toList
    l = map ord s ++ inputSuffix
    list = concat $ replicate 64 l
    k = run list initSeq

stepSTKL len l0 l1 f0 i
-- aaa bbbb cccddddd
-- ***
  | i + f0 > len
  , excess <- i + f0 - len
  , len - f0 > excess
  , diff <- (len - f0) - excess =
      let (d0', d0) = MGV.splitAt (f0 + excess) l0
          (c0', c0) = MGV.splitAt f0 d0'
          (a0, b0) = MGV.splitAt excess c0'
          (d1', d1) = MGV.splitAt (f0 + excess) l1
          (c1', c1) = MGV.splitAt f0 d1'
          (a1, b1) = MGV.splitAt excess c1'
       in do
          MGV.move a1 c0
          MGV.move b1 b0
          MGV.move c1 a0
          MGV.move d1 d0
          MGV.reverse a1
          MGV.reverse c1
          MGV.reverse d1
-- aabbb ccccc ddd
-- *****
  | i + f0 > len
  , excess <- i + f0 - len
  , len - f0 <= excess
  , diff <- excess - (len - f0) =
      let (d0', d0) = MGV.splitAt f0 l0
          (c0', c0) = MGV.splitAt excess d0'
          (a0, b0) = MGV.splitAt diff c0'
          (d1', d1) = MGV.splitAt f0 l1
          (c1', c1) = MGV.splitAt excess d1'
          (a1, b1) = MGV.splitAt diff c1'
       in do
          MGV.move a1 a0
          MGV.move b1 d0
          MGV.move c1 c0
          MGV.move d1 b0
          MGV.reverse a1
          MGV.reverse b1
          MGV.reverse d1
  | otherwise =
      let (a0, a0') = MGV.splitAt f0 l0
          (b0, c0) = MGV.splitAt i a0'
          (a1, a1') = MGV.splitAt f0 l1
          (b1, c1) = MGV.splitAt i a1'
       in do
            MGV.move a1 a0
            MGV.move b1 b0
            MGV.move c1 c0
            MGV.reverse b1

knotHashWord' :: String -> Word128
knotHashWord' s = runST $ do
  initV0 <- MUV.generate len id
  initV1 <- MUV.generate len id
  let f ((a, b), f0) (skip, i) = do
        stepSTKL len a b f0 i
        pure ((b, a), (f0 + i + skip) `mod` len)
  ((a, b), f0) <- foldM f ((initV0, initV1), 0) list
  foldl' (\acc x -> (acc `shiftL` 8) .|. fromIntegral x) 0 . map (foldl1' xor) . chunksOf 16 . UV.toList <$> UV.freeze a
  where
    inputSuffix = [17, 31, 73, 47, 23]
    l = map ord s ++ inputSuffix
    list = zip [0 ..] . concat $ replicate 64 l
    len = 256

twistKnotList :: Int -> KnotList -> KnotList
twistKnotList i (KnotList f l)
  | i + f > len =
      let excess = i + f - len
          (left, right) = S.splitAt f (l S.>< S.take excess l)
          (l', newHead) = S.splitAt len (left S.>< S.reverse right)
       in KnotList f (newHead S.>< S.drop excess l')
  | otherwise =
      let (left, right') = S.splitAt f l
          (mid, right) = S.splitAt i right'
       in KnotList f (left S.>< S.reverse mid S.>< right)
  where
    len = S.length l

moveFocus :: Int -> KnotList -> KnotList
moveFocus i l = l{_focus = (l._focus + i) `mod` S.length l._list}

knotHashWith :: (String -> Word128) -> String -> String
knotHashWith f = uncurry (<>) . (id &&& (`replicate` '0') . (32 -) . length) . showHexWord128 . f

knotHash :: String -> String
knotHash = knotHashWith knotHashWord

knotHash' = knotHashWith knotHashWord'

baseNToInteger :: Integer -> String -> Integer
baseNToInteger n = foldl' (\acc x -> (n * acc) + fromIntegral (digitToInt x)) 0

baseNToInt :: Int -> String -> Int
baseNToInt n = fromIntegral . baseNToInteger (fromIntegral n)

toBits :: (FiniteBits a) => a -> String
toBits x = f (len - 1)
  where
    len = finiteBitSize x
    f n
      | n < 0 = ""
      | otherwise = g : f (n - 1)
      where
        g = if testBit x n then '1' else '0'

intToBits :: Int -> String
intToBits x
  | x == 0 = "0"
  | x > 0 = f x []
  | x < 0 = '-' : intToBits (negate x)
  where
    f 0 = id
    f x = f (x `div` 2) . (intToDigit (x `mod` 2) :)

hexTo4Bits :: Char -> Maybe String
hexTo4Bits l
  | isHexDigit l = let l' = intToBits $ digitToInt l in Just $ replicate (4 - length l') '0' ++ l'
  | otherwise = Nothing

(!?) :: [a] -> Int -> Maybe a
l !? i = if i < 0 || i >= length l then Nothing else Just (l !! i)

drawArray :: (IArray a e) => [[e]] -> a (Int, Int) e
drawArray xs = array ((0, 0), (x, y)) l
  where
    (x, y) = (maximum (map length xs) - 1, length xs - 1)
    l = concat $ zipWith (\y' ys -> zipWith (\x' z -> ((x', y'), z)) [0 .. x] ys) [0 .. y] xs

drawMapWithKey :: (Ord i) => (i -> a -> (i, Maybe b)) -> i -> [a] -> Map i b
drawMapWithKey gen i0 = runIdentity . drawMapWithKeyM (\i a -> pure (gen i a)) i0

drawMapWithKeyM :: (Ord i, Monad m) => (i -> a -> m (i, Maybe b)) -> i -> [a] -> m (Map i b)
drawMapWithKeyM gen = go Map.empty
  where
    go accM _ [] = pure accM
    go accM i (x : xs) = do
      (i', b) <- gen i x
      maybe (go accM i' xs) (\y -> go (Map.insert i y accM) i' xs) b

drawMap :: (a -> Maybe b) -> [[a]] -> Map (Int, Int) b
drawMap _ [] = Map.empty
drawMap gen (x : xs) = go Map.empty 0 0 x xs
  where
    go accM _ _ [] [] = accM
    go accM _ y [] (l : ls) = go accM 0 (y + 1) l ls
    go accM x y (e : es) ls = go (maybe accM (\e -> Map.insert (x, y) e accM) (gen e)) (x + 1) y es ls

drawGraph :: (Maybe a -> b) -> Map (Int, Int) a -> [[b]]
drawGraph convert m = f minY
  where
    k = Map.keys m
    minX = minimum $ map fst k
    maxX = maximum $ map fst k
    minY = minimum $ map snd k
    maxY = maximum $ map snd k
    f y
      | y > maxY = []
      | otherwise = [convert (m Map.!? (x, y)) | x <- [minX .. maxX]] : f (y + 1)

sumVariants :: (Num a, Eq a, Ord a) => a -> [a] -> [[a]]
sumVariants target choices
  | target == 0 = [[]]
  | target /= 0 && null choices = []
  | otherwise = do
      (a : t) <- init $ tails choices
      b <- sumVariants (target - a) t
      return (a : b)

primeFactors :: (Integral a) => a -> [a]
primeFactors a = f a primes []
  where
    primes = takeWhile (<= sqrtCeiling a) primeSeive
    f 1 _ ls = ls
    f x [] ls = x : ls
    f x (y : ys) ls
      | x `mod` y == 0 = f (x `div` y) (y : ys) (y : ls)
      | otherwise = f x ys ls

primeFactors' :: (Integral a) => a -> [(Int, a)]
primeFactors' = map ((,) <$> length <*> head) . group . primeFactors

factors :: (Integral a) => a -> [a]
factors x =
  let p = primeFactors' x
      f [] = [1]
      f ((n, a) : xs) = (*) <$> map (a ^) [0 .. n] <*> f xs
   in f p

sqrtCeiling :: (Integral a) => a -> a
sqrtCeiling = ceiling . sqrt . fromIntegral

primeSeive :: (Integral a) => [a]
primeSeive = f [2 ..]
  where
    f (x : xs) = x : f (filter ((/= 0) . (`mod` x)) xs)

data Nat = Z | S Nat deriving (Eq, Ord)

data SNat (n :: Nat) where
  SZ :: SNat Z
  SS :: SNat n -> SNat (S n)

data Vec (n :: Nat) a where
  Nil :: Vec 'Z a
  Cons :: a -> Vec n a -> Vec (S n) a

deriving instance (Eq a) => Eq (Vec n a)

deriving instance (Ord a) => Ord (Vec n a)

deriving instance Functor (Vec n)

deriving instance Foldable (Vec n)

instance Show Nat where
  show n = show' 0 n
    where
      show' n Z = "Nat" ++ show n
      show' n (S x) = show' (n + 1) x

-- instance Eq a => Eq (Vec 'Z a) where
--   Nil == Nil = True
-- instance (Eq a, Eq (Vec n a)) => Eq (Vec ('S n) a) where
--   Cons x xs == Cons y ys = x == y && xs == ys

instance (Show a) => Show (Vec n a) where
  show Nil = "<>"
  show (Cons x xs) = '<' : show x ++ show' xs
    where
      show' :: forall n. (Show a) => Vec n a -> String
      show' Nil = ">"
      show' (Cons y ys) = ',' : show y ++ show' ys

-- instance Functor (Vec 'Z) where
--   fmap _ Nil = Nil

-- instance Functor (Vec n) => Functor (Vec ('S n)) where
--   fmap f (Cons x xs) = Cons (f x) (fmap f xs)

instance Applicative (Vec 'Z) where
  pure _ = Nil
  Nil <*> Nil = Nil

instance (Applicative (Vec n)) => Applicative (Vec ('S n)) where
  pure a = Cons a (pure a)
  Cons f fs <*> Cons x xs = Cons (f x) (fs <*> xs)

instance (Num a) => Num (Vec 'Z a) where
  Nil + Nil = Nil
  Nil * Nil = Nil
  abs Nil = Nil
  signum Nil = Nil
  fromInteger _ = Nil
  negate Nil = Nil

instance (Num a, Num (Vec n a), Applicative (Vec n)) => Num (Vec ('S n) a) where
  Cons x xs + Cons y ys = Cons (x + y) (xs + ys)
  Cons x xs * Cons y ys = Cons (x * y) (xs * ys)
  abs (Cons x xs) = Cons (abs x) (abs xs)
  signum (Cons x xs) = Cons (signum x) (signum xs)
  fromInteger = pure . fromInteger
  negate (Cons x xs) = Cons (negate x) (negate xs)

instance IsList (Vec Z a) where
  type Item (Vec Z a) = a
  fromList _ = Nil
  toList _ = []

instance (Item (Vec n a) ~ a, IsList (Vec n a)) => IsList (Vec (S n) a) where
  type Item (Vec (S n) a) = a
  fromList (x : xs) = Cons x (fromList xs)
  fromList [] = error "The list ran out of items"
  toList (Cons x xs) = x : GHC.IsList.toList xs

manhattan :: (Num a) => Vec n a -> a
manhattan = sum . fmap abs

overlapEucVec :: (Alternative f, Ord a) => Vec n (a, a) -> Vec n (a, a) -> f (Vec n (a, a))
overlapEucVec Nil Nil = pure Nil
overlapEucVec (Cons (a, b) xs) (Cons (c, d) ys)
  | maxOfSmall < minOfBig = Cons (maxOfSmall, minOfBig) <$> overlapEucVec xs ys
  | otherwise = empty
  where
    maxOfSmall = max a c
    minOfBig = min b d

subtractEucVec :: (Ord a) => Vec n (a, a) -> Vec n (a, a) -> [Vec n (a, a)]
subtractEucVec Nil Nil = []
subtractEucVec (Cons (a, b) xs) (Cons (c, d) ys) =
  [Cons (x, y) ys | (x, y) <- [(max b c, d), (c, min a d)], y > x]
    ++ [Cons (x', y') rest | (x', y') <- [(max a c, min b d)], y' > x', rest <- subtractEucVec xs ys]

subtractEucVecs' :: (Ord a) => Vec n (a, a) -> [Vec n (a, a)] -> [Vec n (a, a)]
subtractEucVecs' x = concatMap (subtractEucVec x)

subtractEucVecs :: (Ord a) => [Vec n (a, a)] -> [Vec n (a, a)] -> [Vec n (a, a)]
subtractEucVecs xs ys = foldr' subtractEucVecs' ys xs

jointEucVec :: (Ord a) => Vec n (a, a) -> Vec n (a, a) -> [Vec n (a, a)]
jointEucVec x y = x : subtractEucVec x y

jointEucVecs' :: (Ord a) => [Vec n (a, a)] -> Vec n (a, a) -> [Vec n (a, a)]
jointEucVecs' xs y = y : concatMap (subtractEucVec y) xs

jointEucVecs :: (Ord a) => [Vec n (a, a)] -> [Vec n (a, a)]
jointEucVecs = foldl' jointEucVecs' []

fromVec :: Vec n a -> [a]
fromVec Nil = []
fromVec (Cons x xs) = x : fromVec xs

toVec :: SNat n -> [a] -> Vec n a
toVec SZ _ = Nil
toVec (SS _) [] = error "Given Vec length is longer than given list"
toVec (SS n) (x : xs) = Cons x $ toVec n xs

vZipWith :: (a -> b -> c) -> Vec n a -> Vec n b -> Vec n c
vZipWith _ Nil Nil = Nil
vZipWith f (Cons x xs) (Cons y ys) = Cons (f x y) $ vZipWith f xs ys

vTail :: Vec (S n) a -> Vec n a
vTail (Cons _ xs) = xs

vRead :: (Integral i) => Vec n a -> i -> a
vRead Nil _ = error "out of bound"
vRead (Cons x xs) i
  | i <= 0 = x
  | otherwise = vRead xs (i - 1)

vModify :: (Integral i) => Vec n a -> i -> (a -> a) -> Vec n a
vModify Nil _ _ = Nil
vModify xs'@(Cons x xs) i f
  | i < 0 = xs'
  | i == 0 = Cons (f x) xs
  | otherwise = Cons x (vModify xs (i - 1) f)

vWrite v i = vModify v i . const

pick :: Int -> [a] -> [[a]]
pick n l
  | n <= 0 = [[]]
  | otherwise = [x : xs' | (x : xs) <- tails l, xs' <- pick (n - 1) xs]

-- extEuc x y = (a, b, c) ~ ax + by = c where c = gcd x y
extEuc :: (Integral a) => a -> a -> (a, a, a)
extEuc a b = go a 1 0 b 0 1
  where
    go r0 s0 t0 r1 s1 t1
      | r2 == 0 = (s1, t1, gcd r0 r1)
      | otherwise = go r1 s1 t1 r2 s2 t2
      where
        (q1, r2) = r0 `divMod` r1
        s2 = s0 - (q1 * s1)
        t2 = t0 - (q1 * t1)

-- crt (xr, x) (yr, y) = (xyr, xy) ~ xyr + xy * c = xr + x * a = yr + y * b
crt :: (Integral a) => (a, a) -> (a, a) -> Maybe (a, a)
crt (xr, x) (yr, y)
  | m == 0 = Just (d `mod` e, e)
  | otherwise = Nothing
  where
    l = xr - yr
    (a, b, c) = extEuc x y -- ax + by = c
    d = a * yr * (x `div` c) + b * xr * (y `div` c)
    e = lcm x y
    m = l `mod` c
