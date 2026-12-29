module Day10 where

import Data.Char (isSpace)
import Data.Either (fromLeft, fromRight, isRight)
import Data.List (foldl', sort)
import GHC.List (uncons)
import Paths_AOC2021

findCorrupted :: String -> String -> Either Int Int
findCorrupted ys [] =
  Right
    ( foldl'
        ( \acc x ->
            (acc * 5) + case x of
              '(' -> 1
              '[' -> 2
              '{' -> 3
              '<' -> 4
        )
        0
        ys
    )
findCorrupted ys (x : xs) = case (x, uncons ys) of
  ('}', Just ('{', ys)) -> findCorrupted ys xs
  (']', Just ('[', ys)) -> findCorrupted ys xs
  (')', Just ('(', ys)) -> findCorrupted ys xs
  ('>', Just ('<', ys)) -> findCorrupted ys xs
  ('}', _) -> Left 1197
  (']', _) -> Left 57
  (')', _) -> Left 3
  ('>', _) -> Left 25137
  (x, _) | x `elem` "{[(<" -> findCorrupted (x : ys) xs

day10 :: IO (String, String)
day10 = do
  input <- lines <$> (getDataDir >>= readFile . (++ "/input/input10.txt"))
  let
   !finalAnsa
    = show
    . sum
    $ map (fromLeft 0 . findCorrupted "") input
  let
   !finalAnsb
    = show
    . (\x -> x !! (length x `div` 2))
    . sort
    . map (fromRight 0)
    . filter isRight
    $ map (findCorrupted "") input
  pure (finalAnsa, finalAnsb)
