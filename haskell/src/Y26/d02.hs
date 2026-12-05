module Y26.D01 where

import Data.List (sortBy, findIndex)
import System.IO


cToN :: Char -> Int
cToN c = case c of
  'r' -> 0
  'o' -> 1
  'y' -> 2
  'g' -> 3
  'b' -> 4
  _ -> 5

parseInput1 :: String -> [Int]
parseInput1 s = map cToN $ take (length s - 1) s

parseInput2 :: String -> [Int]
parseInput2 s = map (\e -> if e == 6 then 0 else e) . sortBy (\a b -> compare b a) . map (\e -> if e == 0 then 6 else e) $ parseInput1 s

distance :: Int -> Int -> Int
distance f t
  | f == t = 6
  | f < t = t - f
  | otherwise = 6 - (f - t)

traverse' :: Int -> [Int] -> Int
traverse' c (x : xs) = distance c x + traverse' x xs
traverse' c [] = 0

main :: IO ()
main = do
  raw <- readFile "../../input/y2026/d02.txt"
  print $ traverse' 0 $ parseInput1 raw
  print $ traverse' 0 $ parseInput2 raw
