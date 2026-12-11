module Y26.D03 where

import Data.List
import Data.Text (Text, unpack, split)
import Data.Text.IO as TIO
import System.IO ()


h :: Int -> [Int] -> [(Int, Int)]
h a (x : xs) = (a, x) : h a xs
h a [] = []

g :: [Int] -> [(Int, Int)]
g (x : xs) = h x xs ++ g xs
g [] = []

parseInput :: Text -> [[(Int, Int)]]
parseInput t = map g . map (findIndices (== '#')) . map unpack $ split (== '\n') t

checkSquare :: (Int, Int) -> [[(Int, Int)]] -> Bool
checkSquare u ls = 
  let delta = snd u - fst u - 1
  in if length ls > delta then elem u $ ls !! delta else False

checkLine :: [(Int, Int)] -> [[(Int, Int)]] -> Int
checkLine (p : ps) [] = 0
checkLine (p : ps) i = (if checkSquare p i then 1 else 0) + checkLine ps i
checkLine [] _ = 0

soln1 :: [[(Int, Int)]] -> Int
soln1 [s] = 0
soln1 (l : ls) = checkLine l ls + soln1 ls
soln1 [] = 0

main :: IO ()
main = do
  raw <- TIO.readFile "../../input/y2026/d03.txt"
  let input = parseInput raw
  print $ soln1 input
