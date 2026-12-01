module Y26.D01 where

import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text qualified as T
import Data.Text (Text)
import Data.Text.IO qualified as TIO


parseInput :: Text -> [Int]
parseInput raw =
  map (read . T.unpack) . init $ T.split (== '\n') raw

setOrInc :: Maybe Int -> Int
setOrInc mv = case mv of
  Nothing -> 1
  Just v -> v + 1

incOrSet :: Int -> Map Int Int -> Map Int Int
incOrSet k m = case Map.lookup k m of
  Nothing -> Map.insert k 1 m
  Just _ -> Map.adjust (+1) k m

countOccurrence :: [Int] -> Map Int Int
countOccurrence = foldr incOrSet Map.empty

top :: Int -> ((Int, Int) -> (Int, Int) -> Ordering) -> Map Int Int -> [Int]
top n c m = map fst . take n . sortBy c $ Map.toList m

main :: IO ()
main = do
  raw <- TIO.readFile "../../input/y2026/d01.txt"
  let input = parseInput raw
      occurrence = countOccurrence input
      topthree = top 3 (\(_, a) (_, b) -> compare b a) occurrence
      ans1 = product topthree
      bottomthree = top 3 (\(_, a) (_, b) -> compare a b) occurrence
      ans2 = product bottomthree
  print ans1
  print ans2
