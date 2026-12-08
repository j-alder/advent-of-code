module Y26.D08 where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO


type Spec = (Text, Int, Int)

parseInput :: Text -> Spec
parseInput txt = f $ map (last) $ map (T.split (== ' ')) $ T.split (== '\n') txt
  where
    f :: [Text] -> Spec
    f t = (t !! 0, read . T.unpack $ t !! 1, read . T.unpack $ t !! 2)

step :: Spec -> Int -> Text
step (t, s, l) n
  | T.length t >= s + l = fst $ T.splitAt l $ snd $ T.splitAt (s-1) t
  | otherwise = step (expanded, s, l) (n + 1)
  where
    -- ("abcdea", 60, 8)
    -- "bc"  <- ("bc", "dea") <- "bcdea" <- ("a", "bcdea")
    nth = fst $ T.splitAt n $ snd $ T.splitAt (n-1) t
    -- "abcdea" + "cb" -> "abcdeacb"
    expanded = t <> T.reverse nth

main :: IO ()
main = do
  raw <- TIO.readFile "../../input/y2026/d08.txt"
  let input = parseInput raw
      (t, s, l) = input
  print $ step input 1