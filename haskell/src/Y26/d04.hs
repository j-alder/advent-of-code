module Y26.D04 where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO


parseInput :: Text -> [Text]
parseInput = T.split (== '\n')

main :: IO ()
main = do
  raw <- TIO.readFile "../../input/y2026/d04.test.txt"
  print raw