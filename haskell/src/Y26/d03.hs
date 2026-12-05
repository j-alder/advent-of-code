module Y26.D03 where

import System.IO ()

main :: IO ()
main = do
  raw <- readFile "../../input/y2026/d02.txt"
  print raw