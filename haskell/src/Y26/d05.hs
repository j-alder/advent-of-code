module Y26.D05 where

import Control.Monad (replicateM)
import Data.Char (digitToInt, intToDigit)
import Data.List (permutations)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO


data Button =
  NumButton Char
  | ArithButton Char Char
  | Octal
  | Backspace
  | Replace Char Char
  | Undefined
  deriving Show

append :: Char -> String -> String
append a s
  | s == "0" = [a]
  | otherwise = s <> [a]

multiply :: String -> Char -> String
multiply s c
  | s == "0" = s
  | otherwise = show $ digitToInt c * read s

divide :: String -> Char -> String
divide s c
  | s == "0" = s
  | otherwise = show $ read s `div` digitToInt c

replace :: Char -> Char -> String -> String
replace a b = map (\c -> if c == a then b else c)

octal :: String -> String
octal s
  | s == "0" = "0"
  | otherwise = toOctal (read s) []
  where
    toOctal :: Int -> [Int] -> String
    toOctal n ns
      | n == 0 = map intToDigit ns
      | otherwise = toOctal (quot n 8) (mod n 8 : ns)

testOctal :: (Int, Int) -> String
testOctal (a, b) =
  let result = octal (show a)
  in if result == show b then "correct" else "failed: expected " <> show b <> ", got " <> result

bksp :: String -> String
bksp s
  | length s == 1 = "0"
  | otherwise = init s

press :: Button -> String -> String
press b cv = case b of
  NumButton n -> append n cv
  ArithButton op n -> case op of
    '*' -> multiply cv n
    _ -> divide cv n
  Octal -> octal cv
  Backspace -> bksp cv
  Replace a b -> replace a b cv
  Undefined -> cv

parseButtons :: Text -> [Button]
parseButtons t = map (toButton . stripBrackets) $ T.words t
  where
    stripBrackets :: Text -> Text
    stripBrackets t = T.tail $ fst $ T.breakOn (T.pack "]") t

    toButton :: Text -> Button
    toButton t
      | T.length t == 1 = NumButton $ T.head t
      | t == (T.pack "oct") = Octal
      | t == (T.pack "bksp") = Backspace
      | T.length t == 4 = Replace (T.head t) (T.last t)
      | otherwise = ArithButton (T.head t) (T.last t)

microwave :: (Button, Button, Button) -> Int
microwave (f, s, t) = read . press t . press s $ press f "0"

perm :: [Button] -> [(Button, Button, Button)]
perm bs =
  let a = [ (x, Undefined, Undefined) | x <- bs ]
      b = [ (x, y, Undefined) | [x, y] <- replicateM 2 bs ]
      c = [ (x, y, z) | [x, y, z] <- replicateM 3 bs ]
  in a <> b <> c

main :: IO ()
main = do
  raw <- TIO.readFile "../../input/y2026/d05.txt"
  let buttons = parseButtons raw
      p = perm buttons
      x = foldl' (\a v -> S.insert (microwave v) a) S.empty p
  print (sum x)