module Days.Day01 (solveA, solveB) where

import Data.List (sortOn)
import Data.Ord (Down(Down))
import Data.Text (Text)
import Data.Void (Void)

import Data.IntMap.Strict as M
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = P.Parsec Void Text

parser :: Parser [Int]
parser = L.decimal `P.sepEndBy1` P.newline

solutionA :: [Int] -> Int
solutionA ids = ans
  where
    counter :: M.IntMap Int
    counter = M.fromListWith (+) [(i, 1) | i <- ids]
    top3 :: (Int, Int, Int)
    top3 = case take 3 $ sortOn (Down . snd) $ M.toList counter of
      [a, b, c] -> (fst a, fst b, fst c)
      _ -> error "not enough"
    ans = case top3 of
      (a, b, c) -> a * b * c

solutionB :: [Int] -> Int
solutionB ids = ans
  where
    counter :: M.IntMap Int
    counter = M.fromListWith (+) [(i, 1) | i <- ids]
    top3 :: (Int, Int, Int)
    top3 = case take 3 $ sortOn (snd) $ M.toList counter of
      [a, b, c] -> (fst a, fst b, fst c)
      _ -> error "not enough"
    ans = case top3 of
      (a, b, c) -> a * b * c

solveA :: Text -> String
solveA input =
  case P.parse parser "" input of
    Left e    -> error (P.errorBundlePretty e)
    Right ids -> show $ solutionA ids

solveB :: Text -> String
solveB input =
  case P.parse parser "" input of
    Left e    -> error (P.errorBundlePretty e)
    Right ids -> show $ solutionB ids
