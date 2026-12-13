module Days.Day11 (solveA, solveB) where

import Control.Applicative
import Data.Functor
import Data.IntSet (IntSet)
import Data.IntSet qualified as S
import Data.Maybe
import Data.Text (Text)
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = P.Parsec Void Text

data Op = Plus | Minus
data Condition = Lt Int | Gt Int

data Line = Line Op Int (Maybe Condition)

intParser :: Parser Int
intParser = L.signed (pure ()) L.decimal

conditionParser :: Parser Condition
conditionParser = do
  _ <- P.string " if acc"
  comparison <- P.string " < " $> Lt <|>
                P.string " > " $> Gt
  n <- intParser
  pure $ comparison n

plusParser :: Parser Line
plusParser = do
  _ <- P.string "acc = acc + "
  n <- intParser
  condition <- P.optional conditionParser
  pure $ Line Plus n condition

subParser :: Parser Line
subParser = do
  _ <- P.string "acc = "
  n <- intParser
  _ <- P.string " - acc"
  condition <- P.optional conditionParser
  pure $ Line Minus n condition

lineparser :: Parser Line
lineparser = P.try plusParser <|> P.try subParser

type Input = [Line]
parser :: Parser Input
parser = lineparser `P.sepEndBy1` P.newline <* P.eof

solutionA :: Input -> Int
solutionA = foldl' apply 2026
  where
    apply n (Line op m condMay) = let
      doOp = case condMay of
        Nothing -> True
        Just (Lt d) -> n < d
        Just (Gt d) -> n > d
      opF = case op of
        Plus -> (+ m)
        Minus -> (m -)
      in if doOp then opF n else n

invert :: Line -> Int -> IntSet
invert (Line op m condMay) n = case (op, condMay) of
  (Plus, Nothing) ->  -- x + m = n
    S.singleton $ n - m
  (Minus, Nothing) -> -- m - x = n
    S.singleton $ m - n
  (Plus, Just (Lt d)) -> -- x + m = n  if  x < d
    S.fromList $ catMaybes $ [
      if n - m < d then Just (n - m) else Nothing,
      if n >= d then Just n else Nothing
    ]
  (Plus, Just (Gt d)) -> -- x + m = n  if  x > d
    S.fromList $ catMaybes $ [
      if n - m > d then Just (n - m) else Nothing,
      if n <= d then Just n else Nothing
    ]
  (Minus, Just (Lt d)) -> -- m - x = n  if  x < d
    S.fromList $ catMaybes $ [
      if m - n < d then Just (m - n) else Nothing,
      if n >= d then Just n else Nothing
    ]
  (Minus, Just (Gt d)) -> -- m - x = n  if  x > d
    S.fromList $ catMaybes $ [
      if m - n > d then Just (m - n) else Nothing,
      if n <= d then Just n else Nothing
    ]

solutionB :: Input -> Int
solutionB = S.size . foldr apply (S.singleton 2026)
  where
    apply :: Line -> IntSet -> IntSet
    apply line !ints = S.unions $ map (invert line) $ S.toList ints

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
