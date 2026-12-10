module Days.Day07 (solveA, solveB) where

import Control.Applicative
import Data.Bifunctor
import Data.Functor
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe
import Data.Text (Text)
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L
import Data.List (iterate')

type Parser = P.Parsec Void Text

data Instruction = At (Int, Int)
                 | Relative String (Int, Int)
                 | Between String String
  deriving (Eq, Show)
  
locationParser :: Parser String
locationParser = P.many P.upperChar

atParser :: Parser (String, Instruction)
atParser = do
  loc <- locationParser
  _ <- P.string " is at "
  x <- L.decimal
  _ <- P.char ','
  y <- L.decimal
  pure $ (loc, At (x, y))

relativeParser :: Parser (String, Instruction)
relativeParser = do
  loc <- locationParser
  _ <- P.string " is "
  xsign <-
    P.char '+' $> id <|>
    P.char '-' $> negate
  x <- L.decimal
  _ <- P.char ','
  ysign <-
    P.char '+' $> id <|>
    P.char '-' $> negate
  y <- L.decimal
  _ <- P.string " from "
  other <- locationParser
  pure $ (loc, Relative other (xsign x, ysign y))

betweenParser :: Parser (String, Instruction)
betweenParser = do
  loc <- locationParser
  _ <- P.string " is between "
  x <- locationParser
  _ <- P.string " and "
  y <- locationParser
  pure $ (loc, Between x y)

lineParser :: Parser (String, Instruction)
lineParser = P.try atParser <|> P.try relativeParser <|> P.try betweenParser

type Input = [(String, Instruction)]
parser :: Parser Input
parser = lineParser `P.sepEndBy1` P.newline <* P.eof

coordsOf :: [(String, Instruction)] -> String -> (Int, Int)
coordsOf instructions loc = coordsOf' loc
  where
    instructionMap = M.fromList instructions
    coordsOf' :: String -> (Int, Int)
    coordsOf' l = case instructionMap M.! l of
      At (x, y) -> (x, y)
      Relative l' (dx, dy) -> bimap (+ dx) (+ dy) $ coordsOf' l'
      Between a b -> let
        (ax, ay) = coordsOf' a
        (bx, by) = coordsOf' b
        in ((ax + bx) `div` 2, (ay + by) `div` 2)
      

solutionA :: Input -> (Int, Int)
solutionA instructions = coordsOf instructions "SHOVEL"

propagateStrict :: [(String, Instruction)] -> Map String (Double, Double) -> Map String (Double, Double)
propagateStrict instructions m = foldr ($) m
  [ M.alter (setStrict xy l) l
  | i <- instructions
  , (l, xy) <- updates i
  ]
  where
    updates (l, instruction) =
      case instruction of
        At (x, y) -> [(l, (fromIntegral x, fromIntegral y))]
        Relative l' (dx, dy) -> catMaybes
          [ do
              (x, y) <- M.lookup l' m
              pure (l, (x + fromIntegral dx, y + fromIntegral dy))
          , do
              (x, y) <- M.lookup l m
              pure (l', (x - fromIntegral dx, y - fromIntegral dy))
          ]
        Between l1 l2 -> catMaybes
          [ do
              (x1, y1) <- M.lookup l1 m
              (x2, y2) <- M.lookup l2 m
              pure (l, ((x1 + x2) / 2, (y1 + y2) / 2))
          , do
              (x, y) <- M.lookup l m
              (x2, y2) <- M.lookup l2 m
              pure (l1, (2 * x - x2, 2 * y - y2))
          , do
              (x, y) <- M.lookup l m
              (x1, y1) <- M.lookup l1 m
              pure (l2, (2 * x - x1, 2 * y - y1))
          ]
    setStrict xy l mxy =
      case mxy of
        Nothing -> Just xy
        Just xy_ -> if xy == xy_ then Just xy else error ("tried to set " ++ l ++ " to " ++ show xy ++ " when it already is " ++ show xy_)

solutionB :: Input -> _
solutionB instructions =
  let
    f = propagateStrict instructions
    finalAssignments = until (M.member "X") (propagateStrict instructions) M.empty
    iterations = iterate' f M.empty
  in map snd $ takeWhile (uncurry (/=)) $ zipWith (,) iterations (drop 1 iterations)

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
