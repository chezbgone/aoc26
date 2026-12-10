{-# LANGUAGE OrPatterns #-}
module Days.Day09 (solveA, solveB) where

import Control.Applicative
import Control.Monad
import Data.Functor
import Data.List
import Data.Maybe
import Data.Text (Text)
import Data.Vector.Strict (Vector, (!))
import Data.Vector.Strict qualified as V
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Debug.Trace

type Parser = P.Parsec Void Text

data Cell = Rock
          | Damaged
          | Vertical
          | Horizontal
          | CornerTL
          | CornerTR
          | CornerBL
          | CornerBR
  deriving Eq

instance Show Cell where
  show c = case c of
    Rock -> "#"
    Damaged -> "."
    Vertical -> "|"
    Horizontal -> "-"
    CornerTL -> "F"
    CornerTR -> "7"
    CornerBL -> "L"
    CornerBR -> "J"

cellParser :: Parser Cell
cellParser = P.char '#' $> Rock <|>
           P.char '.' $> Damaged <|>
           P.char '|' $> Vertical <|>
           P.char '-' $> Horizontal <|>
           P.char 'F' $> CornerTL <|>
           P.char '7' $> CornerTR <|>
           P.char 'L' $> CornerBL <|>
           P.char 'J' $> CornerBR

type Grid = Vector (Vector Cell)
parser :: Parser Grid
parser = V.fromList <$> parseRow `P.sepEndBy1` P.newline <* P.eof
  where parseRow = V.fromList <$> some cellParser

-- returns Rock if border
-- (north, east, south, west)
neighbors :: Grid -> Int -> Int -> (Cell, Cell, Cell, Cell)
neighbors grid row col = let
  shift (dr, dc) = (row + dr, col + dc)
  (up, right, down, left) = (shift (-1, 0), shift (0, 1), shift (1, 0), shift (0, -1))
  get (r, c) = fromMaybe Rock $ do
    r' <- grid V.!? r
    r' V.!? c
  in (get up, get right, get down, get left)

data Direction = Up | DirRight | Down | DirLeft
  deriving Show

connects :: Direction -> Cell -> Bool
connects dir c =
  case (dir, c) of
    (Up, (Vertical; CornerTL; CornerTR)) -> True
    (DirRight, (Horizontal; CornerTR; CornerBR)) -> True
    (Down, (Vertical; CornerBL; CornerBR)) -> True
    (DirLeft, (Horizontal; CornerTL; CornerBL)) -> True
    _ -> False

blocks :: Direction -> Cell -> Bool
blocks dir c =
  case c of
    Rock -> True
    Damaged -> False
    _ -> not $ connects dir c

-- returns the old value if no deduction can be made
deduceCell :: Grid -> Int -> Int -> Cell
deduceCell grid row col =
  fromMaybe (grid ! row ! col) $ do
    guard (grid ! row ! col == Damaged)
    let (u, r, d, l) = neighbors grid row col
    -- if any two directions block, it has to connect the other two
    case (blocks Up u, blocks DirRight r, blocks Down d, blocks DirLeft l) of
      (True, _, True, _) -> Just Horizontal
      (_, True, _, True) -> Just Vertical
      (True, True, _, _) -> Just CornerTR
      (True, _, _, True) -> Just CornerTL
      (_, True, True, _) -> Just CornerBR
      (_, _, True, True) -> Just CornerBL
      -- if any two are pipes coming in, it has to connect those
      _ -> case (connects Up u, connects DirRight r, connects Down d, connects DirLeft l) of
        (True, _, True, _) -> Just Vertical
        (_, True, _, True) -> Just Horizontal
        (True, True, _, _) -> Just CornerBL
        (True, _, _, True) -> Just CornerBR
        (_, True, True, _) -> Just CornerTL
        (_, _, True, True) -> Just CornerTR
        _ -> Nothing


repairStep :: Grid -> Grid
repairStep grid =
  flip V.imap grid $ \r row ->
    flip V.imap row $ \c _ ->
      deduceCell grid r c

pp :: Grid -> String
pp grid = intercalate "\n" $ V.toList $ V.map ppRow grid
  where
    ppRow row = concat $ V.toList $ V.map show row

solutionA :: Grid -> Int
solutionA grid = sum $ V.map sum costs
  where
    steps = iterate repairStep grid
    finalGrid = -- traceWith pp $
      snd $ head $ dropWhile (\(g, g') -> g /= g') $ zip steps (drop 1 steps)
    cost c = case c of
      Vertical -> 2
      Horizontal -> 3
      CornerTL -> 5
      CornerTR -> 7
      CornerBL -> 11
      CornerBR -> 13
      _ -> 0
    costs = flip V.imap finalGrid $ \r row ->
      flip V.imap row $ \c cell ->
        cost cell * (1 + r + 1000 * c)

solveA :: Text -> String
solveA input =
  case P.parse parser "" input of
    Left e    -> error (P.errorBundlePretty e)
    Right ids -> show $ solutionA ids

solveB :: Text -> String
solveB _ = "part b not implemented yet"
