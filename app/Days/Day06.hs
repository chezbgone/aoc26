module Days.Day06 (solveA, solveB) where

import Control.Monad.State as ST
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.Text (Text)
import Data.Vector.Mutable qualified as MV
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = P.Parsec Void Text

lineParser :: Parser (Int, IntSet)
lineParser = do
  n <- L.decimal
  _ <- P.string "-"
  adjs <- L.decimal `P.sepBy1` P.char ','
  pure (n, IS.fromList adjs)

parser :: Parser (IntMap IntSet)
parser = IM.fromList <$> lineParser `P.sepEndBy1` P.newline <* P.eof


fullAdj :: IntMap IntSet -> IntMap IntSet
fullAdj input = IM.unionWith IS.union input (IM.fromListWith IS.union newEdges)
  where
    newEdges =
      [ (n, IS.singleton v)
      | (v, neighbors) <- IM.toList input
      , n <- IS.toList neighbors
      ]

-- idea: remove edges with edgecount /= 4 until only 1 left
solutionA :: IntMap IntSet -> Int
solutionA adj = k
  where
    peel graph = IM.map (IS.filter (`IM.member` interior)) interior
      where interior = IM.filter (\a -> IS.size a == 4) graph

    lastNode = until (\im -> IM.size im == 1) peel (fullAdj adj)

    (k, _) = case IM.toList lastNode of
      [] -> error ""
      n:_ -> n

solutionB :: IntMap IntSet -> Int
solutionB adj = sidelength
  where
    sidelength = 41 -- sqrt (IM.size (fullAdj adj))

    -- constructGrid = do
    --   v <- MV.replicateM sidelength (MV.replicate sidelength Nothing)
    --   let (initialCorner, initialNeighbors) = IM.findMin $ IM.filterWithKey (\_ ns -> IS.size ns == 2) $ fullAdj adj
    --   _ <- ST.put $ IS.singleton initialCorner
    --   pure $ ST.get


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
