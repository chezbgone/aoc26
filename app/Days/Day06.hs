module Days.Day06 (solveA, solveB) where

import Data.IntMap.Strict (IntMap, (!))
import Data.IntMap.Strict qualified as IM
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L
import Data.Maybe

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

reconstructGrid :: IntMap IntSet -> Vector (Vector Int)
reconstructGrid adj = V.scanl' nextRow topEdge firstOfRows
  where
    degree n = IS.size (adj ! n)
    corners = IM.filter (\is -> IS.size is == 2) adj
    (firstCorner, neighbors) = fromJust $ IM.lookupMin corners

    -- arbitrarily assign right and down directions
    (right, neighbors') = IS.deleteFindMin neighbors
    down = IS.findMin neighbors'
    
    -- find top and left edge
    only s = case IS.toList s of
      [x] -> x
      _   -> error "more than one item in set"
    findEdge prev cur
      | degree cur == 2 = [cur]
      | otherwise = cur : findEdge cur next
      where
        next = only $ IS.filter ((<= 3) . degree) $
          IS.delete prev (adj ! cur)
    topEdge = V.fromList $ firstCorner : findEdge firstCorner right
    firstOfRows = V.fromList $ findEdge firstCorner down

    nextRow :: Vector Int -> Int -> Vector Int
    nextRow prev leftmost =
      V.scanl' nextCell leftmost (V.zip prev (V.drop 1 prev))

    --  corner -- above
    --    |        |
    --   left  -- this
    nextCell :: Int -> (Int, Int) -> Int
    nextCell left (corner, above) =
      only $ IS.delete corner $ IS.intersection (adj ! left) (adj ! above)

type Point = (Rational, Rational)
type Matrix = (Point, Point)

sub :: Point -> Point -> Point
sub (x, y) (u, v) = (x - u, y - v)

add :: Point -> Point -> Point
add (x, y) (u, v) = (x + u, y + v)

columns :: Point -> Point -> Matrix
columns (a, c) (b, d) = ((a, b), (c, d))

inverse :: Matrix -> Matrix
inverse ((a,b), (c,d)) =
  ((d/det, -b/det), (-c/det, a/det))
  where det = a*d - b*c

apply :: Matrix -> Point -> Point
apply ((a,b), (c,d)) (x,y) =
  (a*x + b*y, c*x + d*y)

mul :: Matrix -> Matrix -> Matrix
mul m ((a,b), (c,d)) =
  columns (apply m (a,c)) (apply m (b,d))

transform :: (Point, Point, Point)
          -> (Point, Point, Point)
          -> Point -> Point
transform (p1, p2, p3) (q1, q2, q3) p = add (apply a p) t
  where
    source = columns (sub p2 p1) (sub p3 p1)
    dest = columns (sub q2 q1) (sub q3 q1)

    a = mul dest $ inverse source
    t = sub q1 $ apply a p1


solutionB :: IntMap IntSet -> Point
solutionB adj = align $ positions ! 2026
  where
    grid = reconstructGrid $ fullAdj adj
    positions = IM.fromList $
      [ (light, (fromIntegral x, fromIntegral y))
      | (y, row) <- V.toList (V.indexed grid)
      , (x, light) <- V.toList (V.indexed row)
      ]
    anchors = (positions ! 1, positions ! 2, positions ! 3)
    align = transform anchors ((47, 30), (29, 59), (56, 35))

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
