module Days.Day03 (solveA, solveB) where

import Control.Applicative
import Data.Functor
import Data.Text (Text)
import Data.Void (Void)

import Data.Vector (Vector, (!))
import Data.Vector qualified as V
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

type Parser = P.Parsec Void Text

parseCell :: Parser Bool
parseCell = P.string "." $> False
        <|> P.string "#" $> True

parseLine :: Parser (Vector Bool)
parseLine = V.fromList <$> P.some parseCell

type Field = Vector (Vector Bool)
parser :: Parser Field
parser = V.fromList <$> parseLine `P.sepEndBy1` P.newline

solutionA :: Field -> Int
solutionA field = let
  height = V.length field
  width = V.length $ field ! 0
  -- assumes topleft has a tree
  isSquare
    :: (Int, Int) -- topleft coord
    -> Int        -- size
    -> Bool
  isSquare (r, c) s =
    and [ r + s < height
        , c + s < width
        , field ! (r + s) ! c
        , field ! r ! (c + s)
        , field ! (r + s) ! (c + s)
        ]
  biggestPossibleSquare
    :: (Int, Int)  -- topleft coord
    -> Int
  biggestPossibleSquare (row, col) = min (height - row) (width - col)
  in length
    [ ()
    | (r, row) <- zip [0..] $ V.toList field
    , (c, cell) <- zip [0..] $ V.toList row
    , cell
    , s <- [1 .. biggestPossibleSquare (r, c)]
    , isSquare (r, c) s
    ]

solutionB' :: Field -> Int
solutionB' field = let
  height = V.length field
  width = V.length $ field ! 0
  -- assumes top has a tree
  isRotatedSquare
    :: (Int, Int) -- top coord
    -> (Int, Int) -- diff to next corner (clockwise); dr and dc have to be positive
    -> Bool
  isRotatedSquare (r, c) (dr, dc) = let
    otherVertices =
      [ (r + dr, c + dc)
      , (r + dc, c - dr)
      , (r + dr + dc , c + dc - dr)
      ]
    in and
      [ dr > 0
      , dc > 0
      , all (< height) (map fst otherVertices)
      , all (< width) (map snd otherVertices)
      , all (>= 0) (map snd otherVertices)
      , all (\(r', c') -> field ! r' ! c') otherVertices
      ]
  in length
    [ ()
    | (r, row) <- zip [0..] $ V.toList field
    , (c, cell) <- zip [0..] $ V.toList row
    , cell
    , dr <- [0 .. height - r]
    , dc <- map (subtract c) [0 .. width]
    , isRotatedSquare (r, c) (dr, dc)
    ]

solutionB :: Field -> Int
solutionB field = solutionA field + solutionB' field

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
