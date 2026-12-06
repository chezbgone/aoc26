module Days.DayNN (solveA, solveB) where

import Data.Text (Text)
import Data.Void (Void)

import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = P.Parsec Void Text

type Input = _
parser :: Parser Input
parser = _

solutionA :: Input -> Int
solutionA _ = _

solveA :: Text -> String
solveA input =
  case P.parse parser "" input of
    Left e    -> error (P.errorBundlePretty e)
    Right ids -> show $ solutionA ids

solveB :: Text -> String
solveB _ = "part b not implemented yet"
