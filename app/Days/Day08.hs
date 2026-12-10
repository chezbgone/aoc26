module Days.Day08 (solveA, solveB) where

import Control.Applicative
import Data.Text (Text)
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = P.Parsec Void Text

type Input = (String, Int, Int)
parser :: Parser Input
parser = do
  _ <- P.string "Seed: "
  seed <- some P.alphaNumChar
  _ <- P.string "\nPassword start: "
  start <- L.decimal
  _ <- P.string "\nPassword length: "
  len <- L.decimal
  pure (seed, start, len)


solutionA :: Input -> String
solutionA (seed, start, len) = let
  password = seed ++ concat [reverse (take (k + 1) (drop k password)) | k <- [0..]]
  in take len (drop (start - 1) password)


solveA :: Text -> String
solveA input =
  case P.parse parser "" input of
    Left e    -> error (P.errorBundlePretty e)
    Right ids -> solutionA ids

solveB :: Text -> String
solveB _ = "part b not implemented yet"
