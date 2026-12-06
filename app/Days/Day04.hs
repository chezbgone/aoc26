module Days.Day04 (solveA, solveB) where

import Control.Applicative
import Data.Either
import Data.Functor
import Data.List
import Data.Maybe
import Data.Text (Text)
import Data.Vector (Vector, (!), (//))
import Data.Vector qualified as V
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

type Parser = P.Parsec Void Text

data Color = R | O | Y | G | B | V
  deriving (Eq, Ord, Show)

parseColor :: Parser (Maybe Color)
parseColor = P.char 'r' $> Just R
         <|> P.char 'o' $> Just O
         <|> P.char 'y' $> Just Y
         <|> P.char 'g' $> Just G
         <|> P.char 'b' $> Just B
         <|> P.char 'v' $> Just V
         <|> P.char '?' $> Nothing

type Barcode = [Maybe Color]
parser :: Parser [Barcode]
parser = do
  some parseColor `P.sepEndBy1` P.newline <* P.eof

solutionA :: [Barcode] -> Int
solutionA bcs = let
  rollupable :: Barcode -> Int -> Bool
  rollupable bc n = isRight $ foldl' rollup (Right $ V.replicate n Nothing) (zip (cycle [0 .. n - 1]) bc)
    where
      rollup
        :: Either () (Vector (Maybe Color))
        -> (Int, Maybe Color)
        -> Either () (Vector (Maybe Color))
      rollup ebuckets (i, mc) = do
        buckets <- ebuckets
        let mc' = buckets ! i
        case (mc, mc') of
          (Nothing, _) -> pure buckets
          (Just c, Nothing) -> pure $ buckets // [(i, Just c)]
          (Just c, Just c')
            | c == c' -> pure buckets
            | otherwise -> Left ()
  optimize :: Barcode -> Int
  optimize bc = fromJust $ flip find [1..] $ rollupable bc
  in sum $ map optimize bcs

solutionB :: [Barcode] -> Int
solutionB bcs = solutionA [concat bcs]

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
