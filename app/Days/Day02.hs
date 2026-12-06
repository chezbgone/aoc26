module Days.Day02 (solveA, solveB) where

import Control.Applicative ((<|>))
import Data.Functor (($>))
import Data.List (sortOn)
import Data.Ord (Down(..))
import Data.Text (Text)
import Data.Void (Void)

import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

type Parser = P.Parsec Void Text

-- order rearranged for part b
data Color = O | Y | G | B | V | R
  deriving (Eq, Ord, Show)

parseColor :: Parser Color
parseColor = P.char 'r' $> R
         <|> P.char 'o' $> O
         <|> P.char 'y' $> Y
         <|> P.char 'g' $> G
         <|> P.char 'b' $> B
         <|> P.char 'v' $> V

type Input = [Color]
parser :: Parser Input
parser = P.many parseColor

solutionA :: Input -> Int
solutionA colors = snd $ foldl' step (initialWaypoints, 0) colors
  where
    initialWaypoints = cycle [R, O, Y, G, B, V]
    step :: ([Color], Int) -> Color -> ([Color], Int)
    step (_:wps, !acc) = step' (wps, acc + 1)
    step (_, _) = error "waypoints should be infinite"

    step' (waypoints, acc) nextColor =
      case waypoints of
        c:_ | c == nextColor -> (waypoints, acc)
        _:cs | otherwise -> fmap (+1) $ step' (cs, acc) nextColor
        _ -> error "waypoints should be infinite"

solutionB :: Input -> Int
solutionB colors = solutionA betterColors
  where
    betterColors = sortOn Down colors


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
