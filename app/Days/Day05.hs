module Days.Day05 (solveA, solveB) where

import Control.Applicative
import Data.Char
import Data.List
import Data.IntSet qualified as IS
import Data.Text (Text)
import Data.Void (Void)
import Numeric (showOct)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

type Parser = P.Parsec Void Text

data Key = Append Char
         | Multiply Int
         | Divide Int
         | Replace Char Char
         | Octal
         | Backspace
  deriving Show

parseKey :: Parser Key
parseKey = asum $ map bracketed
  [ Append <$> P.digitChar
  , Multiply <$> (P.char '*' *> parseDigit)
  , Divide <$> (P.char '/' *> parseDigit)
  , Replace <$> P.digitChar <*> (P.string "->" *> P.digitChar)
  , Octal <$ P.string "oct"
  , Backspace <$ P.string "bksp"
  ]
  where
    bracketed = P.try . P.between (P.char '[') (P.char ']')
    parseDigit = digitToInt <$> P.digitChar

type Keys = [Key]
parser :: Parser Keys
parser = parseKey `P.sepEndBy1` P.hspace <* optional P.eol <* P.eof

action :: Key -> Int -> Int
action k n =
  case k of
    Append d -> read $ show n ++ [d]
    Multiply d -> n * d
    Divide d -> n `div` d
    Replace s t -> read $ map (\d -> if d == s then t else d) $ show n
    Octal -> read $ showOct n ""
    Backspace -> n `div` 10

solutionA :: Keys -> Int
solutionA keys = IS.foldl' (+) 0 $ expand $ expand $ expand $ IS.singleton 0
  where
    actions = map action keys
    expand nums =
      let newNums = IS.fromList $ liftA2 ($) actions (IS.toList nums)
      in nums `IS.union` newNums

solutionB :: Keys -> Int
solutionB keys = sumIS $ snd $ last increasingFrontiers
  where
    actions = map action keys
    limitedActions = [\n -> (if act n >= 10000 then n else act n) | act <- actions]
    expand nums =
      let newNums = IS.fromList $ liftA2 ($) limitedActions (IS.toList nums)
      in nums `IS.union` newNums
    frontiers = iterate' expand (IS.singleton 0)
    pairwiseFrontiers = zip frontiers (drop 1 frontiers)
    increasingFrontiers = takeWhile (uncurry (/=)) pairwiseFrontiers
    sumIS = IS.foldl' (+) 0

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
