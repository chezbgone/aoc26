{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (catch)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TextIO
import Network.HTTP.Client (redirectCount)
import Network.HTTP.Simple
  ( HttpException
  , getResponseBody
  , httpBS
  , parseRequest
  , setRequestCheckStatus
  , setRequestHeader
  )
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- BEGIN generated day imports
import Days.Day01 qualified as Day01
import Days.Day02 qualified as Day02
import Days.Day03 qualified as Day03
import Days.Day04 qualified as Day04
import Days.Day05 qualified as Day05
import Days.Day06 qualified as Day06
import Days.Day07 qualified as Day07
import Days.Day08 qualified as Day08
import Days.Day09 qualified as Day09
import Days.Day10 qualified as Day10
import Days.Day11 qualified as Day11
-- END generated day imports

class TextLike a where
  fromText :: Text -> a
  toText :: a -> Text

instance TextLike Text where
  fromText = id
  toText = id

instance TextLike String where
  fromText = Text.unpack
  toText = Text.pack

adaptSolver :: (TextLike a, TextLike b) => (a -> b) -> Text -> Text
adaptSolver solve = toText . solve . fromText

solverForDay :: Integer -> Maybe (Text -> Text, Text -> Text)
solverForDay day = case day of
  -- BEGIN generated day solvers
  1 -> Just (adaptSolver Day01.solveA, adaptSolver Day01.solveB)
  2 -> Just (adaptSolver Day02.solveA, adaptSolver Day02.solveB)
  3 -> Just (adaptSolver Day03.solveA, adaptSolver Day03.solveB)
  4 -> Just (adaptSolver Day04.solveA, adaptSolver Day04.solveB)
  5 -> Just (adaptSolver Day05.solveA, adaptSolver Day05.solveB)
  6 -> Just (adaptSolver Day06.solveA, adaptSolver Day06.solveB)
  7 -> Just (adaptSolver Day07.solveA, adaptSolver Day07.solveB)
  8 -> Just (adaptSolver Day08.solveA, adaptSolver Day08.solveB)
  9 -> Just (adaptSolver Day09.solveA, adaptSolver Day09.solveB)
  10 -> Just (adaptSolver Day10.solveA, adaptSolver Day10.solveB)
  11 -> Just (adaptSolver Day11.solveA, adaptSolver Day11.solveB)
  -- END generated day solvers
  _ -> Nothing

loadInput :: Integer -> IO Text
loadInput day = do
  let file = printf "input/day%02d" day
  cached <- doesFileExist file
  unless cached (downloadInput day file)
  TextIO.readFile file

-- downloads input to file
downloadInput :: Integer -> FilePath -> IO ()
downloadInput day file = do
  cookie <- Text.strip <$> TextIO.readFile "COOKIE_SECRET"
  request <- parseRequest (printf "https://adventofcode.com/2026/day/%d/input" day)
  let authenticated =
        setRequestHeader "Cookie" [encodeUtf8 cookie]
          . setRequestHeader "User-Agent" ["aoc26 (local Advent of Code input runner)"]
          $ setRequestCheckStatus (request {redirectCount = 0})
  response <- httpBS authenticated `catch` \(_ :: HttpException) ->
    die "couldn't download input"
  createDirectoryIfMissing True "input"
  BS.writeFile file (getResponseBody response)

usage :: String
usage = "usage: cabal run aoc26 -- <day>"

-- send usage if input is None
orUsage :: Maybe a -> IO a
orUsage = maybe (die usage) pure

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"] -> putStrLn usage
    [arg] -> do
      day <- orUsage (readMaybe arg)
      (solveA, solveB) <- orUsage (solverForDay day)
      input <- loadInput day
      TextIO.putStrLn (solveA input)
      TextIO.putStrLn (solveB input)
    _ -> die usage
