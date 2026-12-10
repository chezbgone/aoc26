module Days.Day10 (solveA, solveB) where

import Control.Applicative
import Data.Functor
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HM
import Data.HashPSQ (HashPSQ)
import Data.HashPSQ qualified as PQ
import Data.HashSet qualified as HS
import Data.Text (Text)
import Data.Vector.Strict (Vector, (!))
import Data.Vector.Strict qualified as V
import Data.Void (Void)
import Text.Megaparsec qualified as P
import Text.Megaparsec.Char qualified as P

type Parser = P.Parsec Void Text

data Cell = Path | Crystal | Robot | Shelter
  deriving (Eq, Show)

cellParser :: Parser Cell
cellParser = P.char '.' $> Path <|>
             P.char '#' $> Crystal <|>
             P.char '@' $> Robot <|>
             P.char 'S' $> Shelter

lineParser :: Parser (Vector Cell)
lineParser = V.fromList <$> some cellParser

type Region = Vector (Vector Cell)

regionParser :: Parser Region
regionParser = V.fromList <$> lineParser `P.sepEndBy1` P.newline

type Input = [Region]
parser :: Parser Input
parser = regionParser `P.sepEndBy1` P.newline

at :: Vector (Vector a) -> (Int, Int) -> a
at region (r, c) = region ! r ! c

findAll :: Cell -> Region -> [(Int, Int)]
findAll cellType region = let
  height = V.length region
  width = V.length $ region ! 0
  in [ (r, c)
     | r <- [0 .. height - 1]
     , c <- [0 .. width - 1]
     , region `at` (r, c) == cellType
     ]

robots :: Region -> [(Int, Int)]
robots = findAll Robot

-- returns length of path to shelter
shelterPathA :: Region -> (Int, Int) -> Int
shelterPathA region (row, col) = shelterPath' HS.empty (HS.singleton (row, col)) 0
  where
    isShelter rc = region `at` rc == Shelter

    neighbors (r, c) =
      [ (r + dr, c + dc)
      | (dr, dc) <- [(0, 1), (1, 0), (0, -1), (-1, 0)]
      , region `at` (r + dr, c + dc) /= Crystal
      ]

    shelterPath' visited frontier acc =
      if any isShelter frontier
      then acc
      else shelterPath' (HS.union visited frontier) (HS.fromList frontierPotential `HS.difference` visited) (acc + 1)
      where
        frontierPotential =
          [ n
          | f <- HS.toList frontier
          , n <- neighbors f
          ]

solveRegionA :: Region -> Int
solveRegionA region = sum $ map (shelterPathA region) $ robots region
 
solutionA :: Input -> Int
solutionA regions = product $ map solveRegionA regions


type State = [(Int, Int)]

-- PQ state heuristicToGoal
type PQ = HashPSQ State Int ()

insertIntoPQ :: [(State, Int)] -> PQ -> PQ
insertIntoPQ si pq = foldl (\pq_ (k, p) -> PQ.insert k p () pq_) pq si

solveRegionB :: Region -> Int
solveRegionB region = shelterPath (HM.singleton initialRobotSet 0) (PQ.singleton initialRobotSet 0 ())
  where
    initialRobotSet = robots region

    tryMove (dr, dc) (r, c) = if region `at` newRC == Crystal then (r, c) else newRC
      where newRC = (r + dr, c + dc)

    neighbors :: State -> [State]
    neighbors rcs =
      [ map (tryMove diff) rcs
      | diff <- [(0, 1), (1, 0), (0, -1), (-1, 0)]
      ]

    ends = findAll Shelter region
    dist (r, c) (r', c') = abs (r - r') + abs (c - c')
    heuristic rcs = maximum $ zipWith dist ends rcs

    -- A* search :buh:
    -- precondition: all keys of toVisit are in cost
    shelterPath :: HashMap State Int -> PQ -> Int
    shelterPath cost toVisit =
      case PQ.minView toVisit of
        Nothing -> error ""
        Just (current, _, (), toVisit') ->
          if current == ends
          then cost HM.! ends
          else let
            newCost = cost HM.! current + 1
            toExplore =
              [ next
              | next <- neighbors current
              , not (HM.member next cost) || newCost < cost HM.! next
              ]
            costUpdate = HM.fromList [(next, newCost) | next <- toExplore]
            queueUpdate = [(next, newCost + heuristic next) | next <- toExplore]
            newToVisit = insertIntoPQ queueUpdate toVisit'
            in shelterPath (HM.union costUpdate cost) newToVisit

solutionB :: Input -> Int
solutionB regions = product $ map solveRegionB regions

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
