module Main where
import qualified Data.IntMap as M
import Data.Maybe (fromJust)

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Enum, Show, Eq, Bounded)
type WaypointCounts = M.IntMap Int

distance :: Waypoint -> Waypoint -> Int
distance w1 w2
  | w1 == w2 = 6   -- Travelling to the same color requires going all the way around
  | otherwise = (fromEnum w2 - fromEnum w1) `mod` 6

addWaypointToCount :: Waypoint -> WaypointCounts -> WaypointCounts
addWaypointToCount w c = M.insertWith (+) (fromEnum w) 1 c

countWaypointTypes :: [Waypoint] -> WaypointCounts
countWaypointTypes = foldr addWaypointToCount (M.fromDistinctAscList [(0,0), (1,0), (2,0), (3,0), (4,0), (5,0)])

getMaximumDistanceWaypoints :: WaypointCounts -> [Waypoint]
getMaximumDistanceWaypoints counts = concat [
    replicate nRed Red,
    replicate nViolet Violet,
    replicate nBlue Blue,
    replicate nGreen Green,
    replicate nYellow Yellow,
    replicate nOrange Orange
  ]
  where [nRed, nOrange, nYellow, nGreen, nBlue, nViolet] = map snd . M.assocs $ counts

-- Sum the distance between sequential pairs of waypoints
solveDistances :: [Waypoint] -> Int
solveDistances [] = 0
solveDistances [_] = 0
solveDistances (w1:w2:ws) = (distance w1 w2) + (solveDistances (w2:ws))

-- Generate the string which results in the maximum distance, then calculate it
-- using the part 1 method. I'm fairly sure there's a way to calculate this in
-- one go (since the max string is very predictable), but this is Easier.
solve :: [Waypoint] -> Int
solve = solveDistances . (Red:) . getMaximumDistanceWaypoints . countWaypointTypes

parse :: String -> [Waypoint]
parse = map letterToWp . filter (`elem` "roygbv")
  where letterToWp 'r' = Red
        letterToWp 'o' = Orange
        letterToWp 'y' = Yellow
        letterToWp 'g' = Green
        letterToWp 'b' = Blue
        letterToWp 'v' = Violet
        letterToWp _ = error "Unknown input"

main :: IO ()
main = do
  input <- readFile "inputs/day2.txt"
  print (solve . parse $ input)
