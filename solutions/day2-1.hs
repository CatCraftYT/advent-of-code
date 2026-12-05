module Main where

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet deriving (Enum, Show, Eq)

distance :: Waypoint -> Waypoint -> Int
distance w1 w2
  | w1 == w2 = 6   -- Travelling to the same color requires going all the way around
  | otherwise = (fromEnum w2 - fromEnum w1) `mod` 6

-- Sum the distance between sequential pairs of waypoints
solve :: [Waypoint] -> Int
solve [] = 0
solve [_] = 0
solve (w1:w2:ws) = (distance w1 w2) + (solve (w2:ws))

parse :: String -> [Waypoint]
parse = map letterToWp . filter (`elem` "roygbv") . ('r':)  -- Start on red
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
