module Main where
import qualified Data.IntMap as M
import Data.List (sortBy)

getCounts :: [Int] -> [(Int, Int)]
getCounts numbers = M.assocs $ foldr foldF M.empty numbers
  where foldF n = M.insertWith (+) n 1

sortByFrequency :: [Int] -> [Int]
sortByFrequency numbers = map fst $ sortBy (\(_,f1) (_,f2) -> compare f1 f2) counts
  where counts = getCounts numbers

solve :: [Int] -> Int
solve = product . take 3 . sortByFrequency

parse :: String -> [Int]
parse = map read . lines

main :: IO ()
main = do
  input <- readFile "inputs/day1.txt"
  print (solve . parse $ input)
