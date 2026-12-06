module Main where
import qualified Data.IntMap as M
import Data.Bifunctor (first, second)
import Data.List (singleton)

-- (Position, Color)
type BarcodeColor = (Int, Char)

-- With the positions of all colors `x_i`, get the smallest N where all
-- identical `x_i mod N` also have the same color. This is basically finding the
-- smallest N such that all the colors can 'fit within it' without overlapping.
getModulus :: [BarcodeColor] -> Int
getModulus ns = getModulus' 1
  where getModulus' n
          | length ns == 0 = 1
          | length ns == 1 = 1
          -- This modulus is correct if all positions that go to the same number have the same color
          | all (\(_, cs) -> all (==(head cs)) cs) results = n
          | otherwise = getModulus' (n + 1)
          where modded = map (first (`mod` n)) $ ns
                results = M.assocs . M.fromListWith (++) . map (second singleton) $ modded

solve :: String -> Int
solve = sum . map getModulus . parse

parse :: String -> [[BarcodeColor]]
parse = map getColorPositions . lines
  where getColorPositions = filter ((/='?') . snd) . zip [0..]

main :: IO ()
main = do
  input <- readFile "inputs/day4.txt"
  print (solve input)
