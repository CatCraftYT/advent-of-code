{-# LANGUAGE TupleSections #-}
module Main where
import qualified Data.IntMap as M
import Data.Bifunctor (second)
import Data.Maybe (mapMaybe)

-- X -> Y -> (is tree)
type GridPoints = M.IntMap (M.IntMap Bool)
-- X and Y position
type Position = (Int, Int)
-- Corner positions of square (tl, tr, bl, br)
type Square = (Position, Position, Position, Position)

vectorAdd :: Num a => (a, a) -> (a, a) -> (a, a)
vectorAdd (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

getTreePositions :: GridPoints -> [Position]
getTreePositions = concatMap ((\(y, row) -> map ((,y) . fst) row) . second M.assocs) . M.assocs

lookupPosition :: Position -> GridPoints -> Maybe Bool
lookupPosition (x, y) grid = M.lookup y grid >>= M.lookup x

getSquares :: GridPoints -> [Position] -> Position -> [Square]
getSquares grid trees p@(x,y) = mapMaybe formSquare treesBelow
  where treesBelow = filter (\(x1,y1) -> (x1 >= x) && (y1 > y)) $ trees
        formSquare (x1, y1) = do
          cIsTree <- lookupPosition c grid
          dIsTree <- lookupPosition d grid
          if (cIsTree && dIsTree) then
            Just (a, b, c, d)
          else
            Nothing
          where -- A, B, C and D are square points (top left, top right, bottom left, bottom right)
                a = p
                b = (x1, y1)
                (ab1, ab2) = (x1 - x, y1 - y)
                ac = (ab2, -ab1)  -- AB rotated 90 degrees CW
                c = vectorAdd a ac
                d = vectorAdd b ac

solve :: GridPoints -> Int
solve grid = length . concatMap (getSquares grid trees) $ trees
  where trees = getTreePositions grid

parse :: String -> GridPoints
parse = foldl parseRow M.empty . zip [0..] . lines
  where parseRow gridMap (y, row) = M.insert y (foldl parseCol M.empty . zip [0..] $ row) gridMap
        parseCol rowMap (x, char)
          | isTree char = M.insert x True rowMap
          | otherwise = rowMap
        isTree = (=='#')

main :: IO ()
main = do
  input <- readFile "inputs/day3.txt"
  print (solve . parse $ input)
