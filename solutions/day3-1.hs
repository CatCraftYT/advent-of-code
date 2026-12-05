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

getTreePositions :: GridPoints -> [Position]
getTreePositions = concatMap ((\(y, row) -> map ((,y) . fst) row) . second M.assocs) . M.assocs

lookupPosition :: Position -> GridPoints -> Maybe Bool
lookupPosition (x, y) grid = M.lookup y grid >>= M.lookup x

getSquares :: GridPoints -> [Position] -> Position -> [Square]
getSquares grid trees (x,y) = mapMaybe formSquare treesOnRow
  where treesOnRow = filter ((>x) . fst) . filter ((==y) . snd) $ trees
        formSquare (x1, _) = do
          bottomLeftIsTree <- lookupPosition bottomLeft grid
          bottomRightIsTree <- lookupPosition bottomRight grid
          if (bottomLeftIsTree && bottomRightIsTree) then
            Just (topLeft, topRight, bottomLeft, bottomRight)
          else
            Nothing
          where sideLength = x1 - x
                topLeft = (x, y)
                topRight = (x1, y)
                bottomLeft = (x, y + sideLength)
                bottomRight = (x1, y + sideLength)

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
