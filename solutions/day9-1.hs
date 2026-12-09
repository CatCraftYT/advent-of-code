{-# LANGUAGE TupleSections #-}
module Main where
import Data.Array.IArray
import Data.Maybe (isJust, fromJust)
import Data.Bifunctor (second)
import Data.List (singleton, intercalate, find)

data Tile =
  Obstruction
  | Damaged
  | Vertical
  | Horizontal
  | CornerDR
  | CornerDL
  | CornerUR
  | CornerUL
  deriving (Show, Eq)
type Board = Array Int (Array Int Tile)

deriveTraces :: Board -> Board
deriveTraces b = foldr foldF b (assocs b)
  where foldF (y, row) board = (board//) . singleton . (y,) . (row//) . map (second fromJust) . filter (isJust . snd) . zip [0..] . map (uncurry (deriveTileType board y)) $ assocs row
        deriveTileType :: Board -> Int -> Int -> Tile -> Maybe Tile
        deriveTileType board y x Damaged
          | topConnects && bottomConnects && not leftConnects && not rightConnects = Just Vertical
          | not topConnects && not bottomConnects && leftConnects && rightConnects = Just Horizontal
          | topConnects && not bottomConnects && leftConnects && not rightConnects = Just CornerUL
          | topConnects && not bottomConnects && not leftConnects && rightConnects = Just CornerUR
          | not topConnects && bottomConnects && leftConnects && not rightConnects = Just CornerDL
          | not topConnects && bottomConnects && not leftConnects && rightConnects = Just CornerDR
          | leftNeverConnects && rightNeverConnects = Just Vertical
          | topNeverConnects && bottomNeverConnects = Just Horizontal
          | bottomNeverConnects && rightNeverConnects = Just CornerUL
          | bottomNeverConnects && leftNeverConnects = Just CornerUR
          | topNeverConnects && rightNeverConnects = Just CornerDL
          | topNeverConnects && leftNeverConnects = Just CornerDR
          | otherwise = Nothing
          where top = board !? (y-1) >>= (!? x)
                bottom = board !? (y+1) >>= (!? x)
                left = board !? y >>= (!? (x-1))
                right = board !? y >>= (!? (x+1))
                topConnects = (top == Just Vertical || top == Just CornerDR || top == Just CornerDL)
                bottomConnects = (bottom == Just Vertical || bottom == Just CornerUR || bottom == Just CornerUL)
                leftConnects = (left == Just Horizontal || left == Just CornerDR || left == Just CornerUR)
                rightConnects = (right == Just Horizontal || right == Just CornerDL || right == Just CornerUL)
                topNeverConnects = (top == Nothing || top == Just Obstruction || top == Just Horizontal || top == Just CornerUR || top == Just CornerUL)
                bottomNeverConnects = (bottom == Nothing || bottom == Just Obstruction || bottom == Just Horizontal || bottom == Just CornerDR || bottom == Just CornerDL)
                leftNeverConnects = (left == Nothing || left == Just Obstruction || left == Just Vertical || left == Just CornerUL || left == Just CornerDL)
                rightNeverConnects = (right == Nothing || right == Just Obstruction || right == Just Vertical || right == Just CornerUR || right == Just CornerDR)
        deriveTileType _ _ _ _ = Nothing

deriveAllTraces :: Board -> Board
deriveAllTraces board = snd . fromJust . find (\(a,b) -> a == b) $ zip (iterated) (drop 1 iterated)
  where iterated = iterate deriveTraces board

getPrintTime :: Board -> Int
getPrintTime = sum . map tileValue . concatMap (\(y, row) -> map (\(x, tile) -> (x,y,tile)) (assocs row)) . assocs
  where tileTypeValue Vertical = 2
        tileTypeValue Horizontal = 3
        tileTypeValue CornerDR = 5
        tileTypeValue CornerDL = 7
        tileTypeValue CornerUR = 11
        tileTypeValue CornerUL = 13
        tileTypeValue _ = 0
        tileValue (x, y, tile) = value * (1 + y + (x * 1000))
          where value = tileTypeValue tile

solve :: String -> Int
solve = getPrintTime . deriveAllTraces . parse

parse :: String -> Board
parse = rowToArray . map (rowToArray . map charToTile) . lines
  where rowToArray row = listArray (0, length row - 1) row

tileToChar :: Tile -> Char
tileToChar Obstruction = '#'
tileToChar Damaged = '.'
tileToChar Vertical = '|'
tileToChar Horizontal = '-'
tileToChar CornerDR = 'F'
tileToChar CornerDL = '7'
tileToChar CornerUR = 'L'
tileToChar CornerUL = 'J'

charToTile :: Char -> Tile
charToTile '#' = Obstruction
charToTile '.' = Damaged
charToTile '|' = Vertical
charToTile '-' = Horizontal
charToTile 'F' = CornerDR
charToTile '7' = CornerDL
charToTile 'L' = CornerUR
charToTile 'J' = CornerUL
charToTile _ = error "Invalid tile character"

showBoard :: Board -> String
showBoard = intercalate "\n" . map (map tileToChar . elems) . elems

main :: IO ()
main = do
  input <- readFile "inputs/day9.txt"
  print (solve input)
  -- print (parse input)
  -- putStrLn (showBoard $ parse input)
  -- putStrLn "\n"
  -- putStrLn (showBoard . deriveAllTraces $ parse input)

