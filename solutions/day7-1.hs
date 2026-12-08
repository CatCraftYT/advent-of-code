module Main where
import qualified Data.Map.Lazy as M
import Data.Bifunctor (second, bimap)
import Data.List (isPrefixOf)
import Data.Maybe (fromJust)

type Coordinates = (Int, Int)
type Locations = M.Map String Coordinates

lookupUnsafe :: Ord k => k -> M.Map k a -> a
lookupUnsafe k m = fromJust . M.lookup k $ m

-- Take advantage of Haskell's laziness to defer evaluation of SHOVEL's location
-- until it's actually accessed. Only locations which contribute to its location
-- are ever calculated (since the others are never accessed and so never
-- evaulated). Pretty cool!
solve :: String -> String
solve = tupleToString . lookupUnsafe "SHOVEL" . parse
  where tupleToString (x,y) = (show x) ++ "," ++ (show y)

parse :: String -> Locations
parse input = result
  where result = foldr parseLine M.empty $ lines input
        parseLine l m
          | isExplicit = M.insert from explicitPosition m
          | isBetween = M.insert from betweenPosition m
          | otherwise = M.insert from relativePosition m
          where (from,rest) = second (drop 1) . break (==' ') $ l
                isExplicit = "is at" `isPrefixOf` rest
                isBetween = "is between" `isPrefixOf` rest
                betweenPosition = ((x1 + x2) `div` 2, (y1 + y2) `div` 2)
                  where (p1, p2) = second (drop (length " and ")) . break (==' ') . drop (length "is between ") $ rest
                        -- Lookup the position in the *final* result map. Since
                        -- we're using a lazy map, this is deferred until
                        -- access, when the entire map is constructed.
                        (x1, y1) = lookupUnsafe p1 result
                        (x2, y2) = lookupUnsafe p2 result
                relativePosition = (x,y)
                  where (ox, oy) = second (drop 1 . takeWhile (/=' ')) . break (==',') . drop (length "is ") $ rest
                        to = drop (length "from ") . dropWhile (/='f') $ rest
                        (oxi, oyi) = bimap (read . drop 1) (read . drop 1) (ox, oy)
                        (tx, ty) = lookupUnsafe to result
                        x
                          | "+" `isPrefixOf` ox = tx + oxi
                          | otherwise = tx - oxi
                        y
                          | "+" `isPrefixOf` oy = ty + oyi
                          | otherwise = ty - oyi
                explicitPosition = bimap (read) (read . drop 1) . break (==',') . drop (length "is at ") $ rest

main :: IO ()
main = do
  input <- readFile "inputs/day7.txt"
  putStrLn (solve input)
  -- print (parse input)

