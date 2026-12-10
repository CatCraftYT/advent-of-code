module Main where
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Bifunctor (second)
import Data.Maybe (fromJust, isNothing, isJust, mapMaybe)
import Data.Foldable (minimumBy)

data Tile = Path | Robot | Shelter deriving (Show, Eq)
type VertexId = Int
-- (Vertex -> Connected verts, Vertex -> Tile type)
type Region = (M.Map Int [VertexId], M.Map Int Tile)

unsafeLookup :: Ord k => k -> M.Map k a -> a
unsafeLookup k m = fromJust $ M.lookup k m

splitOn :: Eq a => a -> [a] -> [[a]]
splitOn _ [] = []
splitOn x xs = a : splitOn x b
  where (a, b) = second (drop 1) $ break (==x) xs

charToTile :: Char -> Tile
charToTile '@' = Robot
charToTile 'S' = Shelter
charToTile '.' = Path
charToTile _ = error "Invalid character for tile"

-- Get the length of the shortest path between the given vertices.
dijkstra :: Region -> Int -> Int -> Maybe Int
dijkstra (neighborMap,_) v1 v2 = dijkstra' (S.fromList . M.keys $ neighborMap) (M.singleton v1 0)
  where dijkstra' :: S.Set Int -> M.Map Int Int -> Maybe Int
        dijkstra' unvisited distanceMap
          | null unvisited = Nothing
          | isNothing $ M.lookup current distanceMap = Nothing
          | current == v2 = Just currentDistance
          | otherwise = dijkstra' newUnvisited newDistanceMap
          where compareDistance a b
                  | isNothing da && isJust db = GT
                  | isJust da && isNothing db = LT
                  | otherwise = compare da db
                  where da = M.lookup a distanceMap
                        db = M.lookup b distanceMap
                current = minimumBy compareDistance unvisited
                currentDistance = unsafeLookup current distanceMap
                newUnvisited = S.delete current unvisited
                unvisitedNeighbors = S.toList $ S.intersection (S.fromList $ unsafeLookup current neighborMap) unvisited
                newDistanceMap = foldr foldF distanceMap unvisitedNeighbors
                  where foldF vId newMap
                          | isNothing oldDistanceMaybe = M.insert vId newDistance newMap
                          | oldDistance > newDistance = M.insert vId newDistance newMap
                          | otherwise = newMap
                          where oldDistanceMaybe = M.lookup vId distanceMap
                                oldDistance = fromJust oldDistanceMaybe
                                newDistance = currentDistance + 1

solve :: String -> Int
solve = product . map minimumInstructions . parse
  where minimumInstructions region = sum . concatMap (\robot -> mapMaybe (dijkstra region robot) (getShelters region)) $ getRobots region
        getRobots (_,tileMap) = M.keys . M.filter (==Robot) $ tileMap
        getShelters (_,tileMap) = M.keys . M.filter (==Shelter) $ tileMap

parse :: String -> [Region]
parse = map parseRegion . splitOn "" . lines
  where parseRegion regionLines = foldr graphFold (M.empty, M.empty) $ vertices
          where graphFold (vCoord, vTile, vNeighbors) (edgeMap, vertTypeMap) = (M.insert vId neighborIds edgeMap, M.insert vId vTile vertTypeMap)
                  where vId = unsafeLookup vCoord coordToVertId
                        neighborIds = map ((flip unsafeLookup) coordToVertId) vNeighbors
                handleTile y verts (x, c)
                  | c `elem` "@S." = ((x,y), charToTile c, neighbors) : verts
                  | otherwise = verts
                  where neighbors = filter (\(nx, ny) -> (regionLines !! ny !! nx) `elem` "@S.") [(x,y-1), (x+1,y), (x,y+1), (x-1,y)]
                vertices = foldl (\acc (y,row) -> foldl (handleTile y) acc row) [] $ zip [0..] (map (zip [0..]) regionLines)
                coordToVertId = M.fromList $ zipWith (\n (coord,_,_) -> (coord,n)) [0..] vertices

main :: IO ()
main = do
  input <- readFile "inputs/day10.txt"
  print (solve input)

