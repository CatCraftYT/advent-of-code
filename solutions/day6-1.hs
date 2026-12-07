module Main where
import qualified Data.Set as S
import qualified Data.IntMap.Strict as M
import Data.Bifunctor (second, bimap)
import Data.Maybe (fromJust, isJust, fromMaybe, mapMaybe)
import Data.List (find, minimumBy, transpose, intercalate)

type Graph = M.IntMap (S.Set Int)
-- X -> Y -> vertex
type Grid = M.IntMap (M.IntMap Int)
-- X, Y
type Point = (Int, Int)
data Direction = UpD | DownD | LeftD | RightD deriving (Eq, Show)

clockwiseRotation :: Direction -> Direction
clockwiseRotation UpD = RightD
clockwiseRotation RightD = DownD
clockwiseRotation DownD = LeftD
clockwiseRotation LeftD = UpD

makeBidirectional :: Graph -> Graph
makeBidirectional input = foldr addReverse input (M.keys input)
  where addReverse k g = foldr (\k1 newGraph -> M.insertWith (S.union) k1 (S.singleton k) newGraph) g . fromJust . M.lookup k $ input

lookupPosition :: Grid -> Int -> Int -> Maybe Int
lookupPosition grid x y = M.lookup x grid >>= M.lookup y

-- Fill the grid by spiralling into the center, clockwise.
fillGrid :: Graph -> Grid
fillGrid graph = fillGrid' M.empty (0,0) LeftD initialCornerId S.empty
  where initialCornerId = fst . fromJust . find ((==2) . length . snd) . M.assocs $ graph
        fillGrid' grid (x,y) direction vertex placedVertices
          -- We ran out of vertices. Insert this one and we're done!
          | null nextCandidates = newGrid
          | otherwise = fillGrid' newGrid nextPosition nextDirection next (S.insert vertex placedVertices)
          where graphLookup = fromJust . (flip M.lookup) graph
                getNextPosition x1 y1 d
                  | d == UpD = (x1, y1+1)
                  | d == RightD = (x1+1, y1)
                  | d == DownD = (x1, y1-1)
                  | d == LeftD = (x1-1, y1)
                  | otherwise = undefined
                graphNeighbors = graphLookup vertex
                (ax,ay) = getNextPosition x y direction
                ahead = lookupPosition grid ax ay
                nextDirection
                  | isJust ahead || length graphNeighbors == 2 = clockwiseRotation direction
                  | otherwise = direction
                nextPosition@(nx,ny) = getNextPosition x y nextDirection
                nextCandidates = (flip (S.difference) placedVertices)
                  . (\set -> foldr S.intersection set $ mapMaybe ((graphLookup <$>) . uncurry (lookupPosition grid)) [(nx,ny+1),(nx+1,ny),(nx,ny-1),(nx-1,ny)])
                  $ graphNeighbors
                next = minimumBy (\a b -> compare (length $ graphLookup a) (length $ graphLookup b)) nextCandidates
                col = fromMaybe M.empty $ M.lookup x grid
                newGrid = M.insert x (M.insert y vertex col) grid

getGridCenter :: Grid -> Maybe Int
getGridCenter g = lookupPosition g mid mid
  where mid = (`div` 2) . maximum . M.keys $ g

solve :: String -> Int
solve = fromMaybe (error "Grid has no center (?)") . getGridCenter . fillGrid . makeBidirectional . parse

parse :: String -> Graph
parse = M.fromList . map parseLine . lines
  where parseLine = bimap read (parseConnections . drop 1) . break (=='-')
          where parseConnections "" = S.empty
                parseConnections s = S.insert (read n) (parseConnections ns)
                  where (n, ns) = second (drop 1) . break (==',') $ s

drawGrid :: Grid -> String
drawGrid = intercalate ("\n") . map (intercalate "\t") . transpose . map ((map show) . reverse . M.elems) . M.elems

main :: IO ()
main = do
  input <- readFile "inputs/day6.txt"
  print (solve input)
  -- putStrLn (drawGrid . fillGrid . makeBidirectional . parse $ input)
