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

distance :: Point -> Point -> Float
distance (x1,y1) (x2,y2) = sqrt $ fromIntegral ((x1-x2)^(2::Int) + (y1-y2)^(2::Int))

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

getVertexToPointMap :: Grid -> M.IntMap Point
getVertexToPointMap = foldr (convertCol . second M.assocs) M.empty . M.assocs
  where convertCol (x,row) m = foldr (\(y,v) -> M.insert v (x,y)) m row

-- Assuming that the trianglar shape formed by the given points is congruent
-- with the trianglar shape formed by the (1,2,3) points in our grid. Then we
-- can calculate the distances between our known '2026' point in the grid and
-- the (1,2,3) points in the grid, then trilaterate the unknown '2026' point
-- from the given (1,2,3) points through brute force (check every point until we
-- find a distance match).
solve :: String -> String
solve input = (show $ fst pUnknown) ++ "," ++ (show $ snd pUnknown)
  where grid = fillGrid . makeBidirectional . parse $ input
        points = getVertexToPointMap grid
        p1 = fromJust $ M.lookup 1 points
        p2 = fromJust $ M.lookup 2 points
        p3 = fromJust $ M.lookup 3 points
        pKnown = fromJust $ M.lookup 2026 points
        d1 = distance p1 pKnown
        d2 = distance p2 pKnown
        d3 = distance p3 pKnown
        pUnknown = fromJust . find (\p -> (distance p (47,30)) == d1 && (distance p (29,59)) == d2 && (distance p (56,35)) == d3) $ concat [[(x, y) | x <- [0..100]] | y <- [0..100]]

parse :: String -> Graph
parse = M.fromList . map parseLine . lines
  where parseLine = bimap read (parseConnections . drop 1) . break (=='-')
          where parseConnections "" = S.empty
                parseConnections s = S.insert (read n) (parseConnections ns)
                  where (n, ns) = second (drop 1) . break (==',') $ s

main :: IO ()
main = do
  input <- readFile "inputs/day6.txt"
  putStrLn (solve input)
