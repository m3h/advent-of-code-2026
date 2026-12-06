import qualified Data.Map as Map
import Data.List;
import Data.Maybe;
import qualified Data.Set as Set
import Data.Maybe;
import Data.Char;

split :: String -> Char -> [String]
split "" _ = []
split s c = before : (split after c)
  where
    (before, cAndAfter) = break (==c) s
    after = drop 1 cAndAfter

sToI :: String -> Int
sToI s = read s

parseLink :: String -> [(Int, Int)]
parseLink s = map (\e -> (lblInt, e)) edgesInt
  where
    (lbl:edgeString:[]) = split s '-'
    edges = split edgeString ','
    lblInt = sToI lbl
    edgesInt = map sToI edges

parseLinks :: String -> [(Int, Int)]
parseLinks s = lToR ++ rToL
  where
    lToR = foldr (\w acc -> acc ++ (parseLink w)) [] (words s)
    rToL = map (\(l, r) -> (r, l)) lToR

data Point = Point {row, col :: Int}
  deriving (Eq, Show, Ord)

addPoint :: Point -> Point -> Point
addPoint a b = Point (row a + row b) (col a + col b)

subPoint :: Point -> Point -> Point
subPoint a b = Point (row a - row b) (col a - col b)

neighbours :: Point -> Set.Set Point
neighbours p = Set.fromList (map (addPoint p) moves)
  where
    moves = [Point 0 1, Point 0 (-1), Point 1 0, Point (-1) 0]

swap :: (a, b) -> (b, a)
swap t = (snd t, fst t)

buildUndirectedGraph :: Ord a => [(a, a)] -> Map.Map a (Set.Set a)
buildUndirectedGraph links = foldr
    (\(k, v) m -> Map.insertWith Set.union k (Set.singleton v) m)
    Map.empty
    allLinks
  where
    backLinks = map swap links
    allLinks = links ++ backLinks

buildGrid' :: Ord a => Map.Map a (Set.Set a) -> [a] -> Map.Map a Point -> Map.Map a Point

buildGrid' g [] nToP = nToP
buildGrid' g frontier nToP = buildGrid' g nextFrontier nextNToP
  where
    nextNToP = fromJust (addRow g frontier nToP)
    referenced = Set.toList (Set.unions (map (\n -> g Map.! n) frontier))
    nextFrontier = filter (\k -> Map.notMember k nextNToP) referenced

buildGrid :: Ord a => Map.Map a (Set.Set a) -> Map.Map a Point
buildGrid g = buildGrid' g frontier Map.empty
  where
    corners = Map.filter (\a -> (length a) == 2) g
    -- start from a random corner
    frontier = take 1 (Map.keys corners)

addRow :: Ord a => Map.Map a (Set.Set a) -> [a] -> Map.Map a Point -> Maybe (Map.Map a Point)

addRow _ [] nToP = Just nToP

addRow g (f:frontier) nToP | Map.null nToP
  = addRow g frontier (Map.singleton f (Point 0 0))

addRow g (f:frontier) nToP = listToMaybe (catMaybes ppAdded)
  where
    fNeighbours = g Map.! f
    fNeighboursSeen = Set.map (\n -> nToP Map.! n) (Set.filter (\n -> Map.member n nToP) fNeighbours)
    pConstrained = Set.map neighbours fNeighboursSeen
    possiblePositions = intersections (Set.toList pConstrained)

    -- filter out negative indices to keep it easy to index
    -- filter out positions already filled
    ppFilt = Set.filter (\pp -> ((row pp) >= 0) && ((col pp) >= 0) && (notElem pp (Map.elems nToP))) possiblePositions

    ppAdded = map (\pp -> addRow g frontier (Map.insert f pp nToP)) (Set.toList ppFilt)

intersections :: Ord a => [Set.Set a] -> Set.Set a
intersections (s:[]) = s
intersections (s:ss) = Set.intersection s (intersections ss)

findSize :: Map.Map a Point -> (Int, Int)
findSize nToP = (maxRow, maxCol)
  where
    points = Map.elems nToP
    rows = map row points
    cols = map col points
    maxRow = maximum rows
    maxCol = maximum cols
    minRow = minimum rows
    minCol = minimum cols

    middleRow = ((maxRow - minRow) `div` 2) + minRow
    middleCol = ((maxCol - minCol) `div` 2) + minCol

rotate :: Map.Map Int Point -> Int -> Int -> Map.Map Int Point
rotate nToP maxRow maxCol = Map.fromList (map (\(n, p) -> (n, Point (col p) (maxRow - row p))) (Map.toList nToP))

flipVertical :: Map.Map Int Point -> Int -> Int -> Map.Map Int Point
flipVertical nToP maxRow maxCol = Map.fromList (map (\(n, p) -> (n, Point (row p) (maxCol - col p))) (Map.toList nToP))


flipHorizontal :: Map.Map Int Point -> Int -> Int -> Map.Map Int Point
flipHorizontal nToP maxRow maxCol = Map.fromList (map (\(n, p) -> (n, Point (maxRow - row p) (col p))) (Map.toList nToP))


checkGrid :: Map.Map Int Point -> Maybe Point
checkGrid nToP
  | pointsMatch = Just ans
  | otherwise = Nothing
  
  where
    oneOriginal = nToP Map.! 1

    e1 = Point 47 30
    e2 = Point 29 59
    e3 = Point 56 35
    n = 2026
    pN = nToP Map.! n
    ans = subPoint pN correction

    correction = subPoint oneOriginal e1

    one = addPoint correction e1
    two = addPoint correction e2
    three = addPoint correction e3

    pointsMatch = foldr (\(n, p) b -> ((nToP Map.! n) == p) && b) True [(1, one), (2, two), (3, three)]

part2 :: Map.Map Int Point -> Maybe Point
part2 nToP = listToMaybe (catMaybes checks)
  where
    (maxRow, maxCol) = findSize nToP
    r = take 4 (iterate (\v -> rotate v maxRow maxCol) nToP)
    fv = foldr (\n acc -> acc ++ (take 2 (iterate (\v -> flipVertical v maxRow maxCol) n))) [] r
    fh = foldr (\n acc -> acc ++ (take 2 (iterate (\v -> flipHorizontal v maxRow maxCol) n))) [] r

    checks = map checkGrid fh

solve inputText = (show (row pAns)) ++ "," ++ (show (col pAns))
  where
    links = parseLinks inputText
    g = buildUndirectedGraph links
    nToP = buildGrid g
    pAns = fromJust (part2 nToP)



main = do
  inputText <- readFile "inputs/day6"
  putStrLn (solve inputText)
