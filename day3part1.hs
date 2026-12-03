import qualified Data.Map as Map
import Data.List;
import qualified Data.Set as Set
import Data.Maybe;

data Tree = Tree {treer, treec :: Int}
  deriving (Ord, Eq, Show)

findTrees :: String -> Set.Set Tree
findTrees s = Set.fromList trees
  where
    grid = concatMap (\(r, row) -> (map (\(c, t) -> (r, c, t)) (zip [0..] row))) (zip [0..] (lines s))
    treeCoords = filter (\(r, c, t) -> t == '#') grid
    trees = map (\(r, c, t) -> Tree r c) treeCoords

gridSize :: String -> (Int, Int)
gridSize s = ((length rows), (length (head rows)))
  where
    rows = lines s




countSquaresAt :: Tree -> Tree -> Set.Set Tree -> Int -> Int -> Int
countSquaresAt topLeft bottomRight trees rows cols
  -- correction for counting a single tree as a square
  | (treer bottomRight >= rows) || (treec bottomRight >= cols) = -1
  | otherwise = (if isSquare then 1 else 0) + countSquaresAt topLeft nextBottomRight trees rows cols
  where
    topRight = Tree (treer topLeft) (treec bottomRight)
    bottomLeft = Tree (treer bottomRight) (treec topLeft)
    isSquare = all (\t -> Set.member t trees) [bottomRight, topRight, bottomLeft]
    nextBottomRight = Tree ((treer bottomRight) + 1) ((treec bottomRight) + 1)
   
countSquares :: Set.Set Tree -> Int -> Int -> Int
countSquares trees rows cols = foldr (\t acc -> acc + countSquaresAt t t trees rows cols) 0 trees

solve :: String -> Int
solve s = countSquares trees rows cols
  where
    trees = findTrees s
    (rows, cols) = gridSize s
    
main = do
  inputText <- readFile "inputs/day3"
  putStrLn (show (solve inputText))
