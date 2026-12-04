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


countSquare :: Tree -> Tree -> Set.Set Tree -> Int
countSquare topLeft topRight trees
  | all (\t -> Set.member t trees) [topLeft, topRight, bottomRight, bottomLeft] = 1
  | otherwise = 0
  where
    right = (treec topRight) - (treec topLeft)
    down = (treer topRight) - (treer topLeft)
    bottomRight = Tree ((treer topRight) + right) ((treec topRight) - down)
    bottomLeft = Tree ((treer bottomRight) - down) ((treec bottomRight) - right)

countSquaresAt :: Tree -> Set.Set Tree -> Int
countSquaresAt topLeft trees = (sum (map (\topRight -> countSquare topLeft topRight trees) (Set.toList trees))) - 1

solve :: String -> Int
solve s = a4 `div` 4
  where
    trees = findTrees s
    a4 = sum (map (\t -> countSquaresAt t trees) (Set.toList trees))

main = do
  inputText <- readFile "inputs/day3"
  putStrLn (show (solve inputText))
