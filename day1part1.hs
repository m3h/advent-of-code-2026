import qualified Data.Map as Map
import Data.List;

sToI :: String -> Int
sToI s = read s

parseIntLines :: String -> [Int]
parseIntLines s = map sToI (lines s)

countNumber :: Int -> Map.Map Int Int -> Map.Map Int Int
countNumber k m = Map.insertWith (+) k 1 m


solve s = mostCommon3KeysMultiplied
  where
    counts = foldr countNumber Map.empty (parseIntLines s)
    mostCommon3Counts = take 3 (reverse (sort (Map.elems counts)))
    mostCommon3KeysMultiplied = Map.foldrWithKey (\k a b -> if a `elem` mostCommon3Counts then (k * b) else b) 1 counts


main = do
  inputText <- readFile "inputs/day1"
  putStrLn (show (solve inputText))
