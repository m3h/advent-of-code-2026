import qualified Data.Map as Map
import Data.List;
import Data.Maybe;
import qualified Data.Set as Set
import Data.Maybe;
import Data.Char;

sToI :: String -> Int
-- read doesn't handle +1
sToI ('+':s) = read s
sToI s = read s

data Parameters = Parameters {pSeed :: String, pStart:: Int, pLength:: Int}
  deriving (Show)

parseParameter :: [String] -> Parameters -> Parameters
parseParameter ["Seed:", s] p = Parameters s (pStart p) (pLength p)
parseParameter ["Password", "start:", i] p = Parameters (pSeed p) (sToI i) (pLength p)
parseParameter ["Password", "length:", i] p = Parameters (pSeed p) (pStart p) (sToI i)

parseParameters :: String -> Parameters
parseParameters inputText = foldr (\line p -> parseParameter (words line) p) (Parameters "" 0 0) (lines inputText)

extend :: String -> Int -> String
extend cur 0 = cur ++ (extend cur (1))
extend cur n = added  ++ (extend stepResult (n + 1))
  where
    added = reverse (take n (drop (n - 1) cur))
    stepResult = cur ++ added

solve :: String -> String
solve inputText = password
  where
    parameters = parseParameters inputText
    extended = extend (pSeed parameters) 0
    password = take (pLength parameters) (drop ((pStart parameters) - 1) extended)


main = do
  inputText <- readFile "inputs/day8"
  putStrLn (solve inputText)
