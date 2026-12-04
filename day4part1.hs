import qualified Data.Map as Map
import Data.List;
import Data.Maybe;
import qualified Data.Set as Set
import Data.Maybe;

data Waypoint = R | O | Y | G | B | V | A
  deriving (Show, Eq, Ord)

waypointMatch :: Waypoint -> Waypoint -> Bool
waypointMatch _ A = True
waypointMatch A _ = True
waypointMatch a b = a == b

toWaypoint :: Char -> Waypoint
toWaypoint c
  | c == 'r' = R
  | c == 'o' = O
  | c == 'y' = Y
  | c == 'g' = G
  | c == 'b' = B
  | c == 'v' = V
  | c == '?' = A


toWaypoints :: String -> [Waypoint]
toWaypoints s = map toWaypoint s

data Validity = DEFINITELY | COULDBE | INVALID
  deriving (Show, Eq, Ord)

instructionIsValid :: [Waypoint] -> [Waypoint] -> Validity
instructionIsValid [] barcode = COULDBE
instructionIsValid instruction barcode
  | definitely = DEFINITELY
  | couldbe    = COULDBE
  | otherwise  = INVALID
  where
    definitely = all (\(i, b) -> waypointMatch i b) (zip (cycle instruction) barcode)
    couldbe = all (\(i, b) -> waypointMatch i b) (zip instruction barcode)

findInstruction :: [Waypoint] -> [Waypoint] -> Maybe [Waypoint]
findInstruction prefix barcode
  | null barcode = Just []
  | validity == INVALID = Nothing
  | validity == DEFINITELY = Just prefix
  | validity == COULDBE = listToMaybe childResults
  where
    validity = instructionIsValid prefix barcode
    newPrefixes = map (\w -> prefix ++ [w]) [R, O, Y, G, B, V]
    maybeInstructions = map (\np -> findInstruction np barcode) newPrefixes
    childResults = sortBy (\a b -> compare (length a) (length b)) (catMaybes maybeInstructions)


solve barcodes = sum instructionsLength
  where
    barcodeList = map toWaypoints (lines barcodes)
    instructions = map (\barcode -> (fromJust (findInstruction [] barcode))) barcodeList
    instructionsLength = map length instructions

main = do
  inputText <- readFile "inputs/day4"
  putStrLn (show (solve inputText))
