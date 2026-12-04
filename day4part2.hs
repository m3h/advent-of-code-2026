import qualified Data.Map as Map
import Data.List;
import Data.Maybe;
import qualified Data.Set as Set
import Data.Maybe;
import Data.Char;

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

instructionLengthIsValidForOffset :: Int -> Int -> [Waypoint] -> Bool
instructionLengthIsValidForOffset l o barcode = (length uniqueColours) <= 1
  where
    colours = map (\i -> barcode !! i)  [o,(o+l)..((length barcode)-1)]
    coloursNoAny = filter (\c -> c /= A) colours
    uniqueColours = Set.fromList coloursNoAny


instructionLengthIsValid :: Int -> [Waypoint] -> Bool
instructionLengthIsValid l barcode = all (\o -> instructionLengthIsValidForOffset l o barcode) offsets
  where
    offsets = [0..(l-1)]

findMinInstructionLength :: [Waypoint] -> Int
findMinInstructionLength barcode = head (filter (\l -> instructionLengthIsValid l barcode) [1..])


solve barcodes = sum minInstructionLengths
  where
    removeNewlines = filter (\c -> not (isSpace c)) barcodes
    barcodeList = filter (\a -> not (null a)) (map toWaypoints (lines removeNewlines))
    minInstructionLengths = map findMinInstructionLength barcodeList

main = do
  inputText <- readFile "inputs/day4"
  putStrLn (show (solve inputText))
