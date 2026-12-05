import qualified Data.Map as Map
import Data.List;
import Data.Maybe;
import qualified Data.Set as Set
import Data.Maybe;
import Data.Char;


sToI :: String -> Int
sToI s = read s


data Operator = Append | Multiply | Divide | Replace | Octal | Backspace
  deriving (Ord, Eq, Show)

data Button = Button {op :: Operator, l :: Int, r :: Int}
  deriving (Ord, Eq, Show)

sButton :: Operator -> Char -> Char -> Button
sButton op l r = Button op (sToI [l]) (sToI [r])

parseButton :: String -> Button
parseButton "[bksp]" = Button  Backspace 0 0
parseButton "[oct]"  = Button  Octal    0 0
parseButton ('[':r:']':[]) = sButton Append   '0' r
parseButton ('[':'*':r:']':[]) = sButton Multiply '0' r
parseButton ('[':'/':r:']':[]) = sButton Divide '0' r
parseButton ('[':l:'-':'>':r:']':[]) = sButton Replace l r

toOctal :: Int -> Int
toOctal 0 = 0
toOctal dec = (toOctal (dec `div` 8) * 10) + dec `mod` 8

replace :: Int -> Int -> Int -> Int
replace n l r = (newRem * 10) + newUnit
  where
    unit = n `mod` 10
    rem = n `div` 10
    newUnit = if (unit == l) then r else unit
    -- important to still apply replace for unit == 0
    newRem = if (rem == 0) then 0 else (replace rem l r)

press' :: Int -> Button -> Int
press' n (Button Backspace l r) = n `div` 10
press' n (Button Octal     l r) = toOctal n
press' n (Button Append    l r) = n * 10 + r
press' n (Button Multiply  l r) = n * r
press' n (Button Divide    l r) = n `div` r
press' n (Button Replace   l r) = replace n l r

press :: Int -> Button -> Int
press n button
  | r >= 10000 = n
  | otherwise  = r
  where
    r = press' n button

pushButtons :: Int -> [Button]  -> Set.Set Int -> Set.Set Int
pushButtons acc buttons seen = next
  where
    resultsNow = Set.fromList (map (\b -> press acc b) buttons)
    newSeen = Set.insert acc seen
    newResults = Set.difference resultsNow newSeen
    next = Set.foldr (\r s -> pushButtons r buttons s) newSeen newResults

-- 0: (no buttons pushed)
-- can be ignored because it doesn't affect the sum
solve inputText = sum results
  where
    buttons = map parseButton (words inputText)
    results = pushButtons 0 buttons Set.empty

main = do
  inputText <- readFile "inputs/day5"
  putStrLn (show (solve inputText))
