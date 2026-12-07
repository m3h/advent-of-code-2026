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
-- read doesn't handle +1
sToI ('+':s) = read s
sToI s = read s

data Point = Point {row, col :: Int}
  deriving (Eq, Show, Ord)

parsePoint :: String -> Point
parsePoint s = Point r c
  where
    p = map sToI (split s ',')
    (r:c:[]) = p
    
addPoint :: Point -> Point -> Point
addPoint a b = Point (row a + row b) (col a + col b)

subPoint :: Point -> Point -> Point
subPoint a b = Point (row a - row b) (col a - col b)

swap :: (a, b) -> (b, a)
swap t = (snd t, fst t)

data InstructionType = At | Add | Between
  deriving (Eq, Show)
  
data Instruction = Instruction { instructionType :: InstructionType, p :: Point, l :: String, r :: String }
  deriving (Eq, Show)

parseInstruction :: [String] -> (String, Instruction)
parseInstruction (loc:"is":"at":p:[]) = (loc, Instruction At (parsePoint p) "" "")
parseInstruction (loc:"is":p:"from":l:[]) = (loc, Instruction Add (parsePoint p) l "" )
parseInstruction (loc:"is":"between":l:"and":r:[]) = (loc, Instruction Between (Point 0 0) l r)

parseInstructions :: String -> Map.Map String Instruction
parseInstructions s = Map.fromList ins
  where
    instructionsStr = filter (\l -> l /= "") (lines s)
    ins = map (\l -> parseInstruction (words l)) instructionsStr

between :: Point -> Point -> Point
between l r = addPoint l halfD
  where
    d = subPoint r l
    halfD = Point ((row d) `div` 2) ((col d) `div` 2)
    
getLoc' :: String -> Map.Map String Instruction -> (Point, Map.Map String Instruction)
getLoc' loc m
  | op == At = (p, m)
  
  | op == Add = let
    (lP, m2) = getLoc' l m
    np = addPoint lP p
    newInstruction = Instruction At np "" ""
    m3 = Map.insert loc newInstruction m2
    in getLoc' loc m3
  | op == Between = let
    (lP, m2) = getLoc' l m
    (rP, m3) = getLoc' r m
    np = between lP rP
    newInstruction = Instruction At np "" ""
    m4 = Map.insert loc newInstruction m3
    in getLoc' loc m4
  where
    (Instruction op p l r) = m Map.! loc
  

solve inputText = ans
  where
    instructions = parseInstructions inputText
    (shovelPoint, _) = getLoc' "SHOVEL" instructions
    ans = (show (row shovelPoint)) ++ "," ++ (show (col shovelPoint))
  
  
main = do
  inputText <- readFile "inputs/day7"
  putStrLn (solve inputText)
