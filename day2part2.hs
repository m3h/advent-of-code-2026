import qualified Data.Map as Map
import Data.List;
import qualified Data.Set as Set
import Data.Maybe;
import Data.Char;

data Waypoint = R | O | Y | G | B | V
  deriving (Show, Eq, Ord)

toWaypoint :: Char -> Waypoint
toWaypoint c
  | c == 'r' = R
  | c == 'o' = O
  | c == 'y' = Y
  | c == 'g' = G
  | c == 'b' = B
  | c == 'v' = V

toWaypoints :: String -> [Waypoint]
toWaypoints s = map toWaypoint s

safeIdxOp idx m waypoints
  | newIdx < 0 = (length waypoints) - 1
  | newIdx >= (length waypoints) = 0
  | otherwise = newIdx
  where
    newIdx = idx + m

countStepsNextWaypointWithDirection direction waypoints currentWaypointIdx desiredWaypoint moved
  | moved && currentWaypoint == desiredWaypoint = (0, currentWaypointIdx)
  | otherwise = let (nextSteps, desiredWaypointIdx) = countStepsNextWaypointWithDirection direction waypoints nextWaypointIdx desiredWaypoint True
                in (nextSteps + 1, desiredWaypointIdx)
  where
    currentWaypoint = waypoints !! currentWaypointIdx
    nextWaypointIdx = safeIdxOp currentWaypointIdx direction waypoints
    
countStepsNextWaypoint waypoints currentWaypointIdx desiredWaypoint
  -- | stepsLeft < stepsRight = (stepsLeft, idxLeft)
  | otherwise              = (stepsRight, idxRight)
  where
    -- (stepsLeft, idxLeft)   = countStepsNextWaypointWithDirection (-1) waypoints currentWaypointIdx desiredWaypoint False
    (stepsRight, idxRight) = countStepsNextWaypointWithDirection (1)  waypoints currentWaypointIdx desiredWaypoint False


countSteps _ _ [] = 0
countSteps waypoints currentWaypointIdx (desiredWaypoint:program) = nextSteps + followingSteps
  where
    (nextSteps, nextIdx) = countStepsNextWaypoint waypoints currentWaypointIdx desiredWaypoint
    followingSteps = countSteps waypoints nextIdx program


mostSteps :: [Waypoint] -> Int -> [Waypoint] -> Int
mostSteps _ _ [] = 0
mostSteps waypoints currentWaypointIdx program = maxCost + (mostSteps waypoints maxNextIdx newProgram)
  where
    options = Set.toList (Set.fromList program)
    optionCosts = map (\o -> countStepsNextWaypoint waypoints currentWaypointIdx o) options
    maxCost = maximum (map fst optionCosts)
    maxNextIdx = snd (head (filter (\o -> (fst o)==maxCost) optionCosts))
    maxNextWaypoint = waypoints !! maxNextIdx
    newProgram = delete maxNextWaypoint program

solve waypointString programString = mostSteps waypoints 0 program
  where
    waypoints = toWaypoints waypointString
    program = toWaypoints programString
    
trim :: String -> String
trim = f . f
   where f = reverse . dropWhile isSpace

main = do
  inputText <- readFile "inputs/day2"
  -- let inputText = "vvvvvv"
  let map = "roygbv"
  putStrLn (show (solve map (trim inputText)))
