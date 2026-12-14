module Day02 (parse, part1, part2) where

import Control.Monad (liftM)
import Control.Monad.Trans.State.Lazy (State, evalState, get, modify)
import Data.List (sort)
import Data.Maybe (listToMaybe)

parse :: String -> Program
parse input = [toWaypoint w | w <- input, w `elem` "roygbv"]
  where
    toWaypoint 'r' = Red
    toWaypoint 'o' = Orange
    toWaypoint 'y' = Yellow
    toWaypoint 'g' = Green
    toWaypoint 'b' = Blue
    toWaypoint 'v' = Violet
    toWaypoint _ = Violet

part1, part2 :: Program -> Int
part1 program = evalState consumeProg (baseState program)
part2 = part1 . sort

data Waypoint = Red | Violet | Blue | Green | Yellow | Orange
    deriving (Eq, Show, Ord)

type Program = [Waypoint]

data RobotState = RobotState [Waypoint] Program

baseState :: Program -> RobotState
baseState = RobotState baseRoad

baseRoad :: [Waypoint]
baseRoad = cycle [Red, Orange, Yellow, Green, Blue, Violet]

advancePos :: RobotState -> RobotState
advancePos (RobotState p prog) = RobotState (drop 1 p) prog

advanceProg :: RobotState -> RobotState
advanceProg (RobotState p prog) = RobotState p (drop 1 prog)

type Robot = State RobotState

goto :: Waypoint -> Robot Int
goto w = do
    RobotState road _ <- modify advancePos >> get
    displacement <-
        let next = listToMaybe road
         in if next /= Just w then goto w else return 0
    return $ 1 + displacement

consumeInstruction :: Robot Int
consumeInstruction = do
    RobotState _ prog <- get
    displacement <- case prog of
        [] -> return 0
        p : _ -> goto p
    modify advanceProg
    return displacement

consumeProg :: Robot Int
consumeProg = do
    displacement <- consumeInstruction
    if displacement /= 0
        then liftM (+ displacement) consumeProg
        else return displacement
