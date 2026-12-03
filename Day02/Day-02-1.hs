-- AdventOfCode 2026 Day 2, Puzzle 1
-- Fulminating Farmland
-- https://adventofcode.com/2026/day/2
-- How far does the robot walk?

-- Alex Lambert (penwing)
-- aoc@penwing.me.uk

-- import File
import Data.String
import System.Environment
--import AoCLib.AoCLib as AoC

routeLength :: Char -> [Char] -> Int
routeLength _ [] = 0
routeLength start (move:moves) = (step start move) + (routeLength move moves)

step :: Char -> Char -> Int
step start move
  | start == move               = 6
  | start == 'r' && move == 'o' = 1
  | start == 'r' && move == 'y' = 2
  | start == 'r' && move == 'g' = 3
  | start == 'r' && move == 'b' = 4
  | start == 'r' && move == 'v' = 5
  | start == 'o' && move == 'r' = 5
  | start == 'o' && move == 'y' = 1
  | start == 'o' && move == 'g' = 2
  | start == 'o' && move == 'b' = 3
  | start == 'o' && move == 'v' = 4
  | start == 'y' && move == 'r' = 4
  | start == 'y' && move == 'o' = 5
  | start == 'y' && move == 'g' = 1
  | start == 'y' && move == 'b' = 2
  | start == 'y' && move == 'v' = 3
  | start == 'g' && move == 'r' = 3
  | start == 'g' && move == 'o' = 4
  | start == 'g' && move == 'y' = 5
  | start == 'g' && move == 'b' = 1
  | start == 'g' && move == 'v' = 2
  | start == 'b' && move == 'r' = 2
  | start == 'b' && move == 'o' = 3
  | start == 'b' && move == 'y' = 4
  | start == 'b' && move == 'g' = 5
  | start == 'b' && move == 'v' = 1
  | start == 'v' && move == 'r' = 1
  | start == 'v' && move == 'o' = 2
  | start == 'v' && move == 'y' = 3
  | start == 'v' && move == 'g' = 4
  | start == 'v' && move == 'b' = 5


main :: IO()
main = do
  [fileInput] <- getArgs
  fileContents <- readFile fileInput
  let answer = map (routeLength 'r') (lines fileContents)
         in putStrLn (show answer)
