-- AdventOfCode 2026 Day 2, Puzzle 2
-- Fulminating Farmland
-- https://adventofcode.com/2026/day/2
-- Rearrange the routing information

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


countValues :: [Char] -> [(Char, Int)] -> [(Char, Int)]
countValues [] values = values
countValues (k:ks) [] = countValues ks [(k, 1)]
countValues (k:ks) values = countValues ks (addValue k values)

addValue :: Char -> [(Char, Int)] -> [(Char, Int)]
addValue k [] = [(k, 1)]
addValue k ((key, value):values)
  | k == key  = ((key, (value + 1)):values)
  | otherwise = ((key, value):(addValue k values))

sortValues :: [(Char, Int)] -> [(Char, Int)] -> [(Char, Int)]
sortValues [] sorted          = sorted
sortValues ((k, v):vs) sorted = sortValues vs (sortInsert (k, v) sorted)

sortInsert :: (Char, Int) -> [(Char, Int)] -> [(Char, Int)]
sortInsert (k, v) [] = [(k, v)]
sortInsert (k, v) ((key, val):vals)
  | v > val   = ((k, v):((key, val):vals))
  | otherwise = ((key, val):(sortInsert (k, v) vals))


newRouteLength :: [(Char, Int)] -> Int -> Int
newRouteLength [] adj = adj
newRouteLength ((key, val):vals) adj = (6*val) + (-1)  + (newRouteLength vals adj)

getAdjustment :: [(Char, Int)] -> Int
getAdjustment (('r', r):(('v', v):(('b', b):(('g', g):(('y', y):(('o', o):[]))))))
  | o /= 0 = 1
  | o == 0 && y /= 0 = 2
  | o == 0 && y == 0 && g /= 0 = 3
  | o == 0 && y == 0 && g == 0 && b /= 0 = 4
  | o == 0 && y == 0 && g == 0 && b == 0 && v /= 0 = 5
  | o == 0 && y == 0 && g == 0 && b == 0 && v == 0 = 6

main :: IO()
main = do
  [fileInput] <- getArgs
  fileContents <- readFile fileInput
  let answer = (countValues (head (lines fileContents)) [('r', 0), ('v', 0), ('b', 0), ('g', 0), ('y', 0), ('o', 0)])
         in putStrLn (show (newRouteLength answer (getAdjustment answer)))
