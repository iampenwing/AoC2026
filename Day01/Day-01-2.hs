-- AdventOfCode 2026 Day 1, Puzzle 1
-- Dusty Shed
-- https://adventofcode.com/2026/day/1
-- Finding Spare Parts

-- Alex Lambert (penwing)
-- aoc@penwing.me.uk

-- import File
import Data.String
import System.Environment
--import AoCLib.AoCLib as AoC
--import Dict

countValues :: [String] -> [(String, Int)] -> [(String, Int)]
countValues [] values = values
countValues (k:ks) [] = countValues ks [(k, 1)]
countValues (k:ks) values = countValues ks (addValue k values)

addValue :: String -> [(String, Int)] -> [(String, Int)]
addValue k [] = [(k, 1)]
addValue k ((key, value):values)
  | k == key  = ((key, (value + 1)):values)
  | otherwise = ((key, value):(addValue k values))

sortValues :: [(String, Int)] -> [(String, Int)] -> [(String, Int)]
sortValues [] sorted          = sorted
sortValues ((k, v):vs) sorted = sortValues vs (sortInsert (k, v) sorted)

sortInsert :: (String, Int) -> [(String, Int)] -> [(String, Int)]
sortInsert (k, v) [] = [(k, v)]
sortInsert (k, v) ((key, val):vals)
  | v > val   = ((k, v):((key, val):vals))
  | otherwise = ((key, val):(sortInsert (k, v) vals))

mulTop :: [(String, Int)] -> Int -> Int
mulTop _ 0           = 1
mulTop ((k, v):vs) n = ((read k)::Int) * mulTop vs (n - 1)

main :: IO()
main = do
  [fileInput] <- getArgs
  fileContents <- readFile fileInput
  let answer = mulTop (reverse (sortValues (countValues (lines fileContents) []) [])) 3
         in putStrLn (show answer)
