module AdventOfCode.Y2026.Day1 where

import Data.List
import Data.String
import AdventOfCode.Common.List
import AdventOfCode.Common.File (getInput)

sample :: [Int]
sample = [57,57,55,57,76,78,57,45,43,78,43,76,43,78,57,45,57,76,43,43,76]

input :: [Int]
input = map read $ getInput "AdventOfCode/Y2026/day1.txt"

part1 :: [Int] -> Int
part1 = product . map fst . take 3 . sortOn (negate . snd) . freq

part2 :: [Int] -> Int
part2 = product . map fst . take 3 . sortOn (snd) . freq