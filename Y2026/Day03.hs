module AdventOfCode.Y2026.Day3 where

import AdventOfCode.Common.File
import AdventOfCode.Common.Grid
import AdventOfCode.Common.Vector2

sample11 = Grid ["#...#", ".....", ".....", ".....", "#...#"]
sample12 = Grid [".#..#", ".....", ".....", ".#..#", "....."]
sample13 = Grid [".....", ".....", ".##..", ".##..", "....."]
sample14 = Grid ["#.###", ".##.#", "##.##", ".#.#.", ".##.#"]
sample21 = Grid ["#..#", ".##.", ".##.", "#..#"]
sample22 = Grid ["#...#", ".....", "..#.#", ".....", "#.#.#"]
sample23 = Grid ["#...#..", ".......", "..#...#", ".......", "#...#..", ".......", "..#...#"]
sample24 = Grid [".##..", ".##.#", ".....", "#.##.", "..##."]
sample5 = Grid ["#.#.#", ".....", "#.#.#", ".....", "#.#.#"]
sample30 = Grid ["#####", "#####", "#####", "#####", "#####"]
input = Grid $ getInput "AdventOfCode/Y2026/day3.txt"
sample15 = Grid ["#...#",".....",".....",".....","#...#"]
sample16 = Grid [".#...","....#",".....","#....","...#."]
sample17 = Grid ["..#..",".....","#...#",".....","..#.."]
sample18 = Grid ["....#..",".......","#......",".......","......#",".......","..#...."]
sample61 = Grid ["#..#..#",".......",".......","#..#..#",".......",".......","#..#..#"]
sample62 = Grid ["..#....","....#..",".#....#","...#...","#....#.","..#....","....#.."]
sample52 = Grid ["#.###",".##.#","##.##",".#.#.",".##.#"]
sample196 = Grid ["#######","#######","#######","#######","#######","#######","#######"]

part1 :: Grid Char -> Int
part1 grid = let
  n = width grid
  in sum [1 | top <- [0..n-2], left <- [0..n-2], size <- [1..n-1], isSquare grid (top, left, size)]

isSquare :: Grid Char -> (Int, Int, Int) -> Bool
isSquare grid (top, left, size) = all (== Just '#') $ map (grid #?) [(top, left), (top + size, left), (top, left + size), (top + size, left + size)]

part2 :: Grid Char -> Int
part2 grid = let
  coords = map fst $ filter (('#' ==) . snd) $ toCoordsList grid
  n = length coords
  in sum [1 | i <- [0..n-2], j <- [i+1..n-1], isSquare2 (drop (i+1) coords) (coords !! i) (coords !! j)]

isSquare2 :: [(Int,Int)] -> (Int,Int) -> (Int,Int) -> Bool
isSquare2 coords p1 p2 = let
  vec = p2 `sub` p1
  vec' = rot90 vec
  vec'' = rot90 vec'
  p3 = p2 `add` vec'
  p4 = p3 `add` vec''
  in p3 `elem` coords && p4 `elem` coords
