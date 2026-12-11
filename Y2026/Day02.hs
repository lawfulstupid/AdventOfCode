module AdventOfCode.Y2026.Day2 where

import AdventOfCode.Common.File (getInput)
import Data.List

sample1 = "obbvb"
sample2 = "roygbv"
sample3 = "vbgyor"
sample4 = "vvvvvv"
sample5 = "rybryb"
sample6 = "vrvbvg"
sample7 = "groovyyoyo"
sample8 = "roygbvroygbvroygbv"
input = "vgrgbgrrbgrobgbrvrgrbrooggrggggoggrorrgvvgrrovgvgbgbrgvbrgoroggrrrrorrrogbrogogrggbrrrovggbrrvrogvrgbboogrbbvvoorvggrbbooorbbovroobrorrgogbgggggorbogbbrbrooogbrvgvoogovvobborgvgvgovrgbvobgogrvroorbgrbgrroogorvggrogvrrvoogooggobobrrgborgvrogbgbvvrvgvoobrborrbgrbrbgvvgogoovbooororovgrrgrgbbgggroovoorrrrorvbrbrrobrggrrrbgogogggvvgrvbbrooggbbbobrroggggorovbbrgrovggogogogrbgvgbgobvrbbobgogvorvbbogorobvvovrorvororgbogorggvgborrrrrvoggoogogrvogorrggrrgbvbobgovrrbrrrbrgorbrvogovvgrgvbrbvbbbbrvoobogrbrogbgroborbrrobrgoorbrovorvobgbggbbgoborggorgorovrbobgbggogoogrborrorvrggbggobbbrbgrrggbggrrggvrbvrroovvgrrbbrrororgbbgobvogoorogvgogvgrorrogrgbrgroggovborgbrobbgogvvvbrgrrgbbrvrorrvvbrvorgbbbooroobbbooorvrgvgbggogggorgrrgrbgbbooobgbrrgrbrbbobvbobrgvroooovorvgggbgobbbbbbgorrrvvrrggvbggobroggoggrrogvoogorrgrgrbggbbggbrrobbrrbrggogorvgggvrgoggbrooggovorggoorvrgooovbggorvggrbrorbbrvoovogobgobgvbgbggrrgorrrorvogbrobogggrrgorgbrooorgrvrgrggobggrgrrbggobrrvrgbrbobbvorrbboobbrgvoogrrrrgoorgbobvbvgbrvggvoorvggvorgggvrrbgbroborgrgggoooobborggorvbgvrrvbgobogbogogrrgoggvbogrbvgvg"

numericalise :: Char -> Int
numericalise 'r' = 6
numericalise 'o' = 1
numericalise 'y' = 2
numericalise 'g' = 3
numericalise 'b' = 4
numericalise 'v' = 5

dist :: Int -> Int -> Int
dist b a = case (b - a) `mod` 6 of
  0 -> 6
  d -> d

part1 :: String -> Int
part1 input = snd $ foldl (\(curr, len) next -> (next, len + dist next curr)) (0, 0) $ map numericalise input

part2 input = part1 $ sortOn (negate.numericalise) input