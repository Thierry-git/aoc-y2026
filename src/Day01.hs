module Day01 (parse, part1, part2) where

parse :: String -> [String]
parse = lines

part1, part2 :: [String] -> Int
part1 = length
part2 = const 0
