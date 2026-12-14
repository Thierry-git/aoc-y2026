module Day01 (parse, part1, part2) where

import Data.List (group, sort, sortOn)
import Data.Monoid (Product (..))
import Data.Ord (Down (Down))

parse :: String -> [Int]
parse = map read . lines

solveWithKey :: (Ord a) => (Int -> a) -> [Int] -> Int
solveWithKey f ns = getProduct . mconcat . map (Product . \(a, _) -> a) . take 3 . sortOn (\(_, b) -> f b) $ grouped
  where
    grouped = map summarize . group . sort $ ns
    summarize [] = (0, 0)
    summarize run@(identifier : _) = (identifier, length run)

part1, part2 :: [Int] -> Int
part1 = solveWithKey Down
part2 = solveWithKey id

data Count = Count Int Word
    deriving (Eq)

instance Ord Count where
    (Count _ n) <= (Count _ m) = n <= m
