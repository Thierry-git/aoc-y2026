module Day03Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec

import Day03 (parse, part1, part2)

spec :: Spec
spec = do
    testDayCase "part1 example 1" 3 1 (part1 . parse)
    testDayCase "part1 example 2" 3 2 (part1 . parse)
    testDayCase "part1 example 3" 3 3 (part1 . parse)
    testDayCase "part1 example 4" 3 4 (part1 . parse)
    testDayCase "part1 example 5" 3 5 (part1 . parse)
    testDayCase "part1 example 6" 3 6 (part1 . parse)
    testDayCase "part1 example 7" 3 7 (part1 . parse)
    testDayCase "part1 example 8" 3 8 (part1 . parse)
    testDayCase "part1 example 9" 3 9 (part1 . parse)
    testDayCase "part1 example 10" 3 10 (part1 . parse)
    testDayCase "part1 empty forest" 3 11 (part1 . parse)
    testDayCase "part2 example 1" 3 12 (part2 . parse)
    testDayCase "part2 example 2" 3 13 (part2 . parse)
    testDayCase "part2 example 3" 3 14 (part2 . parse)
    testDayCase "part2 example 4" 3 15 (part2 . parse)
    testDayCase "part2 example 5" 3 16 (part2 . parse)
    testDayCase "part2 example 6" 3 17 (part2 . parse)
    testDayCase "part2 example 7" 3 18 (part2 . parse)
    testDayCase "part2 example 8" 3 19 (part2 . parse)
    testDayCase "part2 empty forest" 3 20 (part2 . parse)
