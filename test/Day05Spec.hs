module Day05Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec

import Day05 (parse, part1, part2)

spec :: Spec
spec = do
    testDayCase "part1 example 1" 5 1 (part1 . parse)
    testDayCase "part1 replace 0 button" 5 2 (part1 . parse)
    testDayCase "part1 empty fancy microwave" 5 3 (part1 . parse)
    testDayCase "part2 example 1" 5 4 (part2 . parse)
    testDayCase "part2 empty fancy microwave" 5 5 (part2 . parse)
