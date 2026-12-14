module Day01Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec (Spec)

import Day01 (parse, part1, part2)

spec :: Spec
spec = do
    testDayCase "part1 example" 1 1 (part1 . parse)
    testDayCase "part2 example" 1 2 (part2 . parse)
