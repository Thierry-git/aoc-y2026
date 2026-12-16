module Day04Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec

import Day04 (parse, part1)

spec :: Spec
spec = do
    testDayCase "part1 example 1" 4 1 (part1 . parse)
    testDayCase "part1 example 2" 4 2 (part1 . parse)
    testDayCase "part1 example 3" 4 3 (part1 . parse)
    testDayCase "part1 example 4" 4 4 (part1 . parse)
    testDayCase "part1 example 5" 4 5 (part1 . parse)
    testDayCase "part1 example 6" 4 6 (part1 . parse)
    testDayCase "part1 no barcodes" 4 7 (part1 . parse)
    testDayCase "part1 sum of barcodes" 4 8 (part1 . parse)
