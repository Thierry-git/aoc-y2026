module Day06Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec

import Day05 (parse, part1)

spec :: Spec
spec = do
    testDayCase "part1 example 1" 6 1 (part1 . parse)
    testDayCase "part1 degenerate" 6 2 (part1 . parse)
