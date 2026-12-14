module Day02Spec (spec) where

import TestUtils (testDayCase)

import Test.Hspec

import Day02 (parse, part1)

spec :: Spec
spec = do
    testDayCase "part1 example 1" 2 1 (part1 . parse)
    testDayCase "part1 example 2" 2 2 (part1 . parse)
    testDayCase "part1 example 3" 2 3 (part1 . parse)
    testDayCase "part1 empty program" 2 4 (part1 . parse)
