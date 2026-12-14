module Day01Spec (spec) where

import Hedgehog (forAll, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import Day01 (parse, part1)

spec :: Spec
spec = describe "Day01" $ do
    it "part1 example" $
        part1 (parse "a\nb\nc\n") `shouldBe` 3
    
    it "part1 counts lines" $ hedgehog $ do
        s <- forAll $ Gen.string (Range.linear 0 200) (Gen.element "ab\n")
        part1 (parse s) === length (lines s)
