module TestUtils (testDayCase) where

import System.Exit (die)
import System.IO.Error (catchIOError, isDoesNotExistError)
import Text.Printf (printf)
import Text.Read (readMaybe)

import Test.Hspec (HasCallStack, Spec, expectationFailure, it, shouldBe)

-- | Test function f against test data c for a given day
testDayCase :: HasCallStack => String -> Int -> Int -> (String -> Int) -> Spec
testDayCase description day c f = it description $ do
    testData <- readTestData day c
    case parseTestCase testData of
        Just (expected, input) -> f input `shouldBe` expected
        Nothing -> expectationFailure "first line of test data is not an Int"

parseTestCase :: String -> Maybe (Int, String)
parseTestCase testData =
    let (eStr, input) = parseOneLine testData
     in do
            e <- readMaybe eStr
            return (e, input)

parseOneLine :: String -> (String, String)
parseOneLine = fmap (drop 1) . break (== '\n')

-- | Read day's test case c test data
readTestData :: Int -> Int -> IO String
readTestData day c = do
    let path = printf "test/input/day%02d-c%02d.txt" day c :: FilePath
    catchIOError (readFile path) (handleIOError path)

handleIOError :: String -> IOError -> IO a
handleIOError path e =
    if isDoesNotExistError e
        then die $ "could not find data file " <> path
        else ioError e
