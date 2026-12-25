module Main (main) where

import System.Environment (getArgs)
import System.Exit (die)
import System.IO.Error (catchIOError, isDoesNotExistError)
import Text.Printf (printf)
import Text.Read (readMaybe)

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06

main :: IO ()
main = do
    n <- getArgs >>= parseDay
    input <- readInput n
    case n of
        1 -> run Day01.parse Day01.part1 Day01.part2 input
        2 -> run Day02.parse Day02.part1 Day02.part2 input
        3 -> run Day03.parse Day03.part1 Day03.part2 input
        4 -> run' Day04.parse1 Day04.part1 Day04.parse2 Day04.part2 input
        5 -> run Day05.parse Day05.part1 Day05.part2 input
        6 -> run Day06.parse Day06.part1 Day06.part2 input
        _ -> putStrLn "not solved yet"
  where
    run p f g s = let x = p s in print (f x) >> print (g x)
    run' p1 f p2 g s = print (f $ p1 s) >> print (g $ p2 s)

-- | Turn the command-line arguments into a day number.
parseDay :: [String] -> IO Int
parseDay args = case map readMaybe args of
    [Just n] | 1 <= n && n <= 12 -> return n
    _ -> die $ "unhandled args\nusage: stack run -- n    // 1 <= n <= 12, the day number"

-- | Read the puzzle input for day @n@ from @input/dayNN.txt@.
readInput :: Int -> IO String
readInput n = do
    let path = printf "input/day%02d.txt" n :: FilePath
    catchIOError (readFile path) (handleIOError path)

handleIOError :: String -> IOError -> IO a
handleIOError path e =
    if isDoesNotExistError e
        then die $ "could not find file " <> path
        else ioError e
