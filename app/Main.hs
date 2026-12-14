module Main (main) where

import System.Environment (getArgs)
import Text.Printf (printf)
import qualified Day01
import System.IO.Error (isDoesNotExistError, catchIOError)
import System.Exit (die)
import Text.Read (readMaybe)

main :: IO ()
main = do
    n <- getArgs >>= parseDay
    input <- readInput n
    case n of
        1 -> run Day01.parse Day01.part1 Day01.part2 input
        _ -> putStrLn "not solved yet"
    where
        run p f g s = let x = p s in print (f x) >> print (g x)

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
handleIOError path e = if isDoesNotExistError e
    then die $ "could not find file " <> path
    else ioError e
