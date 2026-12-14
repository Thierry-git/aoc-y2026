module Main (main) where

import System.Environment (getArgs)
import Text.Printf (printf)
import qualified Day01

main :: IO ()
main = do
    [n] <- map read <$> getArgs
    input <- readFile $ printf "input/day%02d.txt" (n :: Int)
    case n of
        1 -> run Day01.parse Day01.part1 Day01.part2 input
        _ -> putStrLn "not solved yet"
    where
        run p f g s = let x = p s in print (f x) >> print (g x)
