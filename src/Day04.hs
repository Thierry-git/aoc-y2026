module Day04 (parse, part1, part2) where

import Control.Monad (when)
import Control.Monad.Trans.State (State, evalState, get, modify)
import Data.List (find)
import Data.Maybe (fromMaybe)

parse :: String -> [Barcode]
parse = map toBarcode . lines

part1, part2 :: [Barcode] -> Int
part1 = sum . map optimize
part2 = const 0

data Colour = Red | Orange | Yellow | Green | Blue | Violet | Unknown
    deriving (Eq)

newtype Barcode = Barcode [Colour]

-- parsing

toColour :: Char -> Colour
toColour 'r' = Red
toColour 'o' = Orange
toColour 'y' = Yellow
toColour 'g' = Green
toColour 'b' = Blue
toColour 'v' = Violet
toColour '?' = Unknown
toColour _ = Unknown

toBarcode :: String -> Barcode
toBarcode = Barcode . map toColour . filter (`elem` "roygbv?")

-- barcode manipulation

codeLength :: Barcode -> Int
codeLength (Barcode cs) = length cs

---

data Constraint = Free | Fixed Colour | Contradiction

apply :: Colour -> Constraint -> Constraint
apply Unknown con = con
apply c Free = Fixed c
apply c con@(Fixed d) = if c == d then con else Contradiction
apply _ Contradiction = Contradiction

applyOnHead :: Colour -> [Constraint] -> [Constraint]
applyOnHead _ [] = []
applyOnHead c (con : cons) = apply c con : cons

cycleLeft :: [Constraint] -> [Constraint]
cycleLeft cons = take (length cons) . drop 1 $ cycle cons

valid :: Constraint -> Bool
valid Contradiction = False
valid _ = True

type InstructionSearch = State [Constraint]

-- | A Free-only constraint collection of length n
freeConstraint :: Int -> [Constraint]
freeConstraint n = take n $ repeat Free

constrainBy :: Barcode -> InstructionSearch ()
constrainBy (Barcode (c : cs)) =
    modify (applyOnHead c)
        >> modify cycleLeft
        >> when (not . null $ cs) (constrainBy $ Barcode cs)
constrainBy _ = return ()

satisfiable :: InstructionSearch Bool
satisfiable = get >>= return . all valid

-- | True iff the Barcode is satisfiable with a solution of length n
runSearch :: Barcode -> Int -> Bool
runSearch code n = evalState (constrainBy code >> satisfiable) (freeConstraint n)

optimize :: Barcode -> Int
optimize code = fromMaybe (codeLength code) $ find (runSearch code) [1 .. codeLength code]
