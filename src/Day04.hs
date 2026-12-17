module Day04 (parse1, part1, parse2, part2) where

import Data.List (find, transpose)
import Data.Maybe (fromMaybe)

parse1 :: String -> [Barcode]
parse1 = map toBarcode . lines

parse2 :: String -> Barcode
parse2 = toBarcode

part1 :: [Barcode] -> Int
part1 = sum . map optimize

part2 :: Barcode -> Int
part2 = optimize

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

--- barcode manipulation

codeLength :: Barcode -> Int
codeLength (Barcode cs) = length cs

-- | Colours grouped by residue mod n along the Barcode
columns :: Int -> Barcode -> [[Colour]]
columns n (Barcode cs) = transpose . takeWhile (not . null) . map (take n) . iterate (drop n) $ cs

--- constraints

data Constraint = Free | Fixed Colour | Contradiction

instance Semigroup Constraint where
    Free <> cons = cons
    cons <> Free = cons
    cons@(Fixed a) <> Fixed b | a == b = cons
    _ <> _ = Contradiction

instance Monoid Constraint where
    mempty = Free

valid :: Constraint -> Bool
valid Contradiction = False
valid _ = True

fromColour :: Colour -> Constraint
fromColour Unknown = Free
fromColour c = Fixed c

consistent :: Barcode -> Int -> Bool
consistent code n = all (valid . foldMap fromColour) (columns n code)

optimize :: Barcode -> Int
optimize code = fromMaybe (codeLength code) $ find (consistent code) [1 .. codeLength code]
