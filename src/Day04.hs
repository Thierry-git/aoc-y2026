module Day04 (parse, part1, part2) where

import GHC.Arr (Array, array, bounds)
import qualified GHC.Arr as Arr ((!))

parse :: String -> [Barcode]
parse = map (fromLine) . lines

part1, part2 :: [Barcode] -> Int
part1 = length
part2 = const 0

data Colour = Red | Orange | Yellow | Green | Blue | Violet

newtype Barcode = Barcode (Array Int Colour)

-- parsing

toColour :: Char -> Colour
toColour 'r' = Red
toColour 'o' = Orange
toColour 'y' = Yellow
toColour 'g' = Green
toColour 'b' = Blue
toColour 'v' = Violet
toColour _ = Violet

toColours :: String -> [Colour]
toColours = map toColour . filter (`elem` "roygbv")

fromLine :: String -> Barcode
fromLine s = Barcode $ array (1, length s) $ zip [1 ..] $ toColours s

-- barcode manipulation

-- | Returns (len, orig) for the indices of the array
lenOrig :: Barcode -> (Int, Int)
lenOrig (Barcode arr) = let (a, b) = bounds arr in (b - a + 1, a)

orig :: Barcode -> Int
orig code = let (_, o) = lenOrig code in o

len :: Barcode -> Int
len code = let (l, _) = lenOrig code in l

(!) :: Barcode -> Int -> Colour
code@(Barcode arr) ! n =
    let (l, o) = lenOrig code
        r = n `mod` l
     in arr Arr.! (o + r)

cycleCodeFromOffset :: Int -> Barcode -> [Colour]
cycleCodeFromOffset offset code =
    let o = orig code
     in cycle $ (!) code <$> [o + offset ..]

cycleCode :: Barcode -> [Colour]
cycleCode = cycleCodeFromOffset 0
