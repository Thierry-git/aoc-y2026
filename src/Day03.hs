module Day03 (parse, part1, part2) where

import Data.List (genericLength)
import Data.Set (Set, fromList)
import GHC.Arr

parse :: String -> Forest
parse s = array (1, d) $ zip [1 ..] fArr'
  where
    f = toList s
    d = dim f
    fArr' :: [Array Int Space]
    fArr' = array (1, d) . zip [1 ..] <$> f

part1, part2 :: Forest -> Int
part1 f = countGood $ genForestLists f horizontalLine
part2 f = countGood $ genForestLists f (allLines n)
  where
    (_, n) = bounds f

-- part1

type ForestList = [[Space]]

offsetX :: Int -> ForestList -> ForestList
offsetX x = map (drop x)

offsetY :: Int -> ForestList -> ForestList
offsetY y = drop y

toList :: String -> ForestList
toList = map mkTiles . lines

dim :: ForestList -> Int
dim = genericLength

type Forest = Array Int (Array Int Space)

data Space = Tree | Ground

mkTile :: Char -> Space
mkTile '#' = Tree
mkTile _ = Ground

mkTiles :: String -> [Space]
mkTiles = map mkTile . filter (`elem` "#.")

data Square = Square Space Space Space Space

good :: Square -> Bool
good (Square Tree Tree Tree Tree) = True
good _ = False

-- | Horizontal and vertical displacement
data LineSupport = LineSupport Int Int

instance Eq LineSupport where
    (LineSupport x y) == (LineSupport a b) = x * b == y * a

instance Ord LineSupport where
    (LineSupport x y) <= (LineSupport a b) = y * a <= x * b

{- | All distinct line supports from the triangle x <- [1 .. n], y <- [0 .. x]
| Importantly, created from the smallest denominator first, so we can assume y/x is in lowest terms
-}
allLines :: Int -> Set LineSupport
allLines n = fromList [LineSupport x y | x <- [1 .. n], y <- [0 .. x]]

horizontalLine :: Set LineSupport
horizontalLine = fromList [LineSupport 1 0]

-- TODO: actually implement. Right now, this just does the job of part 1

-- | Generates a ForestList by indexing into a Forest at an angle determined by a LineSupport
genForestList :: Forest -> LineSupport -> ForestList
genForestList f (LineSupport _ _) = [[f ! y ! x | x <- [1 .. n]] | y <- [1 .. n]]
  where
    (_, n) = bounds f

genForestLists :: Forest -> Set LineSupport -> [ForestList]
genForestLists f ls = concatMap (\l -> [genForestList f l]) ls

sidelengths :: ForestList -> [Int]
sidelengths (row : _) = [1 .. length row - 1]
sidelengths _ = []

convert :: [Space] -> [Space] -> [Space] -> [Space] -> [Square]
convert (tl : tls) (tr : trs) (bl : bls) (br : brs) = (Square tl tr bl br) : convert tls trs bls brs
convert _ _ _ _ = []

exhausted :: ForestList -> Bool
exhausted [] = True
exhausted ([] : _) = True
exhausted _ = False

leftForests :: ForestList -> [ForestList]
leftForests f = takeWhile (not . exhausted) $ iterate (offsetY 1) f

squareLocations :: ForestList -> [(ForestList, ForestList, ForestList, ForestList)]
squareLocations f = do
    tl <- leftForests f
    n <- sidelengths tl
    let bl = offsetY n tl
    let tr = offsetX n tl
    let br = offsetX n bl
    return (tl, tr, bl, br)

fromTuple :: (ForestList, ForestList, ForestList, ForestList) -> [Square]
fromTuple (tl, tr, bl, br) = convert (firstRow tl) (firstRow tr) (firstRow bl) (firstRow br)

firstRow :: ForestList -> [Space]
firstRow (row : _) = row
firstRow _ = []

squares :: ForestList -> [Square]
squares f = concatMap fromTuple $ squareLocations f

countGoodFromForestList :: ForestList -> Int
countGoodFromForestList = length . filter good . squares

countGood :: [ForestList] -> Int
countGood = sum . map countGoodFromForestList
