module Day03 (parse, part1, part2) where

parse :: String -> Forest
parse = map mkTiles . lines

part1, part2 :: Forest -> Int
part1 = length . filter good . squares
part2 = const 0

---

type Forest = [[Space]]

offsetX :: Int -> Forest -> Forest
offsetX x = map (drop x)

offsetY :: Int -> Forest -> Forest
offsetY y = drop y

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

sidelengths :: Forest -> [Int]
sidelengths (row : _) = [1 .. length row - 1]
sidelengths _ = []

convert :: [Space] -> [Space] -> [Space] -> [Space] -> [Square]
convert (tl : tls) (tr : trs) (bl : bls) (br : brs) = (Square tl tr bl br) : convert tls trs bls brs
convert _ _ _ _ = []

exhausted :: Forest -> Bool
exhausted [] = True
exhausted ([] : _) = True
exhausted _ = False

leftForests :: Forest -> [Forest]
leftForests f = takeWhile (not . exhausted) $ iterate (offsetY 1) f

squareLocations :: Forest -> [(Forest, Forest, Forest, Forest)]
squareLocations f = do
    tl <- leftForests f
    n <- sidelengths tl
    let bl = offsetY n tl
    let tr = offsetX n tl
    let br = offsetX n bl
    return (tl, tr, bl, br)

fromTuple :: (Forest, Forest, Forest, Forest) -> [Square]
fromTuple (tl, tr, bl, br) = convert (firstRow tl) (firstRow tr) (firstRow bl) (firstRow br)

firstRow :: Forest -> [Space]
firstRow (row : _) = row
firstRow _ = []

squares :: Forest -> [Square]
squares f = concatMap fromTuple $ squareLocations f
