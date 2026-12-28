module Day06 (parse, part1, part2) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Data.Maybe (fromMaybe, listToMaybe)
import Parsing (Parser, (.$.))
import Text.Megaparsec (MonadParsec (eof), many, sepBy)
import Text.Megaparsec.Char (char, space)
import Text.Megaparsec.Char.Lexer (decimal)

parse :: String -> InstructionManual
parse = (.$.) manual

part1, part2 :: InstructionManual -> Int
part1 = getAnOuter . until justCenterLeft stripOuter . mkLightIndices
part2 = const 0

--- parsing data

type Id = Int

type InstructionManual = [Instruction]

data Instruction = Instruction {from :: Id, to :: Set.Set Id}
    deriving (Eq, Show)

instance Ord Instruction where
    Instruction a _ <= Instruction b _ = a <= b

--- parsing

identifier :: Parser Id
identifier = decimal

identifiers :: Parser [Id]
identifiers = identifier `sepBy` char ','

instruction :: Parser Instruction
instruction = Instruction <$> identifier <* char '-' <*> (Set.fromList <$> identifiers)

manual :: Parser InstructionManual
manual = space *> many (instruction <* space) <* eof

--- conversion to a better data structure

-- The goal is to be able to quickly determing at each step what the outer layer is.
-- Conceptually this is very easy: an interior light is characterized by having 4 connections; an interior light by having strictly less than 4.
-- The challenge is to prepare the data to do this effectively at every step, and such that stripping that outer layer is not costly.

-- The point is to be able to perform the following quickly:
--      - remove a light and update the connections of all other lights consequently
--      - find all lights having less than 4 connections
type Index = Map.Map Id Instruction
data LightIndices = LightIndices {inner :: Index, outer :: Index}
    deriving (Show)

onEach :: (Index -> Index) -> (Index -> Index) -> LightIndices -> LightIndices
onEach f g indices = LightIndices (f . inner $ indices) (g . outer $ indices)

onBoth :: (Index -> Index) -> LightIndices -> LightIndices
onBoth f = onEach f f

onInner :: (Index -> Index) -> LightIndices -> LightIndices
onInner f = onEach f id

onOuter :: (Index -> Index) -> LightIndices -> LightIndices
onOuter g = onEach id g

mkLightIndices :: InstructionManual -> LightIndices
mkLightIndices = split . mkIndex

emptyIndices :: LightIndices
emptyIndices = LightIndices Map.empty Map.empty

findIndex :: Id -> LightIndices -> Maybe Index
findIndex light indices
    | light `Map.member` outer indices = Just $ outer indices
    | light `Map.member` inner indices = Just $ inner indices
    | otherwise = Nothing

isOuter :: Instruction -> Bool
isOuter = (< 4) . length . to

insert :: Instruction -> LightIndices -> LightIndices
insert instr = (if isOuter instr then onOuter else onInner) $ Map.insert (from instr) instr

(\\) :: LightIndices -> Id -> LightIndices
indices \\ light =
    let cs = connectionsOf light (fromMaybe Map.empty $ findIndex light indices)
     in onBoth (Map.delete light) . foldr (onBoth . rmConnection) indices $ cs

recategorize :: LightIndices -> LightIndices
recategorize indices = split $ inner indices <> outer indices

stripOuter :: LightIndices -> LightIndices
stripOuter indices =
    let o = Map.keys . outer $ indices
     in recategorize . foldl' (\\) indices $ o

data Connection = Connection Id Id

toConnections :: Instruction -> [Connection]
toConnections instr = let k = from instr in [Connection k v | v <- Set.toList $ to instr]

mkIndex :: InstructionManual -> Index
mkIndex = foldr ($) Map.empty . map insertConnection . concatMap toConnections

insertConnection :: Connection -> Index -> Index
insertConnection (Connection a b) = pushback (b, a) . pushback (a, b)
  where
    pushback (k, v) = Map.insertWith resolve k (Instruction k $ Set.singleton v)
    -- \| Assumes both instructions have the same key
    resolve i1 i2 = let k = from i1 in Instruction k $ to i1 <> to i2

rmConnection :: Connection -> Index -> Index
rmConnection (Connection a b) = rm (b, a) . rm (a, b)
  where
    rm (k, v) = Map.adjust (\(Instruction k' ids) -> Instruction k' $ ids Set.\\ Set.singleton v) k

connectionsOf :: Id -> Index -> [Connection]
connectionsOf k index = concatMap toConnections $ Map.lookup k index

-- | Split into two indices, with lights having <4, resp. ==4, neighbours
split :: Index -> LightIndices
split = foldr insert emptyIndices

justCenterLeft :: LightIndices -> Bool
justCenterLeft indices = Map.null (inner $ indices) && length (outer $ indices) == 1

getAnOuter :: LightIndices -> Id
getAnOuter = fromMaybe 0 . listToMaybe . Map.keys . outer
