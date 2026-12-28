module Day06 (parse, part1, part2) where

import qualified Data.Map as Map
import qualified Data.Set as Set

import Collection (frontiers)

import Parsing (Parser, (.$.))
import Text.Megaparsec (MonadParsec (eof), many, sepBy)
import Text.Megaparsec.Char (char, space)
import Text.Megaparsec.Char.Lexer (decimal)

parse :: String -> InstructionManual
parse = (.$.) manual

part1, part2 :: InstructionManual -> Int
part1 = centre . mkGraph
part2 = const 0

--- parsing data

type Id = Int

type InstructionManual = [Instruction]

data Instruction = Instruction {from :: Id, to :: Set.Set Id}
    deriving (Eq, Show)

--- parsing

identifier :: Parser Id
identifier = decimal

identifiers :: Parser [Id]
identifiers = identifier `sepBy` char ','

instruction :: Parser Instruction
instruction = Instruction <$> identifier <* char '-' <*> (Set.fromList <$> identifiers)

manual :: Parser InstructionManual
manual = space *> many (instruction <* space) <* eof

--- conversion to a better data structure for part1

type Graph = Map.Map Id (Set.Set Id)

neighbours :: Graph -> Set.Set Id -> Set.Set Id
neighbours g = foldMap $ \light -> Map.findWithDefault Set.empty light g

outer :: Graph -> Set.Set Id
outer = Map.keysSet . Map.filter ((< 4) . Set.size)

layers :: Graph -> [Set.Set Id]
layers graph = frontiers (neighbours graph) (outer graph)

centre :: Graph -> Id
centre graph = case map Set.toList . reverse $ layers graph of
    [c] : _ -> c
    _ -> error "no unique centre"

mkGraph :: InstructionManual -> Graph
mkGraph = foldr ($) Map.empty . map insertConnection . concatMap toConnections

data Connection = Connection Id Id

toConnections :: Instruction -> [Connection]
toConnections instr = let k = from instr in [Connection k v | v <- Set.toList $ to instr]

insertConnection :: Connection -> Graph -> Graph
insertConnection (Connection a b) = pushback (b, a) . pushback (a, b)
  where
    pushback (k, v) = Map.insertWith (<>) k $ Set.singleton v
