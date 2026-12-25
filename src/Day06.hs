module Day06 (parse, part1, part2) where

import Parsing (Parser, (.$.))
import Text.Megaparsec (MonadParsec (eof), many, sepBy)
import Text.Megaparsec.Char (char, space)
import Text.Megaparsec.Char.Lexer (decimal)

parse :: String -> InstructionManual
parse = (.$.) manual

part1, part2 :: InstructionManual -> Int
part1 = length
part2 = const 0

--- parsing data

type Id = Word

type InstructionManual = [Instruction]

data Instruction = Instruction {from :: Id, to :: [Id]}
    deriving (Show)

--- parsing

identifier :: Parser Id
identifier = decimal

identifiers :: Parser [Id]
identifiers = identifier `sepBy` char ','

instruction :: Parser Instruction
instruction = Instruction <$> identifier <* char '-' <*> identifiers

manual :: Parser InstructionManual
manual = space *> many (instruction <* space) <* eof
