module Parsing (Parser, (.$.)) where

import Data.Void (Void)
import Text.Megaparsec (
        Parsec,
        errorBundlePretty,
        runParser,
 )

type Parser = Parsec Void String

(.$.) :: Parser a -> String -> a
(.$.) p = either (error . errorBundlePretty) id . runParser p "anonymous"
