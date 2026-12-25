{-# LANGUAGE DerivingVia #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Day05 (parse, part1, part2) where

import Data.Char (digitToInt)
import Data.Monoid (Endo (Endo))
import qualified Data.Set as Set (Set, map, null, singleton, (\\))

import Data.List (unfoldr)
import Data.Tuple (swap)
import Data.Void (Void)
import Text.Megaparsec (
    MonadParsec (eof),
    Parsec,
    choice,
    errorBundlePretty,
    many,
    optional,
    runParser,
 )
import Text.Megaparsec.Char (char, digitChar, space, string)

parse :: String -> [FancyButton]
parse = either (error . errorBundlePretty) id . runParser buttons "day05"

part1, part2 :: [FancyButton] -> Int
part1 = sum . reachable 3 . mkMicrowave mkActionPart1
part2 = sum . stabilize . mkMicrowave mkActionPart2

--- parsing

type Parser = Parsec Void String

digit :: Parser Digit
digit = mkDigit . digitToInt <$> digitChar

button :: Parser FancyButton
button = char '[' *> choice [appendOrReplace, multiply, divide, octal, bksp] <* char ']'
  where
    appendOrReplace = mk <$> digit <*> optional (string "->" *> digit)
      where
        mk d = maybe (Append d) (Replace d)
    multiply = Multiply <$> (char '*' *> digit)
    divide = Divide <$> (char '/' *> digit)
    octal = Octal <$ string "oct"
    bksp = Backspace <$ string "bksp"

buttons :: Parser [FancyButton]
buttons = space *> many (button <* space) <* eof

---

data Digit = Zero | One | Two | Three | Four | Five | Six | Seven | Eight | Nine
    deriving (Eq, Ord, Bounded, Enum, Show)

mkDigit :: Int -> Digit
mkDigit = toEnum

toValue :: Digit -> Int
toValue = fromEnum

data FancyMicrowave = FancyMicrowave [FancyAction]

mkMicrowave :: (FancyButton -> FancyAction) -> [FancyButton] -> FancyMicrowave
mkMicrowave actionFactory = FancyMicrowave . map actionFactory

newtype FancyAction = FancyAction {($$) :: FancyScreen -> FancyScreen}
    deriving (Semigroup, Monoid) via (Endo FancyScreen)

type FancyScreen = Int

data FancyButton
    = Append Digit
    | Multiply Digit
    | Divide Digit
    | Replace Digit Digit
    | Octal
    | Backspace

mkActionPart1 :: FancyButton -> FancyAction
mkActionPart1 (Append d) = let d' = toValue d in FancyAction $ \val -> 10 * val + d'
mkActionPart1 (Multiply d) = let d' = toValue d in FancyAction (* d')
mkActionPart1 (Divide d) = let d' = max 1 (toValue d) in FancyAction (`div` d')
mkActionPart1 (Replace d e) = FancyAction $ \val -> fromDigits $ replace d e (toDigits val)
  where
    replace :: (Eq a) => a -> a -> [a] -> [a]
    replace x y = map (\a -> if a == x then y else a)
mkActionPart1 Octal = FancyAction $ fromDigits . toDigitsBase 8
mkActionPart1 Backspace = FancyAction (`div` 10)

-- | In part2, perform the identity instead if the result would have strictly more than 4 digits
mkActionPart2 :: FancyButton -> FancyAction
mkActionPart2 btn = let action = mkActionPart1 btn in guarded shortEnough action

shortEnough :: FancyScreen -> Bool
shortEnough val = val < 10000

ifElse :: (FancyScreen -> Bool) -> FancyAction -> FancyAction -> FancyAction
ifElse p a1 a2 = FancyAction $ \val -> let val1 = a1 $$ val in if p val1 then val1 else a2 $$ val

guarded :: (FancyScreen -> Bool) -> FancyAction -> FancyAction
guarded p a = ifElse p a mempty

-- | Digits are always interpreted base 10
fromDigits :: [Digit] -> FancyScreen
fromDigits ds = foldr (\d val -> 10 * val + toValue d) 0 ds

-- | Any base 2 <= n <= 10. Significant digits are at the tail of the list.
toDigitsBase :: Int -> FancyScreen -> [Digit]
toDigitsBase _ 0 = [Zero]
toDigitsBase b val = map mkDigit . unfoldr (\v -> if v > 0 then Just . swap $ v `divMod` b else Nothing) $ val

-- | Base 10
toDigits :: FancyScreen -> [Digit]
toDigits = toDigitsBase 10

--- algorithm
-- Idea: start with the collection containing 0, then iteratively apply all all button presses to the collection
-- Do so in a Set every time, so that you perform the minimal amount of computations

type Collection = Set.Set FancyScreen

base :: Collection
base = Set.singleton 0

apply :: FancyMicrowave -> Collection -> Collection
apply (FancyMicrowave actions) c = foldMap (\a -> Set.map (a $$) c) actions

reachable :: Int -> FancyMicrowave -> Collection
reachable n microwave = mconcat $ take (n + 1) $ iterate (apply microwave) base

closure :: (Collection -> Collection) -> Collection -> Collection
closure step start = go start start
  where
    go seen frontier
        | Set.null frontier = seen
        | otherwise =
            let new = step frontier Set.\\ seen
             in go (seen <> new) new

stabilize :: FancyMicrowave -> Collection
stabilize microwave = closure (apply microwave) base
