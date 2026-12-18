module Day05 (parse, part1, part2) where

import Data.Char (digitToInt)
import Data.Set (Set, empty, fromList, insert, toList)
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

parse :: String -> FancyMicrowave
parse = FancyMicrowave . map mkAction . either (error . errorBundlePretty) id . runParser buttons "day05"

part1, part2 :: FancyMicrowave -> Int
part1 = sumCollection . (reachable 3)
part2 = const 0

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
    deriving (Eq, Ord, Bounded)

mkDigit :: Int -> Digit
mkDigit 0 = Zero
mkDigit 1 = One
mkDigit 2 = Two
mkDigit 3 = Three
mkDigit 4 = Four
mkDigit 5 = Five
mkDigit 6 = Six
mkDigit 7 = Seven
mkDigit 8 = Eight
mkDigit 9 = Nine
mkDigit _ = Zero

toValue :: Digit -> Int
toValue Zero = 0
toValue One = 1
toValue Two = 2
toValue Three = 3
toValue Four = 4
toValue Five = 5
toValue Six = 6
toValue Seven = 7
toValue Eight = 8
toValue Nine = 9

data FancyMicrowave = FancyMicrowave [FancyAction]

newtype FancyAction = FancyAction (FancyScreen -> FancyScreen)

type FancyScreen = Int

data FancyButton
    = Append Digit
    | Multiply Digit
    | Divide Digit
    | Replace Digit Digit
    | Octal
    | Backspace

($$) :: FancyAction -> FancyScreen -> FancyScreen
($$) (FancyAction f) = ($) f

mkAction :: FancyButton -> FancyAction
mkAction (Append d) = let d' = toValue d in FancyAction $ \val -> 10 * val + d'
mkAction (Multiply d) = let d' = toValue d in FancyAction (* d')
mkAction (Divide d) = let d' = max 1 (toValue d) in FancyAction (`div` d')
mkAction (Replace d e) = FancyAction $ \val -> fromDigits $ replace d e (toDigits val)
  where
    replace :: (Eq a) => a -> a -> [a] -> [a]
    replace x y = map (\a -> if a == x then y else a)
mkAction Octal = FancyAction $ fromDigits . toDigitsBase 8
mkAction Backspace = FancyAction (`div` 10)

-- | Digits are always interpreted base 10
fromDigits :: [Digit] -> FancyScreen
fromDigits ds = foldl' (\val d -> 10 * val + toValue d) 0 ds

-- | Any base 2 <= n <= 10. Significant digits are at the head of the list.
toDigitsBase :: Int -> FancyScreen -> [Digit]
toDigitsBase n val | val < 0 = toDigitsBase n 0
toDigitsBase n val | 1 < n && n <= 10 = go [] val
  where
    go [] 0 = [Zero]
    go ds 0 = ds
    go ds v = let (v', d) = v `divMod` n in go (mkDigit d : ds) v'
toDigitsBase _ val = toDigitsBase 10 val

-- | Base 10
toDigits :: FancyScreen -> [Digit]
toDigits = toDigitsBase 10

--- algorithm
-- Idea: start with the collection containing 0, then iteratively apply all all button presses to the collection
-- Do so in a Set every time, so that you perform the minimal amount of computations

type Collection = Set FancyScreen

base :: Collection
base = insert 0 empty

apply :: FancyMicrowave -> Collection -> Collection
apply (FancyMicrowave actions) collection =
    let vals = toList collection
     in fromList $ do
            action <- actions
            val <- vals
            return $ action $$ val

reachable :: Int -> FancyMicrowave -> Collection
reachable n microwave = mconcat $ take (n + 1) $ iterate (apply microwave) base

sumCollection :: Collection -> Int
sumCollection = sum
