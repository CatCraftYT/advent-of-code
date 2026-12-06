module Main where
import qualified Data.Set as S
import Data.Bifunctor (second)
import Numeric (showOct)
import Data.List (find)
import Data.Maybe (fromJust)

type MicrowaveDigits = Integer
data MicrowaveButton =
  Value Integer
  | Multiply Integer
  | Divide Integer
  | Substitute Char Char
  | Octal
  | Back
  deriving (Show, Eq)

replace :: Char -> Char -> String -> String
replace _ _ "" = ""
replace a b (x:xs)
  | x == a = b : replace a b xs
  | otherwise = x : replace a b xs

applyButton :: MicrowaveButton -> MicrowaveDigits -> MicrowaveDigits
applyButton (Value n) = (+n) . (*10)
applyButton (Multiply n) = (*n)
applyButton (Divide n) = (`div` n)
applyButton (Substitute a b) = read . replace a b . show
applyButton (Octal) = read . (flip showOct) ""
applyButton (Back) = (`div` 10)

-- Given a set of digits, apply every button to every number in the set, then
-- put the results back into the set (filtering out those over 4 digits long).
applyStep :: [MicrowaveButton] -> S.Set MicrowaveDigits -> S.Set MicrowaveDigits
applyStep buttons digits = S.filter (<=9999) $ foldr addDigitResults digits digits
  where addButtonResults digit button set = S.insert (applyButton button digit) set
        addDigitResults digit set = foldr (addButtonResults digit) set buttons

-- Apply the buttons to every result digit repeatedly until it results in no
-- changes.
solve :: String -> Integer
solve s = sum . snd . fromJust . find (\(a, b) -> a == b) $ zip iterations (drop 1 iterations)
  where buttons = parse s
        iterations = iterate (applyStep buttons) (S.singleton 0)

parse :: String -> [MicrowaveButton]
parse "" = []
parse s = button : parse rest
  where (buttonText, rest) = second (drop 1) . break (==' ') $ s
        button
          | 'o' `elem` buttonText = Octal
          | 'b' `elem` buttonText = Back
          | '-' `elem` buttonText = Substitute a b
          | '/' `elem` buttonText = Divide . read . takeWhile (/=']') . drop 2 $ buttonText
          | '*' `elem` buttonText = Multiply . read . takeWhile (/=']') . drop 2 $ buttonText
          | otherwise = Value . read . takeWhile (/=']') . drop 1 $ buttonText
          where a = head . drop 1 $ buttonText
                b = head . drop 1 . dropWhile (/='>') $ buttonText

main :: IO ()
main = do
  input <- readFile "inputs/day5.txt"
  print (solve input)
