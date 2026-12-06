module Main where
import qualified Data.Set as S
import Data.Bifunctor (second)
import Numeric (showOct)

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

-- Simple DFS with no memoization
getReachableNumbers :: Int -> [MicrowaveButton] -> S.Set Integer
getReachableNumbers totalDepth buttons = getReachableNumbers' totalDepth S.empty 0
  where getReachableNumbers' :: Int -> S.Set Integer -> Integer -> S.Set Integer
        getReachableNumbers' 0 set n = S.insert n set
        getReachableNumbers' depth set n = foldl (getReachableNumbers' (depth-1)) set applied
          where applied = map ((flip applyButton) n) buttons

solve :: String -> Integer
solve = sum . getReachableNumbers 3 . parse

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

