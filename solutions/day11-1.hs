module Main where
import Data.List (isPrefixOf)

-- (Instruction function, Condition)
type Instruction = (Integer -> Integer, Integer -> Bool)

executeInstruction :: Integer -> Instruction -> Integer
executeInstruction acc (f, cond)
  | cond acc = f acc
  | otherwise = acc

solve :: String -> Integer
solve = foldl' executeInstruction 2026 . parse

parse :: String -> [Instruction]
parse = map parseInstruction . lines
  where parseInstruction line = (function, condition)
          where function
                  | "acc" `isPrefixOf` instString = (+) . read . takeWhile (/=' ') . drop (length "acc + ") $ instString
                  | otherwise = (-) . read . takeWhile (/=' ') $ instString
                  where instString = drop (length "acc = ") line
                condition
                  | null condString = const True
                  | (head condString) == '>' = (flip (>)) n
                  | otherwise = (flip (<)) n
                  where condString = drop (length "if acc ") . dropWhile (/='i') $ line
                        n = read . drop 2 $ condString

main :: IO ()
main = do
  input <- readFile "inputs/day11.txt"
  print (solve input)
