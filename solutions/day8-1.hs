module Main where
import Data.Maybe (fromJust)
import Data.List (find)

type Password = (String, Int, Int)

passwordSeed :: Password -> String
passwordSeed (seed,_,_) = seed

passwordStart :: Password -> Int
passwordStart (_,start,_) = start

passwordLength :: Password -> Int
passwordLength (_,_,len) = len

generatePassword :: Password -> String
generatePassword (seed, start, len) = take len . drop (start-1) . fromJust . find ((>=(start + len)) . length) . map snd $ iterate step (0,seed)
  where step (n,pw) = (n+1, pw ++ (reverse . take (n+1) . drop n $ pw))

solve :: String -> String
solve = generatePassword . parse

parse :: String -> Password
parse input = (seed, read start, read len)
  where (seed,rest1) = break (=='\n') . drop (length "Seed: ") $ input
        (start,rest2) = break (=='\n') . drop (length "\nPassword start: ") $ rest1
        (len,_) = break (=='\n') . drop (length "\nPassword length: ") $ rest2

main :: IO ()
main = do
  input <- readFile "inputs/day8.txt"
  putStrLn (solve input)
